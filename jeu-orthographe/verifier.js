// node verifier.js : relit toutes les questions de mots.js et prouve que chacune a une seule bonne réponse,
// que chaque mot a son dessin et que chaque erreur possible a une explication. Sort avec le code 1 au moindre souci.
'use strict';
var Mots = require('./mots.js'), Images = require('./images.js');
var LEX = Mots.LEX, soucis = 0, total = 0, lignes = [];
function dit(ok, texte) { total++; if (!ok) soucis++; lignes.push((ok ? '  ok    ' : '  ECHEC ') + texte); }
function sansDoublon(t) { return t.every(function (x, i) { return t.indexOf(x) === i; }); }
function lettres(m) { return Array.from(m); }
function maj(s) { return s.toUpperCase(); }

// tous les mots écrits que le jeu fait lire, attraper ou écrire (pour repérer un mauvais choix qui formerait un vrai mot)
var connus = Mots.VRAIS.slice();
Object.keys(LEX).forEach(function (k) { connus.push(LEX[k].mot); });
[4, 7].forEach(function (age) { Mots.M[age].forEach(function (m) { m.q.concat(m.plus || []).forEach(function (q) { if (q.avant !== undefined && q.t === 'trou') connus.push(q.avant + q.bon + q.apres); }); }); });

// le lexique : un dessin par mot, des syllabes qui redonnent le mot, pas de e muet final quand on compte
Object.keys(LEX).forEach(function (k) {
  var l = LEX[k], pb = [];
  if (Images.noms.indexOf(k) < 0) pb.push('pas de dessin');
  if (l.syll) {
    if (l.syll.join('') !== l.mot) pb.push('syllabes ' + l.syll.join('-') + ' ≠ ' + l.mot);
    if (/e$/.test(l.mot)) pb.push('e muet final : nombre de syllabes discutable');
    // une syllabe qui commence par une consonne double, ou qui finit par une lettre muette, se lit mal toute seule : il faut dire à la voix quoi lire
    if (l.syll.length > 1 && l.syll.some(function (s) { return /^([bcdfglmnprst])\1/.test(s) || /[aeiouàâéèêîôû]n?[tds]$/.test(s); }) && !Mots.ORAL[l.syll.join(', ')]) pb.push('prononciation des syllabes à donner dans ORAL');
    if (l.syll.length < 1 || l.syll.length > 4) pb.push('trop de syllabes pour le tambour');
  }
  if (pb.length) dit(false, 'lexique ' + k + ' : ' + pb.join(', '));
});
dit(sansDoublon(Object.keys(LEX).map(function (k) { return LEX[k].mot; })), 'lexique : ' + Object.keys(LEX).length + ' mots, tous différents, chacun avec son dessin (' + Images.noms.length + ' dessins)');
Images.noms.forEach(function (n) { if (!LEX[n]) dit(false, 'dessin sans mot : ' + n); });

var verifs = {
  lettre: function (q, age) {
    var W = maj(LEX[q.mot].mot), bons = q.choix.filter(function (c) { return c === W.charAt(0); });
    return { ok: bons.length === 1 && sansDoublon(q.choix) && q.choix.every(function (c) { return c.length === 1; }), texte: W + ' : ' + q.choix.join(' / ') + ' → ' + bons.join(',') };
  },
  debut: function (q) {
    var s = LEX[q.mot].son, bons = q.choix.filter(function (c) { return LEX[c] && LEX[c].son === s; });
    var ok = !!s && bons.length === 1 && sansDoublon(q.choix) && q.choix.every(function (c) { return LEX[c] && LEX[c].son && c !== q.mot; });
    // le bon mot commence aussi par les mêmes lettres : l'explication « commence par M » est vraie à l'écrit
    if (ok) ok = LEX[bons[0]].mot.slice(0, s === 'ch' ? 2 : 1) === LEX[q.mot].mot.slice(0, s === 'ch' ? 2 : 1);
    return { ok: ok, texte: LEX[q.mot].mot + ' [' + s + '] : ' + q.choix.map(function (c) { return LEX[c].mot + ' [' + LEX[c].son + ']'; }).join(' / ') + ' → ' + bons.join(',') };
  },
  pareil: function (q) {
    var W = maj(LEX[q.mot].mot), bons = q.choix.filter(function (c) { return c === W; });
    return { ok: bons.length === 1 && sansDoublon(q.choix) && q.choix.every(function (c) { return c === maj(c); }), texte: W + ' : ' + q.choix.join(' / ') };
  },
  ou: function (q) {
    var r = verifs.pareil(q), W = maj(LEX[q.mot].mot);
    // sans modèle : chaque intrus doit se distinguer par sa première lettre ou par une longueur très différente
    r.ok = r.ok && q.choix.every(function (c) { return c === W || c.charAt(0) !== W.charAt(0) || Math.abs(c.length - W.length) >= 3; });
    return r;
  },
  syllabes: function (q) {
    var l = LEX[q.mot];
    return { ok: !!l.syll && l.syll.join('') === l.mot && l.syll.length <= 4, texte: l.mot + ' : ' + (l.syll || []).join(' · ') + ' → ' + (l.syll || []).length };
  },
  ecrire: function (q, age) {
    var W = age === 4 ? maj(LEX[q.mot].mot) : LEX[q.mot].mot, L = lettres(W), plus = (q.plus || []).map(function (p) { return age === 4 ? maj(p) : p; });
    // aucune lettre en trop n'est dans le mot : avec les tuiles données, une seule suite de lettres écrit le mot
    var ok = plus.every(function (p) { return L.indexOf(p) < 0 && p.length === 1; }) && sansDoublon(plus);
    if (age === 4) ok = ok && q.modele === true && L.length <= 6; else ok = ok && !q.modele && !!q.aide && plus.length >= 2;
    // et aucun autre mot connu de même longueur ne s'écrit avec ces tuiles
    var sac = L.concat(plus), autres = connus.filter(function (c) {
      c = age === 4 ? maj(c) : c; if (c === W || lettres(c).length !== L.length) return false;
      var reste = sac.slice(); return lettres(c).every(function (x) { var i = reste.indexOf(x); if (i < 0) return false; reste.splice(i, 1); return true; });
    });
    return { ok: ok && !autres.length, texte: W + ' + [' + plus.join(' ') + ']' + (autres.length ? ' AUTRE MOT POSSIBLE : ' + autres.join(', ') : '') };
  },
  trou: function (q) {
    var entier = q.avant + q.bon + q.apres, cle = q.img || q.mot, bons = q.choix.filter(function (c) { return c === q.bon; }), pb = [];
    if (!LEX[cle]) pb.push('pas d’image');
    if (!q.img && LEX[q.mot] && LEX[q.mot].mot !== entier) pb.push('« ' + entier + ' » ≠ « ' + LEX[q.mot].mot + ' »');
    if (q.img && q.mot !== entier) pb.push('« ' + entier + ' » ≠ « ' + q.mot + ' »');
    if (bons.length !== 1 || !sansDoublon(q.choix)) pb.push('choix');
    if (!q.aide) pb.push('pas d’explication');
    q.choix.forEach(function (c) {
      var faux = q.avant + c + q.apres;
      if (c !== q.bon && connus.indexOf(faux) >= 0 && !(q.non && q.non[c])) pb.push('« ' + faux + ' » est un vrai mot, sans explication');
    });
    Object.keys(q.non || {}).forEach(function (c) { if (c === q.bon || q.choix.indexOf(c) < 0) pb.push('explication inutile pour ' + c); });
    if (q.famille && q.famille.indexOf(q.avant + q.bon) !== 0) pb.push('famille : « ' + q.famille + ' » ne commence pas par « ' + q.avant + q.bon + ' »');
    return { ok: !pb.length, texte: q.avant + '[' + q.bon + ']' + q.apres + ' : ' + q.choix.join(' / ') + (q.famille ? ' (famille : ' + q.famille + ')' : '') + (pb.length ? ' — ' + pb.join(' ; ') : '') };
  },
  phrase: function (q) {
    var bons = q.choix.filter(function (c) { return c === q.bon; }), pb = [];
    if (!LEX[q.img]) pb.push('pas d’image');
    if (bons.length !== 1 || !sansDoublon(q.choix)) pb.push('choix');
    if (!q.aide) pb.push('pas d’explication');
    if (!/[.!?]$/.test(q.apres)) pb.push('phrase sans point');
    if (!/^[A-ZÀ-Ý]/.test(q.avant + q.bon)) pb.push('phrase sans majuscule');
    return { ok: !pb.length, texte: q.avant + '[' + q.bon + ']' + q.apres + ' : ' + q.choix.join(' / ') + (pb.length ? ' — ' + pb.join(' ; ') : '') };
  }
};

// les exemples cités après une règle la suivent vraiment
var REGLES = [
  [/deux s : ([^.]+)\./, /[aeiouy]ss[aeiouy]/], [/m à la place de n : ([^.]+)\./, /m[mbp]/], [/gu pour entendre « g » : ([^.]+)\./, /gu[eêéi]/],
  [/« g » toute seule : ([^.]+)\./, /g[aâou]/], [/cédille pour faire « s » : ([^.]+)\./, /ç[aou]/], [/besoin d’un e pour faire « j » : ([^.]+)\./, /ge[ao]/], [/se prononce « s » : ([^.]+)\./, /c[eiy]/]
];
function exemples(q) {
  return REGLES.every(function (r) { var m = r[0].exec(q.aide || ''); return !m || m[1].split(/, | et /).every(function (w) { return r[1].test(w); }); });
}

// les trucs des homophones, rejoués mécaniquement : la phrase de remplacement citée dans l'explication doit être celle de la question
var REMPLACE = { a: 'avait', 'à': 'avait', est: 'était', et: 'était', on: 'il', ont: 'avaient', son: 'mon', sont: 'étaient' };

[4, 7].forEach(function (age) {
  lignes.push(''); lignes.push(age + ' ans : ' + Mots.M[age].length + ' missions');
  dit(Mots.M[age].length >= 8 && sansDoublon(Mots.M[age].map(function (m) { return m.id; })), 'au moins 8 missions, identifiants tous différents');
  dit(Mots.M[age].map(function (m) { return m.id; }).join() === Mots.ORDRE[age].join(), 'toutes les missions sont dans l’ordre choisi');
  // bornes : à 4 ans, trois réponses au plus, des mots de 3 lettres puis de 4 puis de 6 au plus, toujours avec le modèle ; à 7 ans, les homophones en dernier
  if (age === 7) dit(Mots.M[7][Mots.M[7].length - 1].id === 'jumeaux', 'les homophones sont le dernier défi');
  else Mots.M[4].forEach(function (m) {
    m.q.concat(m.plus || []).forEach(function (q) {
      var n = lettres(LEX[q.mot].mot).length, max = { trois: 3, quatre: 4 }[m.id] || 6;
      dit(q.t === 'ecrire' ? n <= max && (q.plus || []).length <= (m.id === 'chasse' ? 2 : m.id === 'quatre' ? 1 : 0) : !q.choix || q.choix.length <= 3, m.id + ' : borne des 4 ans, ' + q.mot);
    });
  });
  Mots.M[age].forEach(function (m, i) {
    lignes.push(' ' + (i + 1) + '. ' + m.titre);
    if (Images.noms.indexOf(m.icone) < 0 || m.q.length < 5) dit(false, 'icône ou nombre de questions');
    // le tirage : toujours le même nombre de questions, sans doublon, les questions obligatoires présentes
    for (var n = 0, bonTirage = true; n < 200; n++) { var t = Mots.tirage(m); bonTirage = bonTirage && t.length === m.q.length && sansDoublon(t) && m.q.concat(m.plus || []).every(function (q) { return !(q.garde || q.fin) || t.indexOf(q) >= 0; }); }
    dit(bonTirage, 'tirage de ' + m.q.length + ' questions parmi ' + (m.q.length + (m.plus || []).length));
    m.q.concat(m.plus || []).forEach(function (q) {
      var r = verifs[q.t] ? verifs[q.t](q, age) : { ok: false, texte: 'type inconnu ' + q.t };
      if (m.id === 'jumeaux') {
        var cle = q.bon.toLowerCase(), essai = (q.avant + REMPLACE[cle] + q.apres).replace(/^./, function (c) { return c.toUpperCase(); }).replace(/[.]$/, '');
        var marche = ['a', 'est', 'on', 'ont', 'son', 'sont'].indexOf(cle) >= 0;
        if (q.aide.indexOf('« ' + essai + ' »') < 0 || (q.aide.indexOf('ça marche') >= 0) !== marche) { r.ok = false; r.texte += ' — le truc cité ne correspond pas (« ' + essai + ' »)'; }
      }
      if (!exemples(q)) { r.ok = false; r.texte += ' — un exemple ne suit pas la règle citée'; }
      dit(r.ok, q.t + ' · ' + r.texte);
    });
  });
});

// ───────── les premières missions (petits.js) et les grandes (grands.js) : elles ne se voient qu'avec un joueur
(function () {
  require('./petits.js'); require('./grands.js'); var P = Mots.M[3], G = Mots.M[9], N = Mots.NOMS;
  function toutes(l) { return [].concat.apply([], l.map(function (m) { return m.q.concat(m.plus || []).map(function (q) { return { m: m, q: q }; }); })); }
  function plat(t) { return t.normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  function propre(t) { return t && !/['"]|\.\.|  |undefined|null|NaN/.test(t.replace(/…/g, '')); }
  function typo(t) { return propre(t) && !/[^\s][?!:;»]/.test(t.replace(/[?!]\./g, '')) && !/«\S/.test(t); }
  lignes.push(''); lignes.push('Âges et ordre');
  dit(Mots.AGES[3].concat(Mots.AGES[4]).length === 14 && Mots.AGES[7].concat(Mots.AGES[9]).every(function (a, i, l) { return a > 0 && (!i || a > l[i - 1]); }), 'les niveaux de 7 puis de 9 montent sans trou');
  [3, 4, 7, 9].forEach(function (a) { dit(Mots.AGES[a].length === Mots.M[a].length && Mots.AGES[a].every(function (x, i, l) { return !i || x > l[i - 1]; }), 'série ' + a + ' : un niveau par mission, qui monte'); });
  dit(Math.max.apply(null, Mots.AGES[3]) < 4 && Mots.AGES[9][0] <= 9 && Mots.AGES[9][11] > 12, 'la série facile reste sous 4 ans, la grande va de 9 à 12 ans');
  var SANS = /^(son|muet|age|prise|serie|series|fois|vu|vus|paquets|recus|jour|date|galerie|dessins|palette|tour|ou|srs|mots|record|metres|robe|libre|biblio|films|flocons|lettre|boucle|airs|boite|brouillon|songs|slot|eye|prenom|cahier|niveau|mode|parties|aveugle|lire|defis|cours|ecrit|photos|album|carnet|boule|qualite)$/;
  P.concat(G).forEach(function (m) { if (SANS.test(m.id) || Images.noms.indexOf(m.icone) < 0) dit(false, 'mission ' + m.id + ' : nom ignoré par joueurs.js, ou icône absente'); });
  P.concat(G).forEach(function (m) { for (var ok = true, n = 0; n < 100; n++) { var t = Mots.tirage(m); ok = ok && t.length === m.q.length && sansDoublon(t); } if (!ok) dit(false, 'tirage de ' + m.id); });

  lignes.push(''); lignes.push('Premières missions : ' + P.length);
  dit(P.length >= 6 && P.every(function (m) { return m.q.length === 3 && m.plus.length === 3; }), 'missions courtes : trois questions, trois en réserve');
  // ce que chaque devinette demande, retrouvé ici sans lire la réponse du jeu
  var SENS = { 'Qui fait miaou ?': ['chat'], 'Qu’est-ce qu’on met sur la tête ?': ['chapeau'], 'Où est-ce qu’on dort, la nuit ?': ['lit'], 'Qui vit dans l’eau ?': ['poisson', 'dauphin'], 'Qu’est-ce qu’on met au pied ?': ['chaussure'], 'Qui porte sa maison sur son dos ?': ['escargot'],
    'Où est l’animal ?': ['chat', 'lapin', 'elephant', 'poisson', 'escargot'], 'Qu’est-ce qui se mange ?': ['banane', 'citron', 'gateau', 'pain', 'lapin', 'poisson', 'escargot'], 'Qu’est-ce qu’on met pour s’habiller ?': ['pantalon', 'chapeau', 'chaussure'], 'Qu’est-ce qui roule sur la route ?': ['bus', 'moto', 'velo'],
    'Qu’est-ce qui fait de la musique ?': ['tambour', 'guitare'], 'Qu’est-ce qui brille dans le ciel ?': ['soleil', 'lune'] };
  toutes(P).forEach(function (x) {
    var q = x.q, pb = [], a, b, m; if (!typo(q.dit) || !typo(q.oui) || !typo(q.non)) pb.push('texte'); if (q.dit.length > 60 || q.non.length > 80) pb.push('phrase trop longue');
    if (q.t === 'jumelle') { if (q.lettre === q.autre || !/^[A-Z]$/.test(q.lettre + '') || !/^[A-Z]$/.test(q.autre) || /OQ|QO|IL|LI|IT$|MN|NM/.test(q.lettre + q.autre) || q.non.indexOf('la lettre ' + q.autre + '.') < 0) pb.push('lettres trop proches'); }
    else {
      a = q.mot.split('*'); b = q.autre.split('*'); if (!LEX[a[0]] || !LEX[b[0]] || !N[a[0]] || q.mot === q.autre) pb.push('dessins');
      if ((m = /^Où est (l[ea] |l’)(.*) \?$/.exec(q.dit)) && !SENS[q.dit]) { if (m[1] + m[2] !== N[q.mot] || m[1] + m[2] === N[q.autre] || LEX[q.mot].mot !== m[2]) pb.push('le mot demandé n’est pas le bon'); }
      else if (m = /^Où y a-t-il (une? seule?|trois) (.*) \?$/.exec(q.dit)) { if ((m[1] === 'trois') !== (a[1] === '3') || a[0] !== b[0] || m[2].replace(/[sx]$/, '') !== LEX[a[0]].mot || /une/.test(m[1]) !== /^la /.test(N[a[0]]) && m[1] !== 'trois') pb.push('le nombre'); }
      else if (!SENS[q.dit] || SENS[q.dit].indexOf(q.mot) < 0 || SENS[q.dit].indexOf(q.autre) >= 0) pb.push('devinette : zéro ou deux réponses');
    }
    dit(!pb.length, x.m.id + ' · ' + q.dit + ' → ' + (q.lettre || q.mot) + ' / ' + q.autre + (pb.length ? ' — ' + pb.join(' ; ') : ''));
  });

  lignes.push(''); lignes.push('Grandes missions : ' + G.length); dit(G.length >= 8 && sansDoublon(G.map(function (m) { return m.id; })), 'au moins huit missions, toutes différentes');
  var ecrits = toutes(G).map(function (x) { return x.q.texte || x.q.ecrit; }); dit(sansDoublon(ecrits), ecrits.length + ' questions, toutes différentes');
  // une terminaison annoncée par l'explication se retrouve dans la bonne réponse
  function accord(aide, bon) {
    var f = /féminin pluriel/.test(aide) ? /es$/ : /féminin singulier|au féminin\.$/.test(aide) ? /[^s]$/ : /masculin pluriel/.test(aide) ? /[^e]s$/ : /masculin singulier/.test(aide) ? /[^es]$/ : null;
    if (f && !f.test(bon)) return false; if (/féminin singulier/.test(aide) && !/e$/.test(bon)) return false;
    var t = /-(amment|emment|ez|er|ait|aient)\b/.exec(aide); return !t || /sans e/.test(aide) || new RegExp(t[1] + '$').test(bon);
  }
  // les trucs : le mot de remplacement cité vaut bien pour ce mot-là
  var TRUC = { a: 'avait', 'l’a': 'l’avait', est: 'était', sont: 'étaient', ont: 'avai', peut: 'pouvait', on: 'il ', sent: 'sentait', sais: 'savais', 'c’est': 'cela est', 's’est': 'je me suis|s’est', 's’en': 'je m’en', quand: 'lorsque', quant: 'pour ma part', mais: 'pourtant', mes: 'tes ', son: 'mon ', ses: 'mes ' };
  // l'infinitif, le participe, le présent et l'imparfait, d'après ce qui précède
  function forme(avant, bon) {
    var d = plat(avant.toLowerCase()).trim();
    if (/(\bvais|\bpeux|\ballez|\bavant de|\bpour|\bsans|\binterdit de)$/.test(d)) return /er$/.test(bon); if (/\b(m’as|il a|avons|ont)$/.test(d)) return /é$/.test(bon); if (/\bvous$/.test(d)) return /ez$/.test(bon);
    if (/\b(on|elle|maman|les)$/.test(d)) return /ait$/.test(bon); if (/\bsont$/.test(d)) return /és$/.test(bon); if (/\b(livre)$/.test(d)) return /é$/.test(bon); if (/pelouse$/.test(d)) return /ée$/.test(bon); return false;
  }
  function pluriel(bon) {
    var EX = { yeux: 1, carnavals: 1, bals: 1, pneus: 1, bleus: 1, travaux: 1, souris: 1 }, OUX = ['bijoux', 'cailloux', 'choux', 'genoux', 'hiboux', 'joujoux', 'poux']; if (EX[bon]) return true;
    return /oux$/.test(bon) ? OUX.indexOf(bon) >= 0 : /ous$/.test(bon) ? OUX.indexOf(bon.replace(/s$/, 'x')) < 0 : /(eaux|eux|aux)$/.test(bon) || /ails$/.test(bon);
  }
  function adverbe(bon, aide) {
    var adj = /« (.+?) »/.exec(aide), fem = /féminin, ([^,]+), et on ajoute/.exec(aide); if (fem) return bon === fem[1] + 'ment'; if (!adj) return false; adj = adj[1];
    if (/exception/.test(aide)) return adj === 'gentil' && bon === 'gentiment'; if (/ant$/.test(adj)) return bon.toLowerCase() === adj.replace(/ant$/, 'amment'); if (/ent$/.test(adj)) return bon.toLowerCase() === adj.replace(/ent$/, 'emment'); return /[iuéa]$/.test(adj) && bon === adj + 'ment';
  }
  toutes(G).forEach(function (x) {
    var q = x.q, id = x.m.id, pb = [], M, T; if (q.s !== undefined && q.s !== '' && !/^[a-z0-9]+$/.test(q.s)) pb.push('savoir'); if (!typo(x.m.consigne)) pb.push('consigne');
    if (q.t === 'dictee') {
      var L = lettres(q.ecrit), sac = L.concat(q.plus); if (L.length > 9 || q.plus.length !== 2 || q.plus.some(function (p) { return !/^[a-zé]$/.test(p); })) pb.push('lettres');
      if (!typo(q.sens) || !typo(q.aide) || q.aide.indexOf(q.ecrit) < 0) pb.push('explication'); if (plat(q.sens.toLowerCase()).split(/[^a-z]+/).indexOf(plat(q.ecrit)) >= 0) pb.push('la définition donne le mot');
      var pris = connus.concat(toutes(G).filter(function (y) { return y.q.ecrit; }).map(function (y) { return y.q.ecrit; })).filter(function (c) { if (c === q.ecrit || lettres(c).length !== L.length) return false; var r = sac.slice(); return lettres(c).every(function (l) { var i = r.indexOf(l); if (i < 0) return false; r.splice(i, 1); return true; }); });
      if (pris.length) pb.push('autre mot possible : ' + pris); if (id === 'doubles') { if (!/(.)\1/.test(q.ecrit)) pb.push('pas de lettre double'); [[/[Dd]eux ([a-z])\b/g, 2], [/[Uu]n seul ([a-z])\b/g, 1]].forEach(function (r) { var k; while ((k = r[0].exec(q.aide.split('. ')[0]))) { var n = L.filter(function (l) { return l === k[1]; }).length; if (r[1] === 2 ? q.ecrit.indexOf(k[1] + k[1]) < 0 : n !== 1) pb.push('compte de ' + k[1]); } }); }
      return dit(!pb.length, id + ' · ' + q.ecrit + ' + [' + q.plus.join(' ') + ']' + (pb.length ? ' — ' + pb.join(' ; ') : ''));
    }
    M = Mots.morceaux(q); T = M.filter(function (y) { return y.bon; }); var phrase = Mots.pleine(q);
    if (!/^(«|[A-ZÀ-Ý])/.test(phrase) || !/[.!?»]$/.test(phrase) || !typo(phrase) || phrase.length > 125) pb.push('phrase');
    T.forEach(function (y) { if (y.choix.length < 2 || y.choix.length > 3 || !sansDoublon(y.choix) || y.choix.some(function (c) { return !c || /\s/.test(c); })) pb.push('choix ' + y.choix); });
    if (q.t === 'faute') {
      if (T.length !== 1 || !T[0].faute || T[0].choix.indexOf(T[0].faute) >= 0) pb.push('il faut une faute, une seule'); if (!typo(q.indice) || !typo(q.aide) || q.aide.length > 180) pb.push('explication');
      if (!accord(q.aide, T[0].bon)) pb.push('l’explication dit autre chose');
    } else {
      if (T.length !== q.aides.length || T.length < 2 || T.length > 4) pb.push('une explication par trou');
      T.forEach(function (y, i) {
        var aide = q.aides[i], avant = M.slice(0, M.indexOf(y)).map(function (z) { return z.bon || z; }).join(''), truc = TRUC[y.bon.toLowerCase()]; if (!typo(aide) || aide.length > 130) pb.push('explication ' + aide.length + ' « ' + aide + ' »');
        if (!accord(aide, y.bon)) pb.push(y.bon + ' : l’explication dit autre chose'); if (/^jumeaux/.test(id) && truc && /on peut dire/.test(aide) && !truc.split('|').some(function (t) { return aide.indexOf(t) >= 0; })) pb.push(y.bon + ' : mauvais truc');
        if (id === 'finales' && !forme(avant, y.bon)) pb.push(y.bon + ' : forme du verbe'); if (id === 'pluriels' && !pluriel(y.bon)) pb.push(y.bon + ' : pluriel'); if (id === 'adverbes' && !(y.bon === 'lentement' && /exception/.test(aide)) && !adverbe(y.bon, aide)) pb.push(y.bon + ' : adverbe');
        if (id === 'pluriels') y.choix.slice(1).forEach(function (c) { if (c !== 'baux' && c !== 'œils' && pluriel(c) && !/ails$/.test(c) && !/(eaux|eux|aux)$/.test(c)) pb.push(c + ' se défend'); });
      });
    }
    dit(!pb.length, id + ' · ' + phrase + (pb.length ? ' — ' + pb.join(' ; ') : ''));
  });
  // les savoirs cités existent dans joueurs/francais.js
  var F = require('fs').readFileSync(require('path').join(__dirname, '../joueurs/francais.js'), 'utf8'), S = {}; toutes(P).concat(toutes(G)).forEach(function (x) { var s = x.q.s || x.m.s; if (s) S[s] = 1; });
  dit(Object.keys(S).every(function (s) { return F.indexOf("['" + s + "', ") >= 0; }), 'savoirs de francais.js : ' + Object.keys(S).join(', '));
})();

// ───────── l'entraînement (exercices.js) : chaque question, tirée des centaines de fois, a une seule bonne réponse, et la règle est recalculée ici sans regarder le jeu
(function () {
  var fs = require('fs'), path = require('path'), vm = require('vm'), w = { Mots: Mots }; w.window = w; vm.createContext(w);
  vm.runInContext(fs.readFileSync(path.join(__dirname, 'exercices.js'), 'utf8'), w); var E = w.Exercices, B = E.BANQUE;
  lignes.push(''); lignes.push('Entraînement : ' + Object.keys(B).length + ' savoirs');
  function plein(q) { return q.phrase.replace('_', q.bon); }
  function fin(note) { return /féminin pluriel/.test(note) ? /es$/ : /féminin singulier/.test(note) ? /e$/ : /masculin pluriel/.test(note) ? /[^e]s$/ : /masculin singulier/.test(note) ? /[^es]$/ : null; }
  var SONS = [[/(in)$/, 'in'], [/eur$/, 'eur'], [/uit$/, 'ui'], [/eau$/, 'o'], [/our$/, 'our'], [/on$/, 'on']];
  function son(m) { return SONS.filter(function (x) { return x[0].test(m); })[0][1]; }
  // les règles qui se recalculent : rendent vrai si la bonne réponse est bien la bonne
  var REGLE = {
    mbp: function (q) { var c = q.phrase.charAt(q.phrase.indexOf('_') + 1); return (q.bon === 'm') === /[mbp]/.test(c); },
    muettes: function (q) { return q.note.normalize('NFD').indexOf((q.phrase.replace('_', '') + q.bon).normalize('NFD').slice(0, 3)) === 0 && q.note.slice(q.phrase.length - 1).indexOf(q.bon) >= 0; },
    valeurs: function (q) { var i = q.phrase.indexOf('_'), c = q.phrase.charAt(i + 1), b = q.bon, doux = /[eéiy]/.test(c); return b === 'ç' ? /[aou]/.test(c) : b === 'c' ? doux : b === 'gu' ? doux : b === 'ge' ? /[aou]/.test(c) : b === 'g' ? true : /[aeiouéy]/.test(c) && /[aeiouéy]/.test(q.phrase.charAt(i - 1)); },
    accord: function (q) { var f = fin(q.note); return f.test(q.bon) && q.choix.filter(function (c) { return c !== q.bon; }).every(function (c) { return !f.test(c) || c === 'vieil'; }); },
    ppetre: function (q) { var f = fin(q.note); return f.test(q.bon) || /é$/.test(q.bon) && /masculin singulier/.test(q.note); },
    pprelatif: function (q) { return fin(q.note).test(q.bon) || /s$/.test(q.bon) && /masculin pluriel/.test(q.note); },
    schemarimes: function (q) { var x = q.phrase.split('\n').map(function (l) { return son(l.slice(2)); }); return (x[0] === x[1] ? 'suivies' : x[0] === x[2] ? 'croisées' : 'embrassées') === q.bon && x[0] !== x.filter(function (y) { return y !== x[0]; })[0] && x.filter(function (y) { return y === x[0]; }).length === 2; },
    erinf: function (q) { return /^(Il va|Il faut|Elle aime|Il vient de|Tu peux) /.test(q.phrase) ? /er$/.test(q.bon) : /^(Elle a|Nous avons|Tu as|Ils ont) /.test(q.phrase) && /é$/.test(q.bon); },
    pluriel: function (q) { return /[sxz]$/.test(q.bon); },
    adverbes: function (q) { return /ant$/.test(q.phrase) ? /amment$/.test(q.bon) : /ent$/.test(q.phrase) ? /emment$/.test(q.bon) : /ment$/.test(q.bon); },
    ordre: function (q) { return B.ordre.phrases.indexOf(q.bon.slice(0, -1)) >= 0; },
    sujet: function (q) { return q.phrase.toLowerCase().indexOf(q.bon.toLowerCase()) >= 0; },
    verbe: function (q) { return q.choix.every(function (c) { return q.phrase.toLowerCase().split(/[ .,]/).indexOf(c) >= 0; }); },
    imperatif: function (q) { return /tu$/.test(q.note) ? !/es$|t$/.test(q.bon) : true; },
    syllo: function (q) { return E.SYLL[q.img].join('') === LEX[q.img].mot && String(E.SYLL[q.img].length) === q.bon && !/e$/.test(LEX[q.img].mot); },
    lettre: function (q) { return LEX[q.img].mot.toUpperCase().charAt(0) === q.bon; }, consonnes: function (q) { return LEX[q.img].mot.toUpperCase().charAt(0) === q.bon; },
    syllabe: function (q) { return LEX[q.img].mot.indexOf(q.bon) === 0; }, ecrire: function (q) { return LEX[q.img].mot === q.bon; }, motsimple: function (q) { return LEX[q.img].mot === q.bon; },
    voyelles: function (q) { return (LEX[q.img].mot.replace('gue', 'ge').toUpperCase().match(/[AIOUYÉ]/g) || []).every(function (l) { return l === q.bon; }); }
  };
  Object.keys(B).forEach(function (s) {
    var vus = {}, pb = []; function mal(q, t) { if (pb.length < 6) pb.push((q.phrase || q.cle) + ' : ' + t); }
    for (var i = 0; i < 900; i++) {
      var q = B[s](); if (vus[q.cle] > 3) continue; vus[q.cle] = (vus[q.cle] || 0) + 1;
      if (q.cle.indexOf(s + ':') !== 0) mal(q, 'clé'); if (q.choix.length < 2 || q.choix.length > 4 || !sansDoublon(q.choix)) mal(q, 'choix ' + q.choix); if (q.choix.filter(function (c) { return c === q.bon; }).length !== 1) mal(q, 'bonne réponse absente');
      if (!q.consigne || !q.aide || /undefined|null|NaN/.test(q.consigne + q.aide + (q.phrase || ''))) mal(q, 'texte manquant'); if (q.aide.length > 190) mal(q, 'explication trop longue (' + q.aide.length + ')');
      if (/['"]|\.\.|  /.test(q.consigne + q.aide + (q.phrase || ''))) mal(q, 'typographie'); if (q.phrase && (q.phrase.match(/_/g) || []).length > 1) mal(q, 'deux trous'); if (/souligné/.test(q.consigne) && !/\[[^\]]+\]/.test(q.phrase)) mal(q, 'rien de souligné');
      if (q.img && Images.noms.indexOf(q.img) < 0) mal(q, 'dessin ' + q.img); if (q.sorte === 'images' && q.choix.some(function (c) { return Images.noms.indexOf(c.split('*')[0]) < 0; })) mal(q, 'dessin absent');
      if (REGLE[s] && !REGLE[s](q)) mal(q, 'la règle recalculée dit autre chose que « ' + q.bon + ' »');
    }
    dit(!pb.length && Object.keys(vus).length >= 9, s + ' : ' + Object.keys(vus).length + ' questions' + (REGLE[s] ? ', règle recalculée' : '') + (pb.length ? ' — ' + pb.join(' ; ') : ''));
  });
  // la conjugaison, recalculée d'après les terminaisons
  var C = E.CONJ, AV = ['ai', 'as', 'a', 'ons', 'ez', 'ont'], IMP = ['ais', 'ais', 'ait', 'ions', 'iez', 'aient'], n = 0;
  function formes(t, v) { return C[t][1][v][1].split(' '); }
  function pareil(t, v, l) { n++; dit(formes(t, v).join(' ') === l.join(' '), t + ', ' + v + ' : ' + l.join(' ')); }
  Object.keys(C.present[1]).forEach(function (v) { var r = v.slice(0, -2); pareil('present', v, ['e', 'es', 'e', 'ons', 'ez', 'ent'].map(function (x) { return (x === 'ons' ? r.replace(/g$/, 'ge').replace(/c$/, 'ç') : r) + x; })); });
  Object.keys(C.futur[1]).forEach(function (v) { var r = formes('futur', v)[0].replace(/ai$/, ''); dit(/r$/.test(r), 'radical du futur, ' + v); pareil('futur', v, AV.map(function (x) { return r + x; })); if (C.condit[1][v]) pareil('condit', v, IMP.map(function (x) { return r + x; })); });
  Object.keys(C.condit[1]).forEach(function (v) { var r = formes('condit', v)[0].replace(/ais$/, ''); pareil('condit', v, IMP.map(function (x) { return r + x; })); });
  Object.keys(C.imparfait[1]).forEach(function (v) { var p = ['present', 'present3', 'etreavoir'].filter(function (t) { return C[t][1][v]; })[0], r = v === 'être' ? 'ét' : formes(p, v)[3].replace(/ons$/, ''); pareil('imparfait', v, IMP.map(function (x) { return (/^i/.test(x) ? r.replace(/ge$/, 'g') : r) + x; })); });
  Object.keys(C.subj[1]).forEach(function (v) { var l = formes('subj', v); if (v === 'être' || v === 'avoir') return; dit(/e$/.test(l[0]) && l[1] === l[0] + 's' && l[2] === l[0] && l[5] === l[0] + 'nt' && /ions$/.test(l[3]) && l[4] === l[3].replace(/ions$/, 'iez'), 'subjonctif, ' + v); });
  dit(n >= 30, 'conjugaison : ' + n + ' tableaux recalculés');
})();

dit(require('./outils/etapes.js') === 0, 'les six étapes, en français et en anglais (outils/etapes.js)');
console.log(lignes.join('\n'));
console.log('\n' + (soucis ? soucis + ' souci(s) sur ' : 'Tout est bon : ') + total + ' vérifications.');
process.exit(soucis ? 1 : 0);
