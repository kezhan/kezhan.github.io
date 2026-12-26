// Contrôle du moulin à mots : node verifier.js
// 1) on relit chaque mot (syllabes, sons, dessin) ; 2) on fabrique des centaines de séries pour chaque sac et chaque niveau,
// et on exige que chaque question ait une seule bonne réponse, sans piège ambigu ;
// 3) tout mot affiché (réponse, piège, phrase, devinette) doit être dans lexique.js : aucune orthographe inventée.
'use strict';
var M = require('./grands.js'), D = require('./dessins.js'), LEXIQUE = new Set(require('./lexique.js')), MOTS = M.mots, B = M.brut, erreurs = 0, total = 0;
function dire(ok, quoi, detail) { total++; if (!ok) { erreurs++; console.log('  FAUX ' + quoi + (detail ? ' : ' + detail : '')); } }
function titre(t) { console.log('\n' + t); }
function unique(t) { return new Set(t).size === t.length; }
// Un hasard qu'on peut rejouer (pour retrouver une série fautive).
function graine(n) { var g = n * 7919 + 17; return function () { g = (g * 16807) % 2147483647; return g / 2147483647; }; }

// Les mots d'un texte, sans la ponctuation ni le trou.
function motsDe(t) { return String(t).split(/[\s’]+/).map(function (w) { return w.replace(/[.,!?:;«»_…]/g, '').toLowerCase(); }).filter(function (w) { return w && w !== 'sss' && w !== 'zzz' && w !== '-' && !/^-[a-z]+$/.test(w); }); }
function vrais(t, ou) { motsDe(t).forEach(function (w) { dire(LEXIQUE.has(w), ou, '« ' + w + ' » n’est pas dans lexique.js (mot inventé ou faute de frappe ?)'); }); }

titre('Les mots');
var VOYELLES = ['a', 'i', 'o', 'ou', 'on', 'an', 'in', 'oi', 'é', 'è', 'eu'];
Object.keys(MOTS).forEach(function (k) {
  var m = MOTS[k];
  dire(m.s.join('') === m.m, k, 'les syllabes ne redonnent pas le mot : ' + m.s.join('-'));
  dire(m.g === 'm' || m.g === 'f', k, 'genre inconnu');
  dire(D.listes.mots.indexOf(k) >= 0, k, 'pas de dessin');
  dire(m.s.every(function (s) { return /[aeiouyéèêâîô]/.test(s); }), k, 'une syllabe sans voyelle');
  if (m.grand) return;
  dire(Array.isArray(m.v) && m.v.length === M.oral(k), k, 'autant de voyelles que de syllabes orales');
  dire(m.v.every(function (v) { return VOYELLES.indexOf(v) >= 0; }), k, 'voyelle inconnue : ' + m.v);
  dire(typeof m.a === 'string', k, 'pas de son de début');
  dire(!m.so || m.so.join('') === m.m, k, 'syllabes orales');
  if (m.a && m.a !== 'ch' && m.a !== 'k' && m.a !== 's') dire(m.m.charAt(0) === m.a, k, 'le début ne colle pas à la première lettre');
});
dire(D.listes.mots.every(function (k) { return MOTS[k]; }), 'dessins', 'un dessin sans mot');
[4, 7, 9].forEach(function (a) { M.activites[a].forEach(function (act) { dire(D.listes.pains.indexOf(act.pain) >= 0 && M.pains[act.pain], act.id, 'pain inconnu'); }); });
console.log('  ' + Object.keys(MOTS).length + ' mots illustrés, dont ' + B.PETITS.length + ' pour les 4 ans');

titre('La typographie');
(function () {
  var textes = [];
  (function fouille(x) { if (typeof x === 'string') textes.push(x); else if (x && typeof x === 'object') Object.keys(x).forEach(function (k) { fouille(x[k]); }); })([B, M.activites, M.pains, M.grands]);
  textes.forEach(function (t) {
    dire(t.indexOf("'") < 0, t, 'apostrophe droite');
    dire(!/\s$|^\s|  /.test(t.replace(/^ de /, 'de ')), t, 'espace en trop');
  });
  // En français, on met une espace avant ; : ! ? — on le contrôle sur les phrases.
  textes.filter(function (t) { return / /.test(t); }).forEach(function (t) { dire(!/[^\s][;!?]/.test(t.replace(/___/g, 'x')) && !/[^\s]:/.test(t), t, 'espace manquante avant la ponctuation double'); });
})();

titre('Les listes de la série du milieu');
[1, 2].forEach(function (n) {
  B.SONS_CACHES[n].forEach(function (it) {
    var t = MOTS[it[0]] && M.trou(MOTS[it[0]].m, it[1], it[2]);
    dire(!!t && t[0] + it[1] + t[1] === MOTS[it[0]].m, 'son caché ' + it.join(' '), 'graphème introuvable');
    dire(B.GRAPHEMES.consonnes.concat(B.GRAPHEMES.voyelles1, B.GRAPHEMES.voyelles2).indexOf(it[1]) >= 0, 'son caché ' + it.join(' '), 'graphème absent des pièges');
  });
});
B.DEVINETTES.forEach(function (d) {
  dire(d[1].join('') === d[0], d[0], 'syllabes : ' + d[1].join('-'));
  dire(d[1].length >= 4, d[0], 'moins de quatre syllabes');
  dire(/[.!?]$/.test(d[2]), d[0], 'indice sans point');
});
[1, 2, 3].forEach(function (n) {
  dire(B.FAMILLES[n].length >= 6 && B.PHRASES[n].length >= 6, 'niveau ' + n, 'pas assez de familles ou de phrases');
  B.FAMILLES[n].forEach(function (f) { dire(f[0].length === 3 && unique(f[0].concat(f[1])), f[0][0], 'famille mal formée'); });
  B.PHRASES[n].forEach(function (p) {
    dire(p[0].split('___').length === 2, p[0], 'il faut un seul trou');
    dire(unique(p[2].concat(p[1])), p[0], 'choix en double');
    if (n === 3 && p[2].length === 1) { dire(!!B.REGLES_PHRASES[p[1]], p[0], 'pas de règle pour ' + p[1]); dire(!!B.REGLES_PHRASES[p[2][0]], p[0], 'pas d’explication pour l’erreur ' + p[2][0]); }
  });
});
B.DETERMINANTS.forEach(function (p) { dire(p[0].indexOf('___ ') === 0 && unique(p[2].concat(p[1])), p[0], 'déterminant'); });
B.FEMININS.forEach(function (f) { dire(unique(f[2].concat(f[1], f[0])), f[0], 'féminin en double'); });
B.PLURIELS_SX.forEach(function (p) { dire(p[1] === p[0] + 's' || p[1] === p[0] + 'x', p[0], 'pluriel ni en s ni en x'); });
B.PLURIELS_AL.forEach(function (p) { dire(unique(p[2].concat(p[1])), p[0], 'pluriel en double'); });
dire(unique(B.GENRES_VOYELLE.map(function (x) { return x[0]; })) && B.GENRES_VOYELLE.every(function (x) { return /^[aeiouyéèêâîôœ]/.test(x[0]); }), 'un ou une', 'il faut des mots à voyelle, sans double');

titre('Le lexique : aucun mot inventé');
(function () {
  Object.keys(MOTS).forEach(function (k) { vrais(MOTS[k].m, 'mot illustré'); });
  B.DEVINETTES.forEach(function (d) { vrais(d[0], 'devinette'); vrais(d[2], 'devinette'); });
  [1, 2, 3].forEach(function (n) {
    B.FAMILLES[n].forEach(function (f) { f[0].concat(f[1]).forEach(function (w) { vrais(w, 'famille'); }); });
    B.PHRASES[n].forEach(function (p) { [p[0], p[1]].concat(p[2]).forEach(function (w) { vrais(w, 'phrase'); }); });
  });
  B.GENRES_VOYELLE.forEach(function (x) { vrais(x[0], 'un ou une'); });
  B.FEMININS.forEach(function (f) { [f[0], f[1]].concat(f[2]).forEach(function (w) { vrais(w, 'féminin'); }); });
  B.DETERMINANTS.forEach(function (p) { [p[0], p[1]].concat(p[2]).forEach(function (w) { vrais(w, 'déterminant'); }); });
  B.PLURIELS_SX.forEach(function (p) { vrais(p[0], 'pluriel'); vrais(p[1], 'pluriel'); });
  B.PLURIELS_AL.forEach(function (p) { [p[0], p[1]].concat(p[2]).forEach(function (w) { vrais(w, 'pluriel'); }); });
  var libres = Array.from(LEXIQUE).filter(function (w) { return !/^[a-zàâçéèêëîïôöùûüœ-]+$/.test(w); });
  dire(!libres.length, 'lexique', 'entrée mal écrite : ' + libres.join(' '));
  console.log('  ' + LEXIQUE.size + ' mots dans le lexique');
})();

titre('La série difficile, recalculée à part');
(function () {
  var G = M.grands, N = [1, 2, 3], sans = function (t) { return t.replace(/\[|\]/g, ''); };
  // qui fait l'action : 1 je, 2 tu, 3 il, 4 nous, 5 vous, 6 ils
  function personne(p) {
    var avant = p.split('___')[0].replace(/^.*, /, '').trim(), fin = avant.split(' ').pop().toLowerCase();
    var i = ['je', 'tu', 'il', 'nous', 'vous', 'ils'].indexOf(fin); if (i >= 0) return i + 1;
    if (fin === 'on' || / y$/.test(avant)) return 3;
    return /(^| )(les|mes|des|ces) /i.test(' ' + avant) ? 6 : 3;
  }
  var FINS = { 1: [/rai$/, /ras$/, /ra$/, /rons$/, /rez$/, /ront$/], 2: [/ais$/, /ais$/, /ait$/, /ions$/, /iez$/, /aient$/], 3: [/^$/, /^$/, /(a|it|ut|int)$/, /^$/, /^$/, /(èrent|irent|urent|inrent)$/] };
  N.forEach(function (n) {
    G.VERBES[n].forEach(function (v) {
      var f = FINS[n][personne(v[0]) - 1]; dire(f.test(v[1]), v[0], v[1] + ' ne va pas avec le sujet');
      v[2].forEach(function (x) { dire(!f.test(x), v[0], 'le piège ' + x + ' irait aussi'); });
    });
    // chaque adjectif ou participe : son genre et son nombre, relus à la main dans l'ordre des phrases
    var ATTENDU = { 1: 'fs fp fp mp fs fp mp fs fp fs', 2: 'fp fs fp ms mp fs fp mp fs mp', 3: 'ms fp ms fp ms ms fs ms fp ms' }[n].split(' ');
    G.ACCORDS[n].forEach(function (a, i) {
      var pl = /[sx]$/.test(a[1]) && a[1] !== 'appris', fem = /(e|es)$/.test(a[1]), w = ATTENDU[i];
      dire(pl === (w[1] === 'p'), a[0], a[1] + ' : nombre'); dire(fem === (w[0] === 'f') , a[0], a[1] + ' : genre');
      if (n === 3) dire(/ (ont|a) ___/.test(a[0]) === /avoir/.test(a[3]), a[0], 'mauvaise règle');
      if (n === 3 && /avoir/.test(a[3])) dire(w === 'ms', a[0], 'pas d’accord avec avoir');
    });
    G.HOMO[n].forEach(function (h) { [h[1]].concat(h[2]).forEach(function (x) { dire(!!G.H[x], h[0], 'pas d’explication pour ' + x); }); });
    G.ANALYSE[n].forEach(function (a) { dire(/\[.+\]/.test(a[0]) && a[2].indexOf(a[1]) >= 0 && !!G.NATURES[a[1]], a[0], 'mot en couleur ou réponse'); });
    G.LETTRES[n].forEach(function (l) {
      var c = l[2].charAt(0); vrais(l[0] + l[1] + l[2], 'lettres pièges'); vrais(l[4], 'règle');
      if (n === 1 && l[1] + c !== 'nb') dire((l[1] === 'm') === /[mbp]/.test(c), l[0], 'm devant m, b, p');
      if (n === 2 && /^s/.test(l[1])) dire(/[aeiouyé]$/.test(l[0]) && /^[aeiouy]/.test(l[2]), l[0], 's entre deux voyelles');
      if (n === 3) { var ami = /« (.+) »/.exec(l[4])[1], tronc = l[0].split(/[ ’]/).pop(); dire(ami.slice(0, 2) === tronc.slice(0, 2) && ami.slice(2).indexOf(l[1]) >= 0, l[0], ami + ' ne fait pas entendre ' + l[1]); }
    });
    G.MOTS[n].forEach(function (d) { dire(d[1].join('') === d[0], d[0], 'syllabes : ' + d[1].join('-')); dire(d[1].length >= 4 && d[1].length <= 6, d[0], 'de 4 à 6 syllabes'); vrais(d[0], 'grand mot'); vrais(d[2], 'grand mot'); });
    ['VERBES', 'ACCORDS', 'HOMO', 'SENS', 'ANALYSE'].forEach(function (k) {
      dire(G[k][n].length >= 9, k + ' ' + n, 'pas assez de questions'); dire(unique(G[k][n].map(function (x) { return x[0]; })), k + ' ' + n, 'question en double');
      G[k][n].forEach(function (x) { [sans(x[0]).replace(/[()]/g, ''), x[1]].concat(x[2], x[3] || []).forEach(function (t) { vrais(t, k); }); });
    });
  });
  Object.keys(G.H).forEach(function (k) { vrais(G.H[k], 'règle'); }); Object.keys(G.NATURES).forEach(function (k) { vrais(G.NATURES[k], 'règle'); });
})();

titre('Les séries (400 tirages par sac et par niveau)');
var formes = {};   // tous les faux mots fabriqués par « le son caché », pour les relire à l'œil
var CONTROLES = {
  tape: function (q) { return q.n === M.oral(q.mot) && q.parts.length === q.n ? '' : 'compte faux'; },
  images: function (q, niv) {
    var cle = q.genre === 'debut' ? function (k) { return MOTS[k].a; } : M.rime, c = cle(q.cible), proches = q.genre === 'debut' ? [B.DEBUTS_PROCHES[c]] : (B.RIMES_PROCHES[c] || []);
    if (!c || c === '?') return 'cible sans son';
    if (q.cible === q.bon || q.choix.indexOf(q.cible) >= 0) return 'la cible est parmi les choix';
    if (q.choix.length !== niv + 1 || !unique(q.choix)) return 'nombre de choix';
    if (q.choix.filter(function (k) { return cle(k) === c; }).join() !== q.bon) return 'plusieurs bonnes réponses';
    if (q.genre === 'rime' && q.choix.some(function (k) { return proches.indexOf(cle(k)) >= 0 || cle(k) === '?'; })) return 'rime voisine';
    if (q.genre === 'debut' && q.choix.filter(function (k) { return proches.indexOf(cle(k)) >= 0; }).length > (niv === 3 ? 1 : 0)) return 'début voisin';
    if (q.choix.some(function (k) { return MOTS[k].grand; })) return 'mot de grand';
    return '';
  },
  chasse: function (q, niv) {
    var s = q.son, non = [s].concat(M.sons[s].proches);
    if (q.choix.length !== (niv === 1 ? 4 : 6) || !unique(q.choix)) return 'nombre d’images';
    if (q.bons.length < 2 || q.bons.length > 4) return 'nombre de bonnes images';
    if (q.choix.some(function (k) { return (MOTS[k].flou || []).indexOf(s) >= 0; })) return 'mot flou';
    if (!q.bons.every(function (k) { return MOTS[k].v.indexOf(s) >= 0 && q.choix.indexOf(k) >= 0; })) return 'bonne image sans le son';
    if (q.choix.some(function (k) { return q.bons.indexOf(k) < 0 && MOTS[k].v.some(function (v) { return non.indexOf(v) >= 0; }); })) return 'piège avec le son';
    return '';
  },
  qcm: function (q, niv) {
    if (!unique(q.choix) || q.choix.indexOf(q.bon) < 0 || q.choix.length < 2) return 'choix';
    if (q.forme === 'lettre') {
      if (q.bon !== MOTS[q.mot].m.charAt(0).toUpperCase() || q.choix.length !== niv + 1) return 'lettre';
      if (niv < 3 && q.choix.some(function (l) { return (B.LETTRES_PROCHES[q.bon] || '').indexOf(l) >= 0; })) return 'lettre voisine';
      if (/[CKQS]/.test(q.bon) && q.choix.some(function (l) { return l !== q.bon && /[CKQS]/.test(l); })) return 'C, K, Q, S ensemble';
    }
    if (q.forme === 'cache') {
      var mot = MOTS[q.mot].m; if (q.avant + q.bon + q.apres !== mot) return 'le mot ne se reforme pas';
      if (q.choix.length !== (niv === 1 ? 3 : 4)) return 'nombre de choix';
      for (var i = 0; i < q.choix.length; i++) {
        var x = q.choix[i], f = q.avant + x + q.apres; if (x === q.bon) continue;
        if (M.pareils(x, q.bon)) return 'piège qui se prononce pareil : ' + x;
        if (B.FAUX_AMIS.indexOf(f) >= 0 || LEXIQUE.has(f) || Object.keys(MOTS).some(function (k) { return MOTS[k].m === f; })) return 'piège qui fait un vrai mot : ' + f;
        formes[f] = 1;
      }
    }
    if (q.forme === 'grand') {
      if (q.choix.length < 2 || q.choix.length > 4) return 'nombre de choix';
      if (q.genre === 'trou' && q.phrase.split('___').length !== 2) return 'il faut un seul trou';
      if (!q.regle || q.choix.some(function (c) { return c !== q.bon && !(q.aides ? q.aides[c] : q.aide); })) return 'une erreur sans aide';
      return '';
    }
    if (q.forme === 'famille' && (q.choix.length !== 4 || q.famille.indexOf(q.bon) >= 0)) return 'famille';
    if (q.forme === 'genre' && q.mot && (MOTS[q.mot].g === 'm') !== (q.bon === 'un')) return 'genre';
    if (q.forme === 'pluriel' && q.choix.length !== 3) return 'pluriel';
    if (q.forme === 'fin' && (q.choix.join() !== 's,x' || q.singulier + q.bon !== q.pluriel)) return 'fin du pluriel';
    // tout ce qui s'affiche comme un mot est un vrai mot (les lettres et les graphèmes à choisir ne sont pas des mots)
    if (q.forme !== 'lettre' && q.forme !== 'cache' && q.forme !== 'fin') {
      var faux = q.choix.concat([q.texte || '', q.masculin || '', q.singulier || '', q.phrase || '']).filter(function (t) { return motsDe(t).some(function (w) { return !LEXIQUE.has(w); }); });
      if (faux.length) return 'mot absent du lexique : ' + faux.join(', ');
    }
    if (q.forme === 'feminin' || q.forme === 'pluriel') {   // un piège ne redonne ni la question ni un mot qui se dit comme la réponse
      if (q.forme === 'feminin' && q.choix.indexOf(q.masculin) >= 0) return 'le masculin parmi les choix';
    }
    return '';
  },
  ordre: function (q, niv, id) {
    var reste = q.pieces.slice(), ok = q.solution.every(function (s) { var i = reste.indexOf(s); if (i < 0) return false; reste.splice(i, 1); return true; });
    if (!ok) return 'il manque une pièce';
    if (q.solution.join('') !== (q.forme === 'lettres' ? M.majuscules(q.texte) : q.texte)) return 'la solution ne fait pas le mot';
    if (unique(q.solution) && q.pieces.join('|') === q.solution.join('|')) return 'déjà dans l’ordre';
    if (reste.some(function (s) { return q.solution.indexOf(s) >= 0; })) return 'intrus identique à une pièce';
    var attendu = { assemble: [0, 1, 0], syllabes: [0, 2, 1], anagramme: [0, 0, 0], grandsmots: [0, q.solution.length < 6 ? 1 : 0, q.solution.length < 6 ? 1 : 0] }[id][niv - 1];
    if (reste.length !== attendu) return 'nombre d’intrus : ' + reste.length;
    if (q.forme === 'lettres') {
      var tri = function (m) { return M.majuscules(m).split('').sort().join(''); };
      if (Object.keys(MOTS).some(function (k) { return k !== q.mot && tri(MOTS[k].m) === tri(q.texte); })) return 'deux mots avec les mêmes lettres';
    }
    if (id === 'assemble' && reste.length) {   // aucun autre mot illustré ne doit pouvoir se fabriquer
      var autre = Object.keys(MOTS).filter(function (k) { if (k === q.mot || MOTS[k].s.length !== q.solution.length) return false; var r2 = q.pieces.slice(); return MOTS[k].s.every(function (s) { var i = r2.indexOf(s); if (i < 0) return false; r2.splice(i, 1); return true; }); });
      if (autre.length) return 'on peut aussi fabriquer ' + autre.join(', ');
    }
    return '';
  }
};
[4, 7, 9].forEach(function (age) {
  M.activites[age].forEach(function (act) {
    [1, 2, 3].forEach(function (niv) {
      var fautes = {}, vus = {}, n;
      for (n = 0; n < 400; n++) {
        var serie = M.fabriquer(act.id, niv, graine(n + niv * 1000));
        if (serie.length !== M.longueur[age]) fautes['longueur ' + serie.length] = n;
        var cles = serie.map(function (q) { return q.cible || q.mot || q.texte || q.phrase || q.masculin || q.singulier || (q.famille || []).join() || q.son; });
        if (!unique(cles) && act.id !== 'son') fautes['question en double : ' + cles.join(',')] = n;
        serie.forEach(function (q, i) { var f = CONTROLES[q.t](q, niv, act.id); if (f) fautes[f + ' (' + cles[i] + ')'] = n; vus[cles[i]] = 1; });
      }
      Object.keys(fautes).slice(0, 6).forEach(function (f) { dire(false, age + ' ans, ' + act.id + ', niveau ' + niv, f + ' [tirage ' + fautes[f] + ']'); });
      dire(true, 'ok');
      console.log('  ' + (Object.keys(fautes).length ? 'FAUX ' : 'ok   ') + age + ' ans · ' + act.titre + ' · niveau ' + niv + ' : ' + Object.keys(vus).length + ' questions différentes');
    });
  });
});

titre('Les faux mots du « son caché » (jamais affichés : seul le graphème l’est), à relire : aucun ne doit être un vrai mot');
console.log('  ' + Object.keys(formes).sort().join(' '));

console.log('\n' + (erreurs ? erreurs + ' erreur(s) sur ' + total + ' contrôles.' : 'Tout est bon : ' + total + ' contrôles.'));
process.exit(erreurs ? 1 : 0);
