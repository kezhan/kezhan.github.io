// Contrôle du moulin à mots : node verifier.js
// 1) on relit chaque mot (syllabes, sons, dessin) ; 2) on fabrique des centaines de séries pour chaque sac et chaque niveau,
// et on exige que chaque question ait une seule bonne réponse, sans piège ambigu ;
// 3) tout mot affiché (réponse, piège, phrase, devinette) doit être dans lexique.js : aucune orthographe inventée.
'use strict';
var M = require('./donnees.js'), D = require('./dessins.js'), LEXIQUE = new Set(require('./lexique.js')), MOTS = M.mots, B = M.brut, erreurs = 0, total = 0;
function dire(ok, quoi, detail) { total++; if (!ok) { erreurs++; console.log('  FAUX ' + quoi + (detail ? ' : ' + detail : '')); } }
function titre(t) { console.log('\n' + t); }
function unique(t) { return new Set(t).size === t.length; }
// Un hasard qu'on peut rejouer (pour retrouver une série fautive).
function graine(n) { var g = n * 7919 + 17; return function () { g = (g * 16807) % 2147483647; return g / 2147483647; }; }

// Les mots d'un texte, sans la ponctuation ni le trou.
function motsDe(t) { return String(t).split(/[\s’]+/).map(function (w) { return w.replace(/[.,!?:;«»_]/g, '').toLowerCase(); }).filter(Boolean); }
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
[4, 7].forEach(function (a) { M.activites[a].forEach(function (act) { dire(D.listes.pains.indexOf(act.pain) >= 0 && M.pains[act.pain], act.id, 'pain inconnu'); }); });
console.log('  ' + Object.keys(MOTS).length + ' mots illustrés, dont ' + B.PETITS.length + ' pour les 4 ans');

titre('La typographie');
(function () {
  var textes = [];
  (function fouille(x) { if (typeof x === 'string') textes.push(x); else if (x && typeof x === 'object') Object.keys(x).forEach(function (k) { fouille(x[k]); }); })([B, M.activites, M.pains]);
  textes.forEach(function (t) {
    dire(t.indexOf("'") < 0, t, 'apostrophe droite');
    dire(!/\s$|^\s|  /.test(t), t, 'espace en trop');
  });
  // En français, on met une espace avant ; : ! ? — on le contrôle sur les phrases.
  textes.filter(function (t) { return / /.test(t); }).forEach(function (t) { dire(!/[^\s][;!?]/.test(t.replace(/___/g, 'x')) && !/[^\s]:/.test(t), t, 'espace manquante avant la ponctuation double'); });
})();

titre('Les listes des 7 ans');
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
    var attendu = { assemble: [0, 1, 0], syllabes: [0, 2, 1], anagramme: [0, 0, 0] }[id][niv - 1];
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
[4, 7].forEach(function (age) {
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

/* ---------- Les petits sacs (3 ans) et les grands sacs (9 à 12 ans) ---------- */
var P = require('./petits.js'), G = require('./grands.js'), GRAND_LEXIQUE = new Set(require('./lexique-grands.js')), B9 = G.brut;
function connus(t, ou, sauf) { motsDe(t).map(function (w) { return w.replace(/^-|…/g, ''); }).filter(Boolean).forEach(function (w) { dire(LEXIQUE.has(w) || GRAND_LEXIQUE.has(w) || (sauf || []).indexOf(w) >= 0, ou, '« ' + w + ' » n’est dans aucun lexique'); }); }
function propre(t, ou) {      // ce qui s'affiche ou se dit : typographie, rien d'oublié
  dire(typeof t === 'string' && t.length > 1 && !/undefined|null|NaN|\[object/.test(t), ou, 'texte vide ou abîmé : ' + t);
  dire(t.indexOf("'") < 0 && !/\s$|^\s|  /.test(t), ou, 'typographie : ' + t); dire(!/[^\s][;!?»](?!…)/.test(t.replace(/___/g, 'x')) && !/[^\s]:/.test(t) && !/«\S/.test(t), ou, 'espace manquante : ' + t);
  dire((t.match(/«/g) || []).length === (t.match(/»/g) || []).length, ou, 'guillemets : ' + t);
}

titre('Les petits sacs (3 ans)');
function dits(k) { return (MOTS[k].so || MOTS[k].s).map(M.dit); }
var JUSTE3 = {   // on retrouve la réponse sans regarder « bon » : la liste des images qui conviennent
  ecoute: function (q) { return q.choix.filter(function (k) { return q.texte === 'Où est ' + M.le(k) + ' ?'; }); },
  bruits: function (q) { return q.choix.filter(function (k) { return q.texte.indexOf('« ' + P.brut.BRUITS[k] + ' »') > 0; }); },
  moud: function (q) { var m = /« (.*) »/.exec(q.texte[1])[1].toLowerCase(); return q.choix.filter(function (k) { return dits(k).join('… ') === m; }); },
  echo: function (q) { return q.choix.filter(function (k) { return M.rime(k) === M.rime(q.cible); }); },
  tete: function (q) { var m = /« (.*) »/.exec(q.texte[1])[1]; return q.choix.filter(function (k) { return dits(k)[0] === m; }); },
  long: function (q) { var n = Math.max.apply(null, q.choix.map(function (k) { return dits(k).length; })); return q.choix.filter(function (k) { return dits(k).length === n; }); }
};
P.sacs.forEach(function (sac) {
  dire(D.listes.pains.indexOf(sac.pain) >= 0, sac.id, 'pain inconnu'); connus(sac.titre + ' ' + sac.quoi, sac.id, ['teau']);
  [1, 2, 3].forEach(function (niv) {
    var vus = {}, n, avant = erreurs;
    for (n = 0; n < 400 && erreurs < avant + 5; n++) {
      var serie = P.fabriques[sac.id](niv, graine(n + niv * 500)), ou = '3 ans, ' + sac.id + ' ' + niv;
      dire(serie.length === P.longueur && unique(serie.map(function (q) { return q.bon; })), ou, 'série : ' + serie.map(function (q) { return q.bon; }));
      serie.forEach(function (q) {
        dire(q.choix.length === 2 && q.choix[0] !== q.choix[1] && q.choix.every(function (k) { return MOTS[k] && (!MOTS[k].grand || sac.id === 'bruits'); }), ou, 'deux images : ' + q.choix);
        dire(JUSTE3[sac.id](q).join() === q.bon, ou, 'une seule bonne réponse : ' + q.choix + ' ; ' + q.texte);
        [q.texte, q.oui, q.non].forEach(function (t) { [].concat(t).forEach(function (u) { propre(u, ou); }); }); vus[q.choix.slice().sort().join('-') + q.bon] = 1;
      });
    }
    console.log('  ' + (erreurs > avant ? 'FAUX ' : 'ok   ') + sac.titre + ' · niveau ' + niv + ' : ' + Object.keys(vus).length + ' questions différentes');
  });
});

titre('Les grands sacs : les listes');
var alpha = new Intl.Collator('fr', { sensitivity: 'base' });
[1, 2, 3].forEach(function (n) {
  B9.DICO[n].forEach(function (t) {
    dire(unique(t.map(G.nu)) && t.length >= (n === 1 ? 3 : 4), 'dictionnaire', 'groupe : ' + t);
    dire(t.every(function (m) { return G.nu(m).slice(0, n) === G.nu(t[0]).slice(0, n); }), 'dictionnaire ' + n, 'les ' + n + ' premières lettres doivent être les mêmes : ' + t);
    if (n < 3) dire(unique(t.map(function (m) { return G.nu(m).charAt(n); })), 'dictionnaire ' + n, 'lettre ' + (n + 1) + ' en double : ' + t);
    else dire(t.some(function (m) { return m !== t[0] && G.nu(m).indexOf(G.nu(t[0])) === 0; }), 'dictionnaire 3', 'le premier mot doit être le début d’un autre : ' + t);
    connus(t.join(' '), 'dictionnaire');
  });
  var defs = {}; B9.MORCEAUX[n].forEach(function (m) { defs[m[0].join('')] = 1; });
  B9.MORCEAUX[n].forEach(function (m) {
    var mot = m[0].join(''), pieces = m[0].concat(m[2]); connus(mot + ' ' + m[1], 'morceaux'); propre(m[1], mot); dire(m[0].length === (n === 3 ? 3 : 2) && unique(pieces), mot, 'morceaux');
    pieces.forEach(function (x) { if (m[0].indexOf(x) < 0) dire(!!(B9.DEVANT[x] || B9.DERRIERE[x]), mot, 'le morceau en trop « ' + x + ' » n’a pas d’explication'); });
    // tout autre mot connu qu'on peut fabriquer doit avoir un autre sens : il est défini à part, ou on le montre à relire
    (function essai(pris) { if (pris.length === m[0].length) { var x = pris.join(''); if (x !== mot && (LEXIQUE.has(x) || GRAND_LEXIQUE.has(x)) && !defs[x]) console.log('  à relire : « ' + mot + ' » (' + m[1] + ') et « ' + x + ' »'); return; } pieces.forEach(function (p) { if (pris.indexOf(p) < 0) essai(pris.concat(p)); }); })([]);
  });
  // les homophones : la grammaire de chaque phrase confirme la réponse
  var TEST = { peux: /^(Je|Tu) ___|, (je|tu) ___/, peut: /^(Il|Elle|On) ___/, peu: /(très|un) ___/, leurs: /___ \S+s\b/, 'l’a': /(Nina|Papa) ___ (lu|réparé) /, 's’est': /(chat|Elle) ___ (endormi|levée) /, pesez: /Vous ___/, nagez: /Vous ___/, 'pesé': / a ___/, 'nagé': /J’ai ___/, peser: /Il faut ___/, nager: /allons ___/,
    la: /___ (porte|lune)/, 'ou': /(du lait|à pied) ___ (du|à)/, quant: /___ à moi/, 'l’heure': /C’est ___ de/ };
  B9.HOMO[n].forEach(function (h) {
    dire(h[0].split('___').length === 2 && unique([h[1]].concat(h[2])), h[0], 'phrase'); connus(h[0] + ' ' + h[1] + ' ' + h[2].join(' '), 'homophones'); propre(h[0], 'homophones');
    [h[1]].concat(h[2]).forEach(function (x) { dire(!!G.regle(x), h[0], 'pas de règle pour ' + x); dire(/^___/.test(h[0]) === (x.charAt(0) !== x.charAt(0).toLowerCase()), h[0], 'majuscule : ' + x); });
    var b = h[1].toLocaleLowerCase('fr-FR'); if (TEST[b]) dire(TEST[b].test(h[0]), h[0], 'la phrase ne confirme pas « ' + b + ' »');
    h[2].forEach(function (x) { x = x.toLocaleLowerCase('fr-FR'); if (TEST[x]) dire(!TEST[x].test(h[0]), h[0], 'la phrase accepte aussi « ' + x + ' »'); });
  });
  B9.NUANCES[n].forEach(function (t) { dire(unique(t[0]) && t[0].length >= 3 && t[0].length <= 4 && /^(du|de) /.test(t[1]), t[0].join(), 'nuance'); connus(t[0].join(' ') + ' ' + t[1] + ' ' + t[2], 'nuances'); });
  B9.FIGURES[n].forEach(function (f) { connus(f.join(' '), 'expressions'); }); dire(unique([].concat.apply([], B9.FIGURES[n].map(function (f) { return [f[2], f[3]]; }))), 'expressions ' + n, 'deux fois le même sens');
  B9.JUMEAUX[n].forEach(function (d) { dire(d.length === 2 && d[0][0] !== d[1][0], d[0][0], 'jumeaux'); d.forEach(function (m) { connus(m.join(' '), 'jumeaux'); dire(m[2].split('___').length === 2, m[0], 'un seul trou'); }); });
});
B9.PROCHES.forEach(function (p) { p.forEach(function (e) { dire([1, 2, 3].some(function (n) { return B9.FIGURES[n].some(function (f) { return f[1] === e; }); }), e, 'expression inconnue'); }); });
B9.CONTRAIRES.concat(B9.SYNONYMES).forEach(function (c) { connus(c[0] + ' ' + c[1], 'sens'); c[2].forEach(function (x) { dire(!!B9.DEF[x], x, 'pas de définition'); connus(x + ' ' + B9.DEF[x], 'sens'); }); });
B9.SENS.forEach(function (c) { connus(c[0], 'sens'); dire(motsDe(c[0]).filter(function (w) { return w === c[1]; }).length === 1, c[0], 'mot absent ou répété'); c[3].forEach(function (x) { dire(!!B9.DEF[x], x, 'pas de définition'); }); });
(function () {      // les racines : on la retrouve dans ses deux mots ; chaque sens, chaque langue, chaque mot n'est qu'à un endroit
  var r = B9.RACINES, cles = Object.keys(r); dire(unique(cles.map(function (k) { return r[k][0]; })), 'racines', 'deux racines avec le même sens');
  cles.forEach(function (k) { r[k][1].forEach(function (m) { dire(G.nu(m).indexOf(G.nu(k)) >= 0, k, 'racine absente de ' + m); connus(m, 'racines'); }); });
  Object.keys(B9.SAVANTS).forEach(function (m) { connus(m + ' ' + B9.SAVANTS[m][0], 'mots savants'); (B9.SAVANTS[m][1].match(/« (\S+) »/g) || []).forEach(function (x) { var p = G.nu(x.replace(/[«» ]/g, '')); dire(G.nu(m).indexOf(p) >= 0, m, 'morceau absent : ' + p); }); });
  Object.keys(B9.ADJECTIFS).forEach(function (m) { connus(m + ' ' + B9.ADJECTIFS[m].join(' '), 'adjectifs'); }); dire(unique(Object.keys(B9.ADJECTIFS).map(function (m) { return B9.ADJECTIFS[m][0]; })), 'adjectifs', 'deux adjectifs pour un nom');
  var l = B9.LANGUES, tous = [].concat.apply([], Object.keys(l).map(function (k) { return l[k][1]; })); dire(unique(tous), 'voyages', 'un mot dans deux langues'); connus(tous.join(' '), 'voyages');
  B9.VOYAGES.forEach(function (v) { dire(l[v[1]][1].indexOf(v[0]) >= 0, v[0], 'langue'); dire(v[3].every(function (x) { return l[x] && x !== v[1]; }) && unique(v[3]), v[0], 'autres langues'); connus(v[2], 'voyages'); });
  dire(unique(B9.RETOURS.map(function (x) { return x[1]; })), 'retours', 'double'); B9.RETOURS.forEach(function (x) { connus(x.join(' '), 'retours'); });
})();
console.log('  ' + GRAND_LEXIQUE.size + ' mots dans le lexique des petits et des grands sacs');

titre('Les grands sacs : les séries (400 tirages par sac et par niveau)');
// La bonne réponse, retrouvée depuis la question affichée et les tables.
var JUSTE9 = {
  homo: function (q, n) { var h = B9.HOMO[n].filter(function (x) { return x[0] === q.phrase; }); return h.length === 1 ? h[0][1] : ''; },
  contraire: function (q, n) { var t = n === 3 ? B9.SENS.filter(function (x) { return x[0] === q.phrase.replace(/[«»] ?/g, '').replace(' .', '.'); }) : (n === 1 ? B9.CONTRAIRES : B9.SYNONYMES).filter(function (x) { return '« ' + x[0] + ' »' === q.phrase; }); return t.length === 1 ? t[0][n === 3 ? 2 : 1] : ''; },
  figure: function (q, n) { return B9.FIGURES[n].filter(function (f) { return f[0] === q.phrase; })[0][2]; },
  racine: function (q, n) { return n === 1 ? B9.RACINES[q.racine][0] : n === 2 ? Object.keys(B9.SAVANTS).filter(function (m) { return B9.SAVANTS[m][0] === q.phrase; }).join() : Object.keys(B9.ADJECTIFS).filter(function (m) { return q.consigne.indexOf('« ' + B9.ADJECTIFS[m][0] + ' »') > 0; }).join(); },
  voyage: function (q, n) { return n === 1 ? q.choix.filter(function (l) { return B9.LANGUES[l][1].some(function (m) { return q.consigne.indexOf('« ' + m + ' »') > 0; }); }).join() : n === 2 ? q.choix.filter(function (m) { return B9.LANGUES[q.langue][1].indexOf(m) >= 0; }).join() : q.choix.filter(function (v) { return B9.RETOURS.some(function (r) { return r[1] === v && q.phrase.toLowerCase().indexOf(r[0]) > 0; }); }).join(); },
  presque: function (q, n) { return [].concat.apply([], B9.JUMEAUX[n]).filter(function (m) { return m[2] === q.phrase; }).map(function (m) { return m[0]; }).join(); }
};
dire(G.ages.length === G.sacs.length && G.ages.every(function (a, i) { return !i || a >= G.ages[i - 1]; }), 'âges', 'un âge par sac, dans l’ordre');
G.sacs.forEach(function (sac) {
  dire(D.listes.pains.indexOf(sac.pain) >= 0 && !!M.pains[sac.pain], sac.id, 'pain inconnu'); connus(sac.titre + ' ' + sac.quoi, sac.id);
  [1, 2, 3].forEach(function (niv) {
    var vus = {}, n, avant = erreurs, ou = 'grand sac ' + sac.id + ' ' + niv;
    for (n = 0; n < 400 && erreurs < avant + 5; n++) {
      var serie = G.fabriques[sac.id](niv, graine(n + niv * 700));
      dire(serie.length === G.longueur && unique(serie.map(function (q) { return q.cle; })), ou, 'série de six questions différentes : ' + serie.map(function (q) { return q.cle; }));
      serie.forEach(function (q) {
        vus[q.cle] = 1; propre(q.regle, ou); dire(/[.!?]$/.test(q.regle), ou, 'règle sans point : ' + q.regle);
        if (q.t === 'qcm') {
          dire(q.choix.length >= 2 && unique(q.choix) && q.choix.indexOf(q.bon) >= 0, ou, 'choix : ' + q.choix); dire(JUSTE9[sac.id](q, niv) === q.bon, ou, 'bonne réponse : ' + q.bon + ' (' + q.phrase + ')');
          q.choix.forEach(function (c) { if (c !== q.bon) { propre(q.pq[c] || '', ou); dire(/[.!?]$/.test(q.pq[c] || ''), ou, 'pas d’explication pour ' + c); } }); dire(!q.pq[q.bon] && Object.keys(q.pq).length === q.choix.length - 1, ou, 'explications : ' + Object.keys(q.pq));
          propre(q.phrase, ou); propre(q.consigne, ou);
        } else {
          propre(q.indice, ou); var reste = q.pieces.slice(); q.solution.forEach(function (x) { var i = reste.indexOf(x); dire(i >= 0, ou, 'pièce absente : ' + x); reste.splice(i, 1); }); dire(unique(q.pieces) && q.pieces.slice(0, q.solution.length).join('|') !== q.solution.join('|') || sac.id === 'morceaux', ou, 'déjà rangé : ' + q.pieces);
          if (sac.id === 'dico') { dire(q.solution.slice().sort(alpha.compare).join() === q.solution.join(), ou, 'ordre du dictionnaire : ' + q.solution); }
          if (sac.id === 'morceaux') dire(q.solution.join('') === q.texte && reste.length === 2, ou, 'morceaux'); else { dire(!reste.length, ou, 'pièce en trop'); q.solution.forEach(function (a, i) { q.solution.slice(i + 1).forEach(function (b) { propre(q.conseil(a, b), ou); }); }); }
        }
      });
    }
    console.log('  ' + (erreurs > avant ? 'FAUX ' : 'ok   ') + sac.titre + ' · niveau ' + niv + ' : ' + Object.keys(vus).length + ' questions différentes');
  });
});

console.log('\n' + (erreurs ? erreurs + ' erreur(s) sur ' + total + ' contrôles.' : 'Tout est bon : ' + total + ' contrôles.'));
process.exit(erreurs ? 1 : 0);
