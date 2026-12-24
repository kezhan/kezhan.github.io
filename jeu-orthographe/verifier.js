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

console.log(lignes.join('\n'));
console.log('\n' + (soucis ? soucis + ' souci(s) sur ' : 'Tout est bon : ') + total + ' vérifications.');
process.exit(soucis ? 1 : 0);
