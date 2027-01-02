// node jeu-orthographe/outils/etapes.js : les six étapes, en français (annees.js) et en anglais (english.js). Lancé aussi par verifier.js.
// Prouve que : aucune mission d'avant n'a disparu ; chaque exercice se construit ; une carte n'a qu'un panier ; une roue a une seule bonne forme ; les blocs refont le mot, et aucun bloc en trop ne le refait ;
// chaque erreur possible a son explication ; les dessins existent ; la typographie est celle de la langue ; le mot complété est un vrai mot (liste relue, à la fin). Là où une règle suffit, la réponse est recalculée ici.
// Sort avec le code 1 au premier souci.
'use strict';
var path = require('path'), J = path.join(__dirname, '..'), Mots = require(path.join(J, 'petits.js')); require(path.join(J, 'grands.js'));
var AVANT = [3, 4, 7, 9].map(function (s) { return [s, Mots.M[s].map(function (m) { return m.id; })]; });
require(path.join(J, 'annees.js')); require(path.join(J, 'english.js'));
var Images = require(path.join(J, 'images.js')), D = Mots.Gestes, soucis = 0, vus = 0;
var DEJA = {}; function souci(t) { if (DEJA[t]) return; DEJA[t] = 1; soucis++; if (soucis < 60) console.log('  ECHEC ' + t); }
function hasard(a) { return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function lettre(t, en, ou) {
  t = String(t); if (/undefined|null|NaN|\{|\}|  |\*/.test(t)) return souci(ou + ' : texte mal formé « ' + t + ' »');
  if (/'|"|\.\.\./.test(t)) souci(ou + ' : apostrophe, guillemet ou points droits « ' + t + ' »');
  if (en) { if (/[«»éèêàçœ]/.test(t) || / [?!;]/.test(t) || / :/.test(t)) souci(ou + ' : typographie anglaise « ' + t + ' »'); }
  else if (/[^ \s«(?!.…“][?!;:»]/.test(t) || /«[^ ]/.test(t) || /“/.test(t)) souci(ou + ' : typographie française « ' + t + ' »');
}
function explique(t, en, ou, court) { if (!t || t.length < (court || 18)) return souci(ou + ' : pas d’explication (' + t + ')'); lettre(t, en, ou); }
function dessin(k, ou) { var s = ''; try { s = Images.image(String(k).split('*')[0]); } catch (e) { /* absent */ } if (!/<(path|circle|ellipse|rect|g)/.test(s)) souci(ou + ' : dessin inconnu « ' + k + ' »'); }

/* ───────────── un geste ───────────── */
function geste(q, f, en, ou) {
  lettre(q.consigne, en, ou + ' consigne'); if (q.dire) lettre(q.dire, en, ou + ' dire'); lettre(q.bilan, en, ou + ' bilan'); if (q.img && q.img.img) dessin(q.img.img, ou);
  if (q.forme === 'ranger') {
    if (q.cartes.length > 6 || q.cartes.length < 4) souci(ou + ' : ' + q.cartes.length + ' cartes');
    q.cartes.forEach(function (c) { if (c.img) dessin(c.img, ou); if (!q.boites[c.b]) souci(ou + ' : panier absent'); explique(c.aide, en, ou + ' « ' + c.nom + ' »'); }); return;
  }
  if (q.forme === 'etiq') {
    if (!q.attendues || q.noms.length < 2 || q.noms.length > 6 || new Set(q.noms).size !== q.noms.length) souci(ou + ' : étiquettes ' + q.noms);
    q.morceaux.forEach(function (m) { if (m.e === undefined) return; if (m.e && q.noms.indexOf(m.nom) < 0) souci(ou + ' : étiquette absente « ' + m.nom + ' »'); explique(m.aide, en, ou + ' « ' + m.nom + ' »'); if (m.mot) mot(m.mot, en, ou); }); return;
  }
  if (q.forme === 'roues') {
    var n = 0; q.morceaux.forEach(function (m) { if (!m.o) return; n++; if (m.bonne < 0 || m.o.length < 2 || new Set(m.o).size !== m.o.length) souci(ou + ' : roue mal écrite ' + JSON.stringify(m.o)); explique(m.aide, en, ou); mot(m.o[m.bonne], en, ou); });
    if (!n || n > 5) souci(ou + ' : ' + n + ' roues'); if (q.morceaux.every(function (m) { return !m.o || m.ici === m.bonne; })) souci(ou + ' : déjà juste au départ'); return;
  }
  // l'ordre du dictionnaire, refait ici
  var tri = q.mots.slice().sort(function (a, b) { return a.localeCompare(b, en ? 'en' : 'fr'); }); if (q.justes.length !== 1 || q.justes[0] !== tri.join(' ')) souci(ou + ' : ordre « ' + q.justes + ' », attendu « ' + tri.join(' ') + ' »');
}
// les mots complétés sont notés : la liste entière se relit avec --mots
var MOTS = { en: {}, fr: {} }; function mot(w, en, ou) { w = String(w).toLowerCase(); MOTS[en ? 'en' : 'fr'][w] = ou; if (!/^[a-zà-ÿœ’ -]+$/.test(w)) souci(ou + ' : mot étrange « ' + w + ' »'); }

/* ───────────── une question d'un autre genre ───────────── */
function autre(q, m, en, ou) {
  var L = en ? Mots.EN.LEX : Mots.LEX;
  if (q.t === 'dictee' && q.blocs) {
    if (q.blocs.join('') !== q.ecrit || q.blocs.length < 2 || q.blocs.length > 7 || q.blocs.length + q.plus.length > 8) souci(ou + ' : blocs'); q.plus.forEach(function (x) { if (q.blocs.indexOf(x) >= 0) souci(ou + ' : bloc en trop déjà dans le mot'); });
    if (q.img) { dessin(q.img, ou); if (L[q.img].mot !== q.ecrit) souci(ou + ' : l’image ' + q.img + ' ne dit pas ' + q.ecrit); } else { explique(q.sens, en, ou, 12); if (q.sens.toLowerCase().indexOf(q.ecrit) >= 0) souci(ou + ' : la définition donne le mot'); }
    explique(q.aide, en, ou); mot(q.ecrit, en, ou); return;
  }
  if (!en) return;      // le reste, en français, est relu par verifier.js
  if (q.t === 'montre') { dessin(q.mot, ou); dessin(q.autre, ou); if (q.mot === q.autre) souci(ou + ' : deux fois la même image'); [q.dit, q.oui, q.non].forEach(function (t) { explique(t, en, ou, 15); }); }
  else if (q.t === 'jumelle') { if (q.lettre === q.autre || !/^[a-z]$/.test(q.lettre + '') || /bd|db|pq|qp|mn|nm|il|li/.test(q.lettre + q.autre)) souci(ou + ' : lettres trop proches'); [q.dit, q.oui, q.non].forEach(function (t) { explique(t, en, ou, 15); }); }
  else if (q.t === 'lettre') { if (q.choix.length < 3 || q.choix.filter(function (c) { return c === L[q.mot].mot.charAt(0); }).length !== 1) souci(ou + ' : première lettre de ' + q.mot); }
  else if (q.t === 'syllabes') { if (L[q.mot].syll.join('') !== L[q.mot].mot || L[q.mot].syll.length > 3) souci(ou + ' : syllabes'); }
  else if (q.t === 'faute') { var x = Mots.morceaux(q).filter(function (y) { return y.bon; }); if (x.length !== 1 || x[0].choix.length < 2 || new Set(x[0].choix.concat(x[0].faute)).size !== x[0].choix.length + 1) souci(ou + ' : faute mal écrite'); explique(q.indice, en, ou, 15); explique(q.aide, en, ou); lettre(Mots.pleine(q), en, ou); }
  else souci(ou + ' : genre inconnu ' + q.t);
}

/* ───────────── ce qu'une règle sait refaire ───────────── */
var VO = /[aeiou]/, DOUX = /^[eiyéèê]/;
var REGLES = {      // rend le numéro du panier attendu, d'après le mot seul
  'e-y-ies': function (w) { return VO.test(w.slice(-2, -1)) ? 1 : 0; }, 'e-ing': function (w) { return /e$/.test(w) ? 0 : /^[^aeiou]*[aeiou][^aeiouwxy]$/.test(w) ? 1 : 2; },
  'e-ly': function (w) { return /y$/.test(w) ? 1 : /[^aeiou]le$/.test(w) ? 2 : 0; }, 'e-ous': function (w) { return /[^aeiou]y$/.test(w) ? 2 : /e$/.test(w) ? 1 : 0; },
  'm-s-z': function (w, t) { return /[aeiouéèêyœ]\*s\*[aeiouéèêy]/.test(t) ? 1 : 0; }
};
// la lettre collée, recalculée : rend l'étiquette attendue pour le mot entier
var COLLE = {
  'e-c-k': function (w, a) { return /^[eiy]/.test(a) ? 'k' : 'c'; }, 'e-ai-ay': function (w, a) { return /^[a-z]/.test(a) ? 'ai' : 'ay'; }, 'e-in-im': function (w, a) { return /^[mp]/.test(a) ? 'im' : /^l/.test(a) ? 'il' : /^r/.test(a) ? 'ir' : 'in'; }, 'e-silent-start': function (w, a) { return /^r/.test(a) ? 'w' : null; },
  'e-ei-ie': function (w, a) { return /c(ei|ie)/.test(w) ? 'ei' : 'ie'; }, 'e-cial': function (w) { return VO.test(w.slice(-5, -4)) ? 'cial' : 'tial'; }, 'm-cedille': function (w, a) { return DOUX.test(a) ? 'c' : 'ç'; }, 'm-in-im': function (w, a) { return /^[mpb]/.test(a) ? 'im' : /^l/.test(a) ? 'il' : /^r/.test(a) ? 'ir' : 'in'; }
};

AVANT.forEach(function (a) { a[1].forEach(function (id) { if (!Mots.MARCHES.some(function (l) { return l.some(function (m) { return m.serie === a[0] && m.id === id; }); })) souci('la mission ' + a[0] + '-' + id + ' a disparu : ses étoiles ne servent plus'); }); });
[['français', Mots.MARCHES, Mots.NOMS_MARCHES, false], ['anglais', Mots.EN.MARCHES, Mots.EN.NOMS_MARCHES, true]].forEach(function (L) {
  var en = L[3], cles = {}; if (L[1].length !== 6 || L[2].length !== 6) souci(L[0] + ' : il faut six étapes'); D.T = en ? Mots.EN.T : function (fr) { return fr; };
  L[1].forEach(function (l, e) {
    var n0 = vus, genres = {}; if (l.length < 8 || l.length > 14) souci(L[0] + ' étape ' + e + ' : ' + l.length + ' missions'); lettre(L[2][e], en, 'nom de l’étape');
    l.forEach(function (m) {
      var c = m.serie + '-' + m.id, ou = L[0] + ' étape ' + e + ' ' + c, f = m.fiche; if (cles[c]) souci(ou + ' : en double'); cles[c] = 1; dessin(m.icone, ou); if (m.serie !== 'm' && m.serie !== 'e') return;
      lettre(m.titre, en, ou); if (!m.retenir || m.retenir.length < 20) souci(ou + ' : rien à retenir'); else lettre(m.retenir, en, ou + ' à retenir'); if (!en && !m.s && ['dictionnaire', 'paronymes', 'savants'].indexOf(m.id) < 0) souci(ou + ' : sans savoir pour francais.js');
      genres[f ? f.geste : m.q[0].t] = 1;
      if (!f) { var tous = m.q.concat(m.plus); if (tous.length < 6) souci(ou + ' : ' + tous.length + ' questions'); tous.forEach(function (q) { vus++; autre(q, m, en, ou); }); for (var k = 0; k < 40; k++) if (Mots.tirage(m).length !== m.q.length) souci(ou + ' : tirage trop court'); return; }
      if (f.geste === 'ranger') {
        var deja = {}; f.cartes.forEach(function (cs, b) { if (cs.length < 2) souci(ou + ' : panier ' + b + ' : ' + cs.length + ' cartes'); cs.forEach(function (x) { var t = Array.isArray(x) ? x[0] : x, w = t.replace(/\*/g, ''); if (deja[w] !== undefined) souci(ou + ' : « ' + w + ' » est rangé deux fois'); deja[w] = b; if (!f.images) mot(w.replace(/ \+ /, ''), en, ou); if (REGLES[c] && REGLES[c](w, t) !== b) souci(ou + ' : « ' + w + ' » est dans le mauvais panier'); }); });
        f.boites.forEach(function (b) { lettre(b.t, en, ou + ' panier'); if (b.sous) lettre(b.sous, en, ou + ' panier'); });
      }
      for (var g = 1; g < 60; g++) Mots.tirage(m, hasard(g * 7919)).forEach(function (o) { vus++; var q = o.g, ici = ou + ' ' + (q.morceaux ? JSON.stringify(f.lignes[q.item ? q.item.i : 0] || '').slice(0, 70) : ''); geste(q, f, en, ici);
        if (q.cartes && (new Set(q.cartes.map(function (x) { return x.nom; })).size !== q.cartes.length || new Set(q.cartes.map(function (x) { return x.b; })).size < 2)) souci(ou + ' : cartes en double, ou toutes du même panier');
        if (COLLE[c]) q.morceaux.forEach(function (x, i) { if (x.e === undefined) return; var s = q.morceaux[i + 1] || {}, a = s.c && s.t || '', v = COLLE[c](x.mot, a); if (v && v !== x.nom) souci(ici + ' : « ' + x.mot + ' » attend ' + v); }); });
    });
    console.log('  ' + L[0] + ' étape ' + (e || '★') + ' : ' + l.length + ' missions, ' + (vus - n0) + ' questions jugées, gestes ' + Object.keys(genres).join(' '));
  });
});
if (process.argv.indexOf('--mots') > 0) ['fr', 'en'].forEach(function (k) { console.log(k + ' : ' + Object.keys(MOTS[k]).sort().join(' ')); });
console.log(soucis ? soucis + ' SOUCI(S) dans les six étapes' : 'Les six étapes sont bonnes : ' + vus + ' questions construites et jugées, dans les deux langues.');
if (require.main === module) process.exit(soucis ? 1 : 0); else module.exports = soucis;
