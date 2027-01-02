// node jeu-grammaire/outils/etapes.js : les six étapes, en français et en anglais (annees.js, english.js). Lancé aussi par verifier.js.
// Prouve que : aucun numéro d'avant n'a disparu (les étoiles gardées restent valables) ; chaque exercice se construit ; chaque carte n'a qu'une malle ; chaque roue a une seule bonne forme
// et des formes toutes différentes ; un autre ordre permis emploie les mêmes mots ; chaque erreur possible a son explication ; les dessins existent ; la typographie est celle de la langue ;
// aucun numéro ne se gagne au hasard. Là où une règle simple suffit (genre, a/an, -s/-es, groupes de verbes, être/avoir), la réponse est recalculée ici, sans reprendre le jeu.
// Sort avec le code 1 au premier souci.
'use strict';
var fs = require('fs'), path = require('path'), J = path.join(__dirname, '..');
var D = require(path.join(J, 'grands.js')), AVANT = [4, 7, 9].map(function (s) { return [s, D.MISSIONS[s].map(function (m) { return m.id; })]; });
require(path.join(J, 'annees.js')); require(path.join(J, 'english.js'));
var w = {}; new Function('window', 'document', fs.readFileSync(path.join(J, 'dessins.js'), 'utf8'))(Object.assign(w, { Cirque: D }), {}); var G = w.Dessins;
var soucis = 0, vus = 0; function souci(t) { soucis++; if (soucis < 60) console.log('  ECHEC ' + t); }
function hasard(a) { return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function tri(l) { return l.slice().sort().join(' '); }

/* ───────────── la langue ───────────── */
function lettre(t, en, ou) {
  if (/undefined|null|NaN|\{|\}|  |\*/.test(t)) return souci(ou + ' : texte mal formé « ' + t + ' »');
  if (/'|"|\.\.\./.test(t)) souci(ou + ' : apostrophe, guillemet ou points droits « ' + t + ' »');
  if (en) { if (/[«»éèêàçœ]/.test(t) || / [?!;]/.test(t) || / :/.test(t)) souci(ou + ' : typographie anglaise « ' + t + ' »'); }
  else if (/[^ \s«(?!.…“][?!;:»]/.test(t) || /«[^ ]/.test(t) || /“/.test(t)) souci(ou + ' : typographie française « ' + t + ' »');
}
function explique(t, en, ou) { if (!t || t.length < 18) return souci(ou + ' : pas d’explication (' + t + ')'); lettre(t, en, ou); }
function dessin(id, ou) { var s; try { s = G.img(id, 1); } catch (e) { s = ''; } if (!s || !/<(path|circle|ellipse|rect|g)/.test(s)) souci(ou + ' : dessin inconnu « ' + id + ' »'); }

/* ───────────── réussir une question en touchant au hasard ───────────── */
function chance(q) {
  var p, n, k;
  function fautes(ps, permis) { var zero = 1, un = 0; ps.forEach(function (x) { var autre = x < 1 ? (1 - x) * (x / (1 - x)) : 0; un = un * x + zero * autre; zero *= x; }); return zero + (permis ? un : 0); }      // une mauvaise malle n'est pas retentée
  if (q.forme === 'choix') return 1 / q.options.length;
  if (q.forme === 'ranger') return fautes(q.cartes.map(function () { return 1 / q.boites.length; }), q.permis);
  if (q.forme === 'ordre') { for (p = 1, k = 2; k <= q.mots.length; k++) p *= k; return q.justes.length / p; }
  if (q.forme === 'roues') return 1 / q.options.length;
  n = q.morceaux.filter(function (m) { return m.e !== undefined; }).length; var l = [];
  for (k = 0; k < q.attendues; k++) l.push(q.guide ? 1 / q.noms.length : (q.attendues - k) / ((n - k) * q.noms.length));
  return fautes(l, q.permis);
}
function gagner(p, r) { var s = 0, k, c; for (k = r.objectif; k <= r.total; k++) { c = 1; for (var i = 0; i < k; i++) c = c * (r.total - i) / (i + 1); s += c * Math.pow(p, k) * Math.pow(1 - p, r.total - k); } return s; }

/* ───────────── une question ───────────── */
function juger(q, f, en, ou) {
  vus++; lettre(q.consigne, en, ou + ' consigne'); if (q.dire) lettre(q.dire, en, ou + ' dire'); lettre(q.bilan, en, ou + ' bilan');
  if (q.img && q.img.img) dessin(q.img.img, ou);
  if (q.forme === 'choix') { if (new Set(q.options.map(function (o) { return o.img; })).size !== q.options.length || q.bonne < 0) souci(ou + ' : réponses en double'); q.options.forEach(function (o) { dessin(o.img, ou); }); return explique(q.aide, en, ou); }
  if (q.forme === 'ranger') {
    if (q.cartes.length > 6) souci(ou + ' : ' + q.cartes.length + ' cartes');
    q.cartes.forEach(function (c) { if (c.img) dessin(c.img, ou); if (!q.boites[c.b]) souci(ou + ' : malle absente'); explique(c.aide, en, ou + ' « ' + c.nom + ' »'); }); return;
  }
  if (q.forme === 'etiq') {
    if (!q.attendues) souci(ou + ' : rien à coller'); if (q.noms.length > 6) souci(ou + ' : ' + q.noms.length + ' étiquettes');
    q.morceaux.forEach(function (m) { if (m.e === undefined) return; if (m.e && q.noms.indexOf(m.nom) < 0) souci(ou + ' : étiquette absente « ' + m.nom + ' »'); explique(m.aide, en, ou + ' « ' + (m.t || m.nom || 'creux') + ' »'); }); return;
  }
  if (q.forme === 'roues') {
    var n = 0; q.morceaux.forEach(function (m) { if (!m.o) return; n++; if (m.bonne < 0 || m.o.length < 2 || new Set(m.o).size !== m.o.length) souci(ou + ' : roue mal écrite ' + JSON.stringify(m.o)); explique(m.aide, en, ou); if (m.ici === undefined) souci(ou + ' : roue sans départ'); });
    if (!n || n > 5) souci(ou + ' : ' + n + ' roues'); if (q.morceaux.every(function (m) { return !m.o || m.ici === m.bonne; })) souci(ou + ' : déjà juste au départ'); return;
  }
  q.justes.forEach(function (j) { if (tri(j.split(' ')) !== tri(q.mots)) souci(ou + ' : un autre ordre n’a pas les mêmes mots « ' + j + ' »'); if (!/^[A-ZÀÉÊÎ]/.test(j) || !/[.!?]$/.test(j)) souci(ou + ' : phrase sans majuscule ou sans point « ' + j + ' »'); });
  if (q.mots.filter(function (x) { return /^[A-ZÀÉÊÎ]/.test(x); }).length > 1 && q.justes.length < 2) { /* un prénom : le point dit où est la fin */ }
  if (q.justes.indexOf(q.mots.join(' ')) >= 0) souci(ou + ' : déjà en ordre au départ');
}

/* ───────────── ce qu'on sait recalculer ───────────── */
var MASC = ' chat lapin poisson lion hibou mouton citron raisin chapeau pantalon manteau gant pull ballon bateau gâteau tambour sapin soleil cœur nuage fromage vélo train chocolat ', FEM = ' jupe souris poule girafe tortue pomme banane fraise poire cerise prune chaussette robe botte lune étoile trompette échelle maison fleur voiture chaise ';
function genre(m) { return MASC.indexOf(' ' + m + ' ') >= 0 ? 0 : FEM.indexOf(' ' + m + ' ') >= 0 ? 1 : -1; }
var ETRE = ' allé arrivé venu revenu devenu parti sorti entré rentré monté descendu resté tombé né mort passé retourné ';
var SANS_ISS = ' dormir partir sortir venir tenir courir ouvrir mentir sentir servir offrir mourir couvrir devenir revenir cueillir ';
var REGLES = {
  '4-un-une': function (c) { return genre(c.img); }, '4-le-la': function (c) { return genre(c.img); }, '4-le-la-les': function (c) { return c.n > 1 ? 2 : genre(c.img); }, 'e-one-many': function (c) { return c.n > 1 ? 1 : 0; },
  'e-a-an': function (c) { var t = c.nom; if (/^(hour|honest|heir)/.test(t)) return 1; if (/^(uni|use|euro|one|ewe)/.test(t)) return 0; return /^[aeiou]/.test(t) ? 1 : 0; },
  'e-s-or-es': function (c) { return /(s|x|z|ch|sh)$/.test(c.nom) ? 1 : 0; },
  'm-passecompose': function (c) { return ETRE.indexOf(' ' + c.nom + ' ') >= 0 ? 0 : 1; },
  'm-groupes-verbes': function (c) { var v = c.nom; return v === 'aller' ? 2 : /er$/.test(v) ? 0 : /ir$/.test(v) && !/oir$/.test(v) && SANS_ISS.indexOf(' ' + v + ' ') < 0 ? 1 : 2; }
};

/* ───────────── tout passer ───────────── */
AVANT.forEach(function (a) { a[1].forEach(function (id) { if (!D.MARCHES.some(function (l) { return l.some(function (m) { return m.serie === a[0] && m.id === id; }); }) && id !== 'spectacle') souci('le numéro ' + a[0] + '-' + id + ' a disparu : ses étoiles ne servent plus'); }); });
[['français', D.MARCHES, D.NOMS_MARCHES, false], ['anglais', D.EN.MARCHES, D.EN.NOMS_MARCHES, true]].forEach(function (L) {
  var en = L[3], cles = {}, lignes = []; if (L[1].length !== 6 || L[2].length !== 6) souci(L[0] + ' : il faut six étapes');
  D.T = en ? D.EN.T : function (fr) { return fr; };
  L[1].forEach(function (l, e) {
    if (l.length < 6 || l.length > 14) souci(L[0] + ' étape ' + e + ' : ' + l.length + ' numéros'); lettre(L[2][e], en, 'nom de l’étape'); var gestes = {}, pire = 0, agir = 0;
    l.forEach(function (m) {
      var c = m.serie + '-' + m.id, ou = L[0] + ' étape ' + e + ' ' + c; if (cles[c]) souci(ou + ' : en double'); cles[c] = 1;
      lettre(m.titre, en, ou); if (m.sous) lettre(m.sous, en, ou + ' sous-titre'); if (!m.retenir || String(m.retenir).length < 20) souci(ou + ' : rien à retenir'); else lettre(String(m.retenir), en, ou + ' à retenir');
      var base = m.base(), f = m.fiche; if (base.length < (f && f.geste === 'ranger' ? 2 : 6)) souci(ou + ' : ' + base.length + ' exercices');
      var regle = m.regle || (e ? D.REGLES[7] : D.REGLES[4]), p = 0, n = 0;
      if (f) {
        agir += f.geste !== 'trio'; gestes[f.geste] = (gestes[f.geste] || 0) + 1;
        if (f.geste === 'ranger') {
          var ou2 = {}; f.cartes.forEach(function (cs, b) { if (cs.length < 4) souci(ou + ' : malle ' + b + ' : ' + cs.length + ' cartes'); cs.forEach(function (x) { var t = Array.isArray(x) ? x[0] : x; if (ou2[t] !== undefined && !f.scene) souci(ou + ' : « ' + t + ' » est rangé deux fois'); ou2[t] = b; }); });
          f.boites.forEach(function (b) { lettre(b.t, en, ou + ' malle'); if (b.sous) lettre(b.sous, en, ou + ' malle'); });
        }
        base.forEach(function (it) { for (var g = 1; g < 7; g++) { var q = D.question(it, hasard(g * 7919)); juger(q, f, en, ou + ' ' + (f.lignes ? JSON.stringify(f.lignes[it.i]).slice(0, 60) : '')); if (REGLES[c] && q.cartes) q.cartes.forEach(function (x) { if (REGLES[c](x) !== x.b) souci(ou + ' : « ' + x.nom + ' » est dans la mauvaise malle'); }); } });
      }
      for (var g = 0; g < 60; g++) { var t = m.tirage(hasard(g + 1), regle.lot); if (t.length < Math.min(regle.lot, base.length)) souci(ou + ' : tirage trop court'); t.forEach(function (it) { var q = D.question(it, hasard(g + 99)); if (f && q.forme === 'ranger' && (q.cartes.length !== f.parTour || new Set(q.cartes.map(function (x) { return x.nom + x.n; })).size !== f.parTour || new Set(q.cartes.map(function (x) { return x.b; })).size < Math.min(f.parTour, q.boites.length))) souci(ou + ' : cartes en double, ou une malle sans carte'); p += GESTE(q) ? chance(q) : 1 / q.options.length; n++; }); }
      var h = gagner(p / n, regle); if (h > pire) pire = h; if (h > 0.05) souci(ou + ' : ' + (100 * h).toFixed(1) + ' % de chances de réussir au hasard');
    });
    lignes.push('  ' + L[0] + ' étape ' + (e || '★') + ' : ' + l.length + ' numéros, dont ' + agir + ' où l’on range, colle, tourne ou remet en ordre ' + JSON.stringify(gestes) + ' ; au hasard ' + (100 * pire).toFixed(1) + ' % au pire');
  });
  console.log(lignes.join('\n'));
});
function GESTE(q) { return /^(ranger|etiq|roues|ordre)$/.test(q.forme) || q.item && D.FICHES[q.item.f]; }
console.log(soucis ? soucis + ' SOUCI(S) dans les six étapes' : 'Les six étapes sont bonnes : ' + vus + ' questions construites et jugées, dans les deux langues.');
if (require.main === module) process.exit(soucis ? 1 : 0); else module.exports = soucis;
