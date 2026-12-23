// node verifier.js : relit missions.js et vérifie que chaque manche est jouable, dans TOUTES ses variantes (une bonne réponse parmi
// les choix, une aide qui explique pour chaque mauvaise réponse, quelque chose à retenir à la fin). Sort avec un code d'erreur au moindre écart.
'use strict';
var M = require('./missions.js'), erreurs = 0, formes = 0;
function dire(ok, texte) { if (!ok) { erreurs++; console.log(' RATÉ ' + texte); } }
function sansDouble(t) { return t.every(function (x, i) { return t.indexOf(x) === i; }); }
// tous les textes : apostrophes courbes, pas de points de suspension tapés, pas d'espace double, une majuscule et une ponctuation finale
function texte(s, ou) {
  dire(typeof s === 'string' && s.length > 0, ou + ' : texte absent');
  if (typeof s !== 'string') return;
  dire(!/'|\.\.\.|  |"/.test(s), ou + ' : typographie (apostrophe droite, guillemet droit, « ... » ou double espace) dans « ' + s + ' »');
  dire(!/[^ ][?!;:»]|«[^ ]/.test(s.replace(/\d:\d/g, '')), ou + ' : espace manquante avant ? ! ; : » ou après « dans « ' + s + ' »');
  dire(/[.!?…»)]$/.test(s), ou + ' : pas de ponctuation finale dans « ' + s + ' »');
}
function formesDe(m) { return m.var ? m.var.map(function (v) { var x = {}, c; for (c in m) if (c !== 'var') x[c] = m[c]; for (c in v) x[c] = v[c]; return x; }) : [m]; }
[4, 7].forEach(function (age) {
  dire(M[age].length === 8, age + ' ans : 8 missions (la sauvegarde et les paquets de cartes en dépendent)');
  M[age].forEach(function (mi, i) {
    dire(mi.id && mi.titre && mi.icone && mi.manches.length >= 3, age + ' ans, mission ' + (i + 1) + ' : identifiant, titre, icône et au moins 3 manches');
    (mi.permute || []).forEach(function (g) { dire(g.every(function (k) { return k >= 0 && k < mi.manches.length && mi.manches[k].type !== 'info' && mi.manches[k].type !== 'cycle' && !mi.manches[k].suit; }), age + ' ans, mission ' + (i + 1) + ' : groupe à permuter ' + g.join()); });
    mi.manches.forEach(function (base, k) {
      if (base.suit) dire(k > 0 && base.var && mi.manches[k - 1].var && base.var.length === mi.manches[k - 1].var.length, age + ' ans, mission ' + (i + 1) + ', manche ' + (k + 1) + ' : « suit » demande autant de variantes que la manche d’avant');
      formesDe(base).forEach(function (m, v) {
        var ou = age + ' ans, mission ' + (i + 1) + ', manche ' + (k + 1) + (base.var ? ' variante ' + (v + 1) : '') + ' (' + m.type + ')'; formes++;
        texte(m.q, ou + ', consigne'); if (m.q2) texte(m.q2, ou + ', consigne bis');
        dire(m.type === 'info' || m.type === 'cycle' || !!m.savoir, ou + ' : quelque chose à retenir');
        if (m.savoir) { texte(m.savoir, ou + ', à retenir'); dire(m.savoir.length >= 20, ou + ' : « ' + m.savoir + ' » ne laisse rien de précis à retenir'); }
        if (m.aide) texte(m.aide, ou + ', aide'); if (m.aides) Object.keys(m.aides).forEach(function (o) { texte(m.aides[o], ou + ', aide « ' + o + ' »'); });
        if (m.options) dire(sansDouble(m.options), ou + ' : une réponse est proposée deux fois');
        if (m.type === 'choix') { dire(m.options.indexOf(m.bon) >= 0, ou + ' : la bonne réponse est proposée'); m.options.forEach(function (o) { dire(o === m.bon || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
        if (m.type === 'multi') { dire(m.bons.every(function (b) { return m.options.indexOf(b) >= 0; }) && m.bons.length < m.options.length, ou + ' : les bonnes réponses sont proposées, avec des intrus'); m.options.forEach(function (o) { dire(m.bons.indexOf(o) >= 0 || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
        if (m.type === 'regle') dire(m.cible >= -20 && m.cible <= 40 && m.cible !== m.tab.v && !!m.aide, ou + ' : cible atteignable');
        if (m.type === 'ordre') dire(m.ordre.slice().sort().join() === m.options.slice().sort().join() && m.ordre.every(function (o) { return m.aides && m.aides[o]; }), ou + ' : mêmes étiquettes, une aide pour chaque étape');
        if (m.type === 'orbite') dire(['printemps', 'ete', 'automne', 'hiver'].indexOf(m.bon) >= 0 && !!m.aide, ou + ' : une saison à trouver');
        if (m.type === 'carte') { dire(Object.keys(m.bulletin).length >= 2, ou + ' : au moins deux régions'); Object.keys(m.bulletin).forEach(function (z) { dire(['nord', 'sud', 'est', 'ouest', 'centre'].indexOf(z) >= 0 && m.palette.indexOf(m.bulletin[z]) >= 0, ou + ' : ' + z + ' = ' + m.bulletin[z]); dire(m.q.indexOf(z) >= 0, ou + ' : la consigne ne parle pas de « ' + z + ' »'); }); }
        if (m.tab && m.tab.k === 'thermo') dire(m.tab.v >= -20 && m.tab.v <= 40, ou + ' : température hors du thermomètre');
        if (m.tab && m.tab.k === 'thermo' && m.type === 'choix' && /°C$/.test(m.bon)) dire(m.bon === (m.tab.v < 0 ? '−' + (-m.tab.v) : m.tab.v) + ' °C', ou + ' : le thermomètre montre ' + m.tab.v + ' et la bonne réponse est ' + m.bon);
        if (m.tab && m.tab.k === 'pluvio' && m.type === 'choix' && / mm$/.test(m.bon)) dire(m.bon === m.tab.mm + ' mm' && m.tab.mm <= 50, ou + ' : le pluviomètre montre ' + m.tab.mm + ' et la bonne réponse est ' + m.bon);
        if (m.tab && m.tab.k === 'compte') dire(m.bon === (m.tab.sec / 3) + ' km', ou + ' : ' + m.tab.sec + ' secondes et ' + m.bon);
        if (m.tab && m.tab.k === 'jours') m.tab.jours.forEach(function (j) { dire(j[1] > 0 && j[1] <= 50 && j[1] % 5 === 0, ou + ' : ' + j[0] + ' ' + j[1] + ' mm illisible sur la jauge'); });
      });
    });
  });
  console.log(age + ' ans : ' + M[age].length + ' missions, ' + M[age].reduce(function (n, mi) { return n + mi.manches.length; }, 0) + ' manches');
});
dire(M.CYCLE.length === 5, 'le cycle de l’eau a cinq étapes');
M.CYCLE.forEach(function (e, k) { texte(e.q, 'cycle ' + (k + 1) + ', consigne'); texte(e.aide, 'cycle ' + (k + 1) + ', aide'); texte(e.savoir, 'cycle ' + (k + 1) + ', à retenir'); });
Object.keys(M.OPT).forEach(function (o) { dire(!/'/.test(M.OPT[o]), 'étiquette « ' + o + ' »'); });
console.log(formes + ' formes de manches relues. ' + (erreurs ? erreurs + ' problème(s)' : 'Tout est jouable.'));
process.exit(erreurs ? 1 : 0);
