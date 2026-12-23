// Vérifie tous les défis avec la simulation du jeu : node jeu-circuits/verifier.js
// Pour chaque défi : le départ n'est pas déjà gagné, l'état résolu gagne, l'enfant peut l'atteindre avec ce qu'il a le droit
// de bouger (on essaie toutes les rotations et tous les interrupteurs), et la réponse de la question est celle de la simulation.
'use strict';
var Sim = require('./sim.js'), Defis = require('./defis.js');
var erreurs = 0;

function copie(l) { return l.map(function (p) { return p ? Defis.copie(p) : null; }); }

['4', '7'].forEach(function (age) {
  var liste = Defis[age];
  console.log('\n— ' + age + ' ans : ' + liste.length + ' défis —');
  liste.forEach(function (defi, n) {
    var soucis = [], d;
    try { d = Defis.lire(defi); } catch (e) { console.log('✗ ' + (n + 1) + ' ' + e.message); erreurs++; return; }
    function joue(cases) { return Sim.simuler(d.w, d.h, cases); }
    function gagne(cases) { return Sim.gagne(defi.but, joue(cases), cases); }

    if (gagne(d.depart)) soucis.push('déjà gagné au départ');
    if (!gagne(d.solution)) soucis.push('l’état résolu ne gagne pas');
    if (joue(d.solution).court) soucis.push('court-circuit dans l’état résolu');

    // le tiroir contient bien de quoi remplir les trous
    var besoin = d.solution.filter(function (p, i) { return d.fentes[i] && p; }).length;
    if (d.tiroir.length < besoin) soucis.push('tiroir incomplet');
    d.solution.forEach(function (p, i) { if (!p && d.depart[i]) soucis.push('pièce de départ sans solution en case ' + i); });

    // recherche exhaustive : trous remplis comme prévu (les pièces posées se tournent librement à 7 ans, pas à 4),
    // puis toutes les rotations des pièces tournantes et toutes les positions des interrupteurs
    var base = copie(d.depart), libres = [], inters = [];
    d.solution.forEach(function (p, i) {
      if (d.fentes[i] && p) { base[i] = Defis.copie(p); if (age === '7' && p.t === 'fil') libres.push(i); }
      if (d.tourne[i]) libres.push(i);
      if (p && p.t === 'inter') inters.push(i);
    });
    var total = Math.pow(4, libres.length) * Math.pow(2, inters.length), gagnants = 0, k, c, j;
    if (total > 300000) soucis.push('trop de combinaisons (' + total + ')');
    else for (k = 0; k < total; k++) {
      c = copie(base);
      var reste = k;
      for (j = 0; j < libres.length; j++) { c[libres[j]].r = reste % 4; reste = (reste - reste % 4) / 4; }
      for (j = 0; j < inters.length; j++) { c[inters[j]].ferme = reste % 2 === 1; reste = (reste - reste % 2) / 2; }
      if (gagne(c)) gagnants++;
    }
    if (!gagnants) soucis.push('aucune combinaison gagnante');

    // les isolants du tiroir ne doivent pas permettre de gagner à la place d'un conducteur
    d.solution.forEach(function (p, i) {
      if (!(d.fentes[i] && p && p.t === 'objet')) return;
      d.tiroir.forEach(function (q) {
        if (q.t !== 'objet' || Sim.OBJETS[q.quoi].conduit) return;
        var t = copie(d.solution); t[i] = Defis.copie(q); t[i].r = p.r;
        if (gagne(t)) soucis.push('l’isolant ' + q.quoi + ' gagne');
      });
    });

    var note = '';
    if (defi.question) {
      var q = defi.question, t2 = copie(d.solution), amps = Sim.ampoules(t2);
      t2[amps[q.devisse]].retire = true;
      var r = joue(t2), autres = amps.filter(function (_, a) { return a !== q.devisse; });
      var restent = autres.every(function (i) { return r.cases[i].p >= Sim.ALLUMEE; });
      var eteintes = autres.every(function (i) { return r.cases[i].p < Sim.ETEINTE; });
      if (restent === eteintes || restent !== q.reste) soucis.push('la question ne correspond pas à la simulation');
      note = ' ; question : les autres ' + (restent ? 'restent allumées' : 's’éteignent');
    }
    var lum = Sim.ampoules(d.solution).map(function (i) { return Math.round(joue(d.solution).cases[i].p * 100) + ' %'; }).join(', ');
    if (soucis.length) erreurs++;
    console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + defi.titre + ' — ' + d.w + '×' + d.h + ', ' + gagnants + '/' + total +
      ' combinaisons gagnantes, ampoules à ' + lum + note + (soucis.length ? '\n    → ' + soucis.join(' ; ') : ''));
  });
  if (liste.length !== 10) { console.log('✗ il faut 10 défis'); erreurs++; }
});

// quelques vérités physiques, pour être sûr du moteur
function grille(plan) { return Defis.lire({ titre: 'test', plan: plan }); }
function lum(plan) { var d = grille(plan), r = Sim.simuler(d.w, d.h, d.solution); return { r: r, p: Sim.ampoules(d.solution).map(function (i) { return r.cases[i].p; }) }; }
function attend(nom, ok) { console.log((ok ? '✓ ' : '✗ ') + nom); if (!ok) erreurs++; }
console.log('\n— physique —');
var une = lum(['L1 A0 L2', 'L0 P0 L3']), serie = lum(['L1 A0 A0 L2', 'L0 I1 P0 L3']),
  deriv = lum(['L1 A0 L2', 'T0 A0 T2', 'L0 P0 L3']), court = lum(['L1 A0 L2', 'T0 I1 T2', 'L0 P0 L3']),
  ouvert = lum(['L1 A0 L2', 'L0 P0 .']), deux = lum(['L1 A0 I1 L2', 'L0 P0 P0 L3']), contre = lum(['L1 A0 I1 L2', 'L0 P0 P2 L3']);
attend('une ampoule seule brille à 100 %', Math.abs(une.p[0] - 1) < 0.01);
attend('deux ampoules en série : chacune à 50 % environ', Math.abs(serie.p[0] - 0.5) < 0.02 && Math.abs(serie.p[1] - serie.p[0]) < 1e-6);
attend('deux ampoules en dérivation : chacune presque à 100 %', deriv.p[0] > 0.95 && deriv.p[1] > 0.95);
attend('court-circuit : détecté, ampoule éteinte', court.r.court && court.p[0] < 0.05);
attend('circuit ouvert : aucun courant', !ouvert.r.courant && ouvert.p[0] < 1e-6);
attend('deux piles en série : ampoule deux fois plus alimentée', Math.abs(deux.p[0] - 2) < 0.05);
attend('deux piles tête-bêche : aucun courant', contre.p[0] < 1e-6);

console.log(erreurs ? '\n' + erreurs + ' problème(s).' : '\nTout est soluble.');
process.exit(erreurs ? 1 : 0);
