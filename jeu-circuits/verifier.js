// Vérifie tous les défis avec la simulation du jeu : node jeu-circuits/verifier.js
// Pour chaque défi : le départ n'est pas déjà gagné, l'état résolu gagne, l'enfant peut l'atteindre avec ce qu'il a le droit
// de bouger (on essaie toutes les rotations et tous les interrupteurs), et la réponse de la question est celle de la simulation.
// Tout est refait sur le plan vu dans une glace, puis sur 300 variantes tirées comme dans le jeu (Defis.varie) : aucune n'est
// déjà gagnée, aucune ne change le court-circuit de départ, le tiroir garde les mêmes pièces.
// Le jeu joué pour de vrai dans un navigateur, c'est outils/jouer.js.
'use strict';
var Sim = require('./sim.js'), Defis = require('./annees.js');
var erreurs = 0;

function copie(l) { return l.map(function (p) { return p ? Defis.copie(p) : null; }); }

// les défis « logiques » : toutes les façons de garnir les trous avec le tiroir, chaque pièce dans tous les sens. Une façon est bonne
// si l'un des sens gagne ; les pièces d'une même sorte ne comptent qu'une fois. Les fils tournants du plan sont bien placés.
function arrangements(d, but) {
  var trous = [], vus = {}, tous = 0, bons = 0;
  d.fentes.forEach(function (f, i) { if (f) trous.push(i); });
  function sorte(p) { return p.t + (p.f || '') + (p.quoi || ''); }
  function sens(c, k) {
    if (k === trous.length) return Sim.gagne(but, Sim.simuler(d.w, d.h, c), c);
    var p = c[trous[k]]; if (!p) return sens(c, k + 1);
    for (var r = 0; r < (p.t === 'inter' || p.f === 'I' ? 2 : 4); r++) { p.r = r; if (sens(c, k + 1)) return true; }
    return false;
  }
  (function pose(k, reste, choix) {
    if (k === trous.length) {
      var cle = choix.map(function (p) { return p ? sorte(p) : '.'; }).join(); if (vus[cle]) return; vus[cle] = 1;
      var c = copie(d.solution); trous.forEach(function (i, n) { c[i] = choix[n] ? Defis.copie(choix[n]) : null; });
      tous++; if (sens(c, 0)) bons++;
      return;
    }
    reste.forEach(function (p, n) { pose(k + 1, reste.filter(function (_, m) { return m !== n; }), choix.concat(p)); });
    if (reste.length < trous.length - k || d.solution[trous[k]] === null) pose(k + 1, reste, choix.concat(null));
  })(0, d.tiroir, []);
  return { tous: tous, bons: bons };
}

// les objets à ranger : chaque boîte sert, chaque objet a une image et une phrase, et le banc d'essai dit la même chose que la boîte
var fsT = require('fs'), codeTri = fsT.readFileSync(require('path').join(__dirname, 'tri.js'), 'utf8');
function verifieTri(defi, n) {
  var soucis = [], t = defi.tri, vus = {};
  t.objets.forEach(function (x) {
    x = x.split(':'); vus[x[1]] = (vus[x[1]] || 0) + 1;
    if (!t.boites.some(function (b) { return b[0] === x[1]; })) soucis.push(x[0] + ' : boîte inconnue');
    if (t.banc) { if (!Sim.OBJETS[x[0]] || Sim.OBJETS[x[0]].conduit !== (x[1] === 'oui')) soucis.push(x[0] + ' : le banc ne dit pas la même chose'); }
    else if (codeTri.indexOf('    ' + x[0] + ': [') < 0) soucis.push(x[0] + ' : pas d’image');
  });
  t.boites.forEach(function (b) { if (!vus[b[0]]) soucis.push('boîte ' + b[0] + ' toujours vide'); });
  if (soucis.length) erreurs++;
  console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + defi.titre + ' — ' + t.objets.length + ' objets, ' + t.boites.length + ' boîtes' + (soucis.length ? '\n    → ' + soucis.join(' ; ') : ''));
}

var NOMBRES = { '4': 16, '7': 15, '9': 12 };      // on ajoute à la fin : ces nombres ne peuvent que grandir
['4', '7', '9'].forEach(function (age) {
  var liste = Defis[age];
  console.log('\n— ' + age + ' ans : ' + liste.length + ' défis —');
  liste.forEach(function (defi, n) {
   if (defi.tri) { verifieTri(defi, n); return; }
   var lignes = [false, true].map(function (miroir) {
    var soucis = [], d;
    try { d = Defis.lire(defi, miroir); } catch (e) { return { soucis: [e.message], texte: '' }; }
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
    var base = copie(d.depart), libres = [], inters = [], devisses = [];
    d.solution.forEach(function (p, i) {
      if (d.fentes[i] && p) { base[i] = Defis.copie(p); if (age !== '4' && p.t === 'fil') libres.push(i); }
      if (d.tourne[i]) libres.push(i);
      if (p && p.t === 'inter') inters.push(i);
      if (d.depart[i] && d.depart[i].retire) devisses.push(i);
    });
    var total = Math.pow(4, libres.length) * Math.pow(2, inters.length + devisses.length), gagnants = 0, k, c, j;
    if (total > 300000) soucis.push('trop de combinaisons (' + total + ')');
    else for (k = 0; k < total; k++) {
      c = copie(base);
      var reste = k;
      for (j = 0; j < libres.length; j++) { c[libres[j]].r = reste % 4; reste = (reste - reste % 4) / 4; }
      for (j = 0; j < inters.length; j++) { c[inters[j]].ferme = reste % 2 === 1; reste = (reste - reste % 2) / 2; }
      for (j = 0; j < devisses.length; j++) { c[devisses[j]].retire = reste % 2 === 1; reste = (reste - reste % 2) / 2; }
      if (gagne(c)) gagnants++;
    }
    if (!gagnants) soucis.push('aucune combinaison gagnante');
    if (defi.ordre === 'libre') {      // les pièces échangées entre les trous gagnent aussi
      var tr = d.fentes.map(function (x, i) { return x ? i : -1; }).filter(function (i) { return i >= 0; }), ec = copie(d.solution);
      ec[tr[0]] = Defis.copie(d.solution[tr[1]]); ec[tr[1]] = Defis.copie(d.solution[tr[0]]); if (!gagne(ec)) soucis.push('l’ordre n’est pas libre');
    }
    if (defi.plus) d.solution.forEach(function (p, i) {      // une pièce en trop, posée à la place de la bonne, ne doit pas gagner
      if (d.fentes[i] && p) d.tiroir.forEach(function (q) { if (q.t === p.t || p.t === 'objet') return; var z = copie(d.solution); z[i] = Defis.copie(q); for (var rr = 0; rr < 4; rr++) { z[i].r = rr; if (!(defi.but && defi.but.logique) && gagne(z)) { soucis.push('la pièce en trop ' + q.t + ' gagne'); break; } } });
    });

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
    if (defi.question && defi.question.choix) {      // le rapport mesuré par la simulation ne doit convenir qu'à un choix, le bon
      var qc = defi.question, t3 = copie(d.solution), k0 = Sim.ampoules(t3)[qc.regarde], avant = joue(t3).cases[k0].p;
      Defis.change(t3, qc.change);
      var rap = joue(t3).cases[k0].p / avant, vrais = qc.choix.map(function (c, k) { return rap >= c[1] && rap <= c[2] ? k : -1; }).filter(function (k) { return k >= 0; });
      if (vrais.length !== 1 || vrais[0] !== qc.bonne) soucis.push('la question ne correspond pas à la simulation (rapport ' + rap.toFixed(2) + ')');
      Defis.change(t3, qc.change); if (Math.abs(joue(t3).cases[k0].p - avant) > 1e-9) soucis.push('la question ne remet pas tout en place');
      note = ' ; question : × ' + rap.toFixed(2);
    } else if (defi.question) {
      var q = defi.question, t2 = copie(d.solution), amps = Sim.ampoules(t2);
      t2[amps[q.devisse]].retire = true;
      var r = joue(t2), autres = amps.filter(function (_, a) { return a !== q.devisse; });
      var restent = autres.every(function (i) { return r.cases[i].p >= Sim.ALLUMEE; });
      var eteintes = autres.every(function (i) { return r.cases[i].p < Sim.ETEINTE; });
      if (restent === eteintes || restent !== q.reste) soucis.push('la question ne correspond pas à la simulation');
      note = ' ; question : les autres ' + (restent ? 'restent allumées' : 's’éteignent');
    }
    if (defi.but && defi.but.logique) { var ar = arrangements(d, defi.but); note += ' ; ' + ar.bons + '/' + ar.tous + ' façons de garnir les trous'; if (!ar.bons || ar.bons / ar.tous > 1 / 3) soucis.push('trous trop faciles ou impossibles à garnir'); }
    var lum = Sim.ampoules(d.solution).map(function (i) { return Math.round(joue(d.solution).cases[i].p * 100) + ' %'; }).join(', ');
    return { soucis: soucis, gagnants: gagnants, total: total, texte: d.w + '×' + d.h + ', ' + gagnants + '/' + total + ' combinaisons gagnantes, ampoules à ' + lum + note };
   });
   var soucis = lignes[0].soucis.concat(lignes[1].soucis.map(function (x) { return 'dans la glace : ' + x; }));
   if (lignes[0].gagnants !== lignes[1].gagnants) soucis.push('le plan dans la glace n’a pas autant de solutions (' + lignes[1].gagnants + ')');

   // les variantes du jeu : 300 tirages avec une suite fixe
   var g = 1000 + n * 77 + (age === '7' ? 5 : 0), vus = {}, nbVus = 0, base0 = Defis.lire(defi), court0 = Sim.simuler(base0.w, base0.h, base0.depart).court;
   function alea() { g = (g * 16807) % 2147483647; return g / 2147483647; }
   function nomP(p) { return p.t + (p.f || '') + (p.quoi || '') ; }
   // les fils tournants déjà bien placés au départ : seulement ceux que le plan marque « ~ »
   function bienPlaces(d) { return d.depart.filter(function (p, i) { return d.tourne[i] && Sim.memesPorts(p, d.solution[i]); }).length; }
   var tiroir0 = base0.tiroir.map(nomP).sort().join();
   for (var v = 0; v < 300; v++) {
     var dv = Defis.varie(defi, alea), rv = Sim.simuler(dv.w, dv.h, dv.depart);
     var cle = dv.depart.map(function (p) { return p ? nomP(p) + p.r + (p.ferme ? 'f' : '') : '.'; }).join(' ') + ' / ' + dv.tiroir.map(nomP).join();
     if (!vus[cle]) { vus[cle] = 1; nbVus++; }
     if (Sim.gagne(defi.but, rv, dv.depart)) { soucis.push('variante déjà gagnée au départ'); break; }
     if (rv.court !== court0) { soucis.push('variante qui change le court-circuit de départ'); break; }
     if (dv.tiroir.map(nomP).sort().join() !== tiroir0) { soucis.push('variante au tiroir différent'); break; }
     if (bienPlaces(dv) !== bienPlaces(base0)) { soucis.push('variante avec un fil tournant déjà bien placé'); break; }
   }
   if (nbVus < 2) soucis.push('une seule variante');
   // on ne doit pas gagner en tournant tout au hasard : passé les défis qui présentent un geste (un seul fil, un seul bouton,
   // une seule pièce à poser), il faut au plus une combinaison gagnante sur huit
   var chance = lignes[0].gagnants / lignes[0].total, decouverte = { '4': [1, 3, 4, 6, 9], '7': [3, 4], '9': [4] }[age].indexOf(n + 1) >= 0 || !!defi.geste || !!defi.montre || !!(defi.but && defi.but.logique);      // (la logique a son propre contrôle)
   if (!decouverte && chance > 1 / 8) soucis.push('trop facile au hasard : ' + lignes[0].gagnants + ' combinaisons gagnantes sur ' + lignes[0].total);
   if (soucis.length) erreurs++;
   console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + defi.titre + ' — ' + lignes[0].texte + ' ; ' + nbVus + ' départs différents' + (soucis.length ? '\n    → ' + soucis.join(' ; ') : ''));
  });
  if (liste.length !== NOMBRES[age]) { console.log('✗ ' + liste.length + ' défis au lieu de ' + NOMBRES[age]); erreurs++; }
});

console.log('\n— les six étapes —');
(function () {
  var vus = {}, titres = {};
  Defis.ETAPES.forEach(function (et, m) {
    et.l.forEach(function (x) { var c = x.join('-'); if (!Defis[x[0]][x[1]]) { erreurs++; console.log('✗ étape ' + m + ' : défi absent ' + c); } if (vus[c]) { erreurs++; console.log('✗ défi deux fois : ' + c); } vus[c] = 1; });
    console.log((et.l.length >= 6 && et.l.length <= 10 ? '✓ ' : '✗ ') + 'étape ' + (m || '★') + ' : ' + et.nom + ', ' + et.l.length + ' défis'); if (et.l.length < 6 || et.l.length > 10) erreurs++;
  });
  ['4', '7', '9'].forEach(function (a) { Defis[a].forEach(function (d, n) { if (!vus[a + '-' + n]) { erreurs++; console.log('✗ défi dans aucune étape : ' + d.titre); } if (titres[d.titre]) { erreurs++; console.log('✗ titre en double : ' + d.titre); } titres[d.titre] = 1; }); });
})();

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
// conducteurs, isolants, interrupteur : ce que le jeu dit à l'enfant
function lumDepart(plan) { var d = grille(plan), r = Sim.simuler(d.w, d.h, d.depart); return { r: r, p: Sim.ampoules(d.depart).map(function (i) { return r.cases[i].p; }) }; }
Object.keys(Sim.OBJETS).forEach(function (quoi) {
  var o = Sim.OBJETS[quoi], l = lum(['L1 A0 I1 L2', 'L0 O0:' + quoi + ' P0 L3']);
  attend(o.nom + ' dans la boucle : ' + (o.conduit ? 'le courant passe, ampoule à ' + (o.r ? 50 : 100) + ' %' : 'aucun courant') + ' — « ' + o.dit + ' »',
    (o.conduit ? Math.abs(l.p[0] - (o.r ? 0.5 : 1)) < 0.01 : l.p[0] < 1e-6 && !l.r.courant) && /isolant/.test(o.dit) !== o.conduit && (o.r ? /freine/ : /métal/).test(o.dit) === o.conduit);
});
var inter = ['L1 A0 I1 L2', 'L0 S0 P0 L3'];
attend('interrupteur ouvert : aucun courant ; fermé : ampoule à 100 %', lumDepart(inter).p[0] < 1e-6 && Math.abs(lum(inter).p[0] - 1) < 0.01);
var trois = lum(['L1 A0 L2', 'T0 A0 T2', 'T0 A0 T2', 'L0 P0 L3']), serie3 = lum(['L1 A0 A0 A0 L2', 'L0 I1 P0 I1 L3']);
var h1 = grille(['L1 M0 L2', 'L0 P0 L3']), h2 = grille(['L1 M0 L2', 'L0 P2 L3']);
function sensH(g) { var r = Sim.simuler(g.w, g.h, g.solution), i = Sim.ampoules(g.solution)[0]; return Sim.sensDe(g.solution[i], r.cases[i]); }
attend('pile retournée : l’hélice change de sens', sensH(h1) === -sensH(h2) && sensH(h1) !== 0);
attend('trois ampoules en dérivation : toutes fortes (> 90 %), sans court-circuit', trois.p.every(function (x) { return x > 0.9; }) && !trois.r.court);
attend('trois ampoules en série : chacune au tiers environ, donc plus faibles qu’à deux', Math.abs(serie3.p[0] - 1 / 3) < 0.02 && serie3.p[0] < serie.p[0]);
attend('en série, le même courant traverse toutes les ampoules', Math.abs(serie3.p[0] - serie3.p[2]) < 1e-6);

// la sécurité : la carte du début et ce que dit la voix parlent de la pile, de l'eau, de l'adulte et des prises
var fs = require('fs'), path = require('path'), page = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8'), code = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8');
var carte = (/<section id="prise"[\s\S]*?<\/section>/.exec(page) || [''])[0], parole = (/var PRISE = '([^']*)'/.exec(code) || ['', ''])[1];
console.log('\n— sécurité —');
[['carte', carte], ['voix', parole]].forEach(function (x) {
  attend(x[0] + ' : pile, jamais d’eau, adulte, prises dangereuses', /pile/.test(x[1]) && /jamais d’eau/.test(x[1]) && /adulte/.test(x[1]) && /prises[\s\S]*dangereuses/.test(x[1]));
});

console.log(erreurs ? '\n' + erreurs + ' problème(s).' : '\nTout est soluble.');
process.exit(erreurs ? 1 : 0);
