// Prouve que chaque défi a une solution, avec les règles du jeu lui-même : node jeu-engrenages/verifier.js
// Pour chaque défi : le départ n'est pas déjà gagné, la solution annoncée gagne, et on essaie TOUTES les façons de poser
// les pièces du tiroir (en refusant, comme le jeu, les roues qui se chevauchent) pour compter les poses gagnantes.
// Pour les questions : la réponse annoncée est celle que calcule la simulation. À la fin, quelques vérités de mécanique.
'use strict';
var Sim = require('./sim.js'), Defis = require('./defis.js');
var erreurs = 0;

function poses(d) {                       // toutes les poses possibles : chaque axe reçoit une pièce du tiroir ou rien
  var res = [], T = d.trous, pris = {};
  (function va(i, pose) {
    if (i === T.length) { res.push(Object.assign({}, pose)); return; }
    va(i + 1, pose);
    var vus = {};
    d.tiroir.forEach(function (p, k) {
      var cle = JSON.stringify(p);
      if (pris[k] || vus[cle]) return;      // deux pièces identiques : inutile d'essayer les deux
      vus[cle] = true; pris[k] = true; pose[T[i].id] = k; va(i + 1, pose); delete pose[T[i].id]; pris[k] = false;
    });
  })(0, {});
  return res;
}
function decrit(d, pose) {
  return d.trous.filter(function (t) { return pose[t.id] !== undefined; }).map(function (t) {
    var p = d.tiroir[pose[t.id]];
    return t.id + '=' + (typeof p === 'number' ? p : p.v || p.m || 'Boulon');
  }).join(' ') || '(rien)';
}

['4', '7'].forEach(function (age) {
  var liste = Defis[age];
  console.log('\n— ' + age + ' ans : ' + liste.length + ' défis —');
  liste.forEach(function (def, n) {
    var soucis = [], d, note = '';
    try { d = Defis.lire(def); } catch (e) { console.log('✗ ' + (n + 1) + ' ' + e.message); erreurs++; return; }
    if (!def.titre || !def.consigne || !def.bravo) soucis.push('texte manquant');
    if (d.genre === 'roues') {
      var dep = Sim.juge(d, {});
      if (dep.sim.chevauche.length) soucis.push('des roues fixes se chevauchent');
      d.roues.concat(d.trous).forEach(function (r) {
        if (r.x - r.r < 25 || r.x + r.r > 975 || r.y - r.r < 25 || r.y + r.r > 475) soucis.push(r.id + ' sort du plan de travail');
      });
      if (d.roues.filter(function (r) { return r.moteur; }).length + d.trous.filter(function (r) { return r.moteur; }).length !== 1) soucis.push('il faut un moteur');
    }
    if (d.question) {
      var rep = Sim.reponse(d);
      if (rep === null || rep !== d.question.reponse) soucis.push('réponse annoncée ' + d.question.reponse + ', simulation ' + rep);
      if (d.question.choix && d.question.choix.indexOf(rep) < 0) soucis.push('la bonne réponse n’est pas proposée');
      if (!d.question.aide) soucis.push('aide manquante');
      note = 'question, réponse « ' + rep + ' » confirmée par la simulation';
    } else {
      if (Sim.juge(d, {}).gagne) soucis.push('déjà gagné au départ');
      if (!Sim.juge(d, d.solution).gagne) soucis.push('la solution annoncée ne gagne pas');
      var toutes = poses(d), jouables = 0, gagnantes = [];
      toutes.forEach(function (p) {
        var j = Sim.juge(d, p);
        if (d.genre === 'roues' && j.sim.chevauche.length) return;       // le jeu refuse cette pose
        jouables++; if (j.gagne) gagnantes.push(decrit(d, p));
      });
      if (!gagnantes.length) soucis.push('aucune pose gagnante');
      note = gagnantes.length + ' pose(s) gagnante(s) sur ' + jouables + ' : ' + gagnantes.slice(0, 4).join(' | ') + (gagnantes.length > 4 ? ' …' : '');
      if (age === '4' && gagnantes.length !== 1) soucis.push('à 4 ans, une seule bonne pose attendue');
    }
    if (soucis.length) erreurs++;
    console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + def.titre + ' — ' + note + (soucis.length ? '\n    → ' + soucis.join(' ; ') : ''));
  });
  if (liste.length < 8) { console.log('✗ il faut au moins 8 défis'); erreurs++; }
});

function attend(nom, ok) { console.log((ok ? '✓ ' : '✗ ') + nom); if (!ok) erreurs++; }
function roue(id, n, x, moteur) { return { id: id, n: n, r: n * 4, x: x, y: 0, moteur: moteur || 0 }; }
console.log('\n— mécanique —');
var deux = Sim.engrenages([roue('a', 10, 0, 1), roue('b', 20, 120)]);
attend('deux roues qui se touchent tournent en sens inverse', deux.w[0] > 0 && deux.w[1] < 0);
attend('10 dents entraînent 20 dents : 2 fois moins vite', Math.abs(deux.w[1] + 0.5) < 1e-9);
var trois = Sim.engrenages([roue('a', 10, 0, 1), roue('b', 30, 160), roue('c', 20, 360)]);
attend('la roue du milieu ne change pas le rapport : 10 → 30 → 20 donne 1/2, dans le sens du moteur', Math.abs(trois.w[2] - 0.5) < 1e-9);
attend('grande roue lente, petite roue rapide', Math.abs(trois.w[1]) < Math.abs(trois.w[2]) && Math.abs(trois.w[2]) < Math.abs(trois.w[0]));
attend('une roue trop petite ne touche pas : elle ne tourne pas', Sim.engrenages([roue('a', 10, 0, 1), roue('b', 10, 120)]).w[1] === 0);
attend('une roue trop grande se chevauche : pose refusée', Sim.engrenages([roue('a', 10, 0, 1), roue('b', 30, 120)]).chevauche.length === 1);
var tri = Sim.engrenages([{ id: 'a', n: 10, r: 40, x: 0, y: 0, moteur: 1 }, { id: 'b', n: 10, r: 40, x: 80, y: 0 }, { id: 'c', n: 10, r: 40, x: 40, y: 69.282 }]);
attend('trois roues en triangle : bloquées', tri.bloque.every(Boolean) && tri.w.every(function (w) { return w === 0; }));
var carre = Sim.engrenages([{ id: 'a', n: 10, r: 40, x: 0, y: 0, moteur: 1 }, { id: 'b', n: 10, r: 40, x: 80, y: 0 }, { id: 'c', n: 10, r: 40, x: 80, y: 80 }, { id: 'd', n: 10, r: 40, x: 0, y: 80 }]);
attend('quatre roues en carré : ça tourne', !carre.bloque.some(Boolean) && carre.w[2] === 1);
attend('balançoire : 1 à 3 pas équilibre 1 à 3 pas', Sim.moment([{ m: 1, d: -3 }, { m: 1, d: 3 }]) === 0);
attend('balançoire : 2 à 2 pas équilibre 1 à 4 pas', Sim.moment([{ m: 2, d: -2 }, { m: 1, d: 4 }]) === 0);
attend('levier : 12 à 1 pas se soulève avec 4 à 3 pas', Sim.forceLevier(12, 1, 3) === 4);
attend('poulie fixe : même force ; 2 brins : moitié ; 4 brins : quart', Sim.forcePoulie(12, 1) === 12 && Sim.forcePoulie(12, 2) === 6 && Sim.forcePoulie(12, 4) === 3);
attend('plan incliné : planche 3 fois plus longue que haute, 3 fois moins de force', Sim.forcePlan(12, 1, 3) === 4);

console.log(erreurs ? '\n' + erreurs + ' problème(s).' : '\nChaque défi a une solution.');
process.exit(erreurs ? 1 : 0);
