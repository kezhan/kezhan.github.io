// Prouve que chaque défi a une solution, avec les règles du jeu lui-même : node jeu-engrenages/verifier.js
// Pour chaque défi, sous CHACUNE de ses présentations (variante, miroir, sens du moteur, tiroir mélangé) : le départ n'est pas déjà gagné, la solution annoncée gagne, et on essaie TOUTES les façons de poser
// les pièces du tiroir (en refusant, comme le jeu, les roues qui se chevauchent) pour compter les poses gagnantes.
// Pour les questions : la réponse de la simulation est celle que donnent les lois enseignées (parité, nombres de dents). À la fin, quelques vérités de mécanique.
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

// la réponse d'une question, retrouvée sans la simulation : par les lois qu'on enseigne (parité de la chaîne, nombres de dents)
function reponseAttendue(d) {
  var q = d.question, M = d.roues.filter(function (r) { return r.moteur; })[0], T = d.roues.filter(function (r) { return r.cible; })[0];
  if (q.type === 'sens') return (d.roues.length % 2 ? M.moteur : -M.moteur) > 0 ? 'horaire' : 'antihoraire';       // roues en file : chaque contact inverse le sens
  if (q.type === 'tours') return q.tours * M.n / T.n;
  var tri = d.roues.slice().sort(function (a, b) { return a.n - b.n; });
  return (q.type === 'rapide' ? tri[0] : tri[tri.length - 1]).id;
}
function examine(def, c, age) {              // un défi sous une présentation : renvoie { soucis, note, gagnantes }
  var soucis = [], d, note = '', gagnantes = [];
  try { d = Defis.lire(def, c); } catch (e) { return { soucis: [e.message], note: '', gagnantes: [] }; }
  if (!d.titre || !d.consigne || !d.bravo) soucis.push('texte manquant');
  if (d.genre === 'roues') {
    var dep = Sim.juge(d, {});
    if (dep.sim.chevauche.length) soucis.push('des roues fixes se chevauchent');
    d.roues.concat(d.trous).forEach(function (r) {
      if (r.x - r.r - 2 * d.m < 25 || r.x + r.r + 2 * d.m > 975 || r.y - r.r - 2 * d.m < 25 || r.y + r.r + 2 * d.m > 475) soucis.push(r.id + ' sort du plan de travail');
    });
    if (d.roues.filter(function (r) { return r.moteur; }).length + d.trous.filter(function (r) { return r.moteur; }).length !== 1) soucis.push('il faut un moteur');
  }
  if (d.question) {
    var rep = d.question.reponse, att = reponseAttendue(d);
    if (rep === null || rep !== att) soucis.push('simulation ' + rep + ', loi enseignée ' + att);
    if (d.question.choix && d.question.choix.indexOf(rep) < 0) soucis.push('la bonne réponse n’est pas proposée');
    if (d.question.type === 'tours' && rep !== Math.round(rep)) soucis.push('nombre de tours pas entier');
    if (!d.question.aide) soucis.push('aide manquante');
    if (/rapide|lente/.test(d.question.type) && d.roues.some(function (a) { return d.roues.some(function (b) { return a !== b && a.n === b.n; }); })) soucis.push('deux roues de même taille : réponse ambiguë');
    note = 'réponse « ' + rep + ' »';
  } else {
    if (Sim.juge(d, {}).gagne) soucis.push('déjà gagné au départ');
    if (!Sim.juge(d, d.solution).gagne) soucis.push('la solution annoncée ne gagne pas');
    var jouables = 0;
    poses(d).forEach(function (p) {
      var j = Sim.juge(d, p);
      if (d.genre === 'roues' && j.sim.chevauche.length) return;       // le jeu refuse cette pose
      jouables++; if (j.gagne) gagnantes.push(decrit(d, p));
      if (d.genre === 'force' && j.faut !== null && Math.abs(j.faut - d.force) < 1e-9) soucis.push('force tout juste égale (' + decrit(d, p) + ') : ni réussi ni raté');
    });
    if (!gagnantes.length) soucis.push('aucune pose gagnante');
    if (gagnantes.length === jouables - 1 && jouables > 2) soucis.push('toutes les poses gagnent');
    note = gagnantes.length + ' pose(s) gagnante(s) sur ' + jouables + ' : ' + gagnantes.slice(0, 3).join(' | ') + (gagnantes.length > 3 ? ' …' : '');
    if (age === '4' && gagnantes.length !== 1) soucis.push('à 4 ans, une seule bonne pose attendue');
  }
  return { soucis: soucis, note: note };
}

var total = 0;
['4', '7'].forEach(function (age) {
  var liste = Defis[age];
  console.log('\n— ' + age + ' ans : ' + liste.length + ' défis —');
  liste.forEach(function (def, n) {
    var facons = Defis.facons(def), soucis = [], notes = [];
    facons.forEach(function (c) {
      // chaque présentation, avec le tiroir dans l'ordre du défi puis à l'envers (le mélange ne doit rien changer)
      [null, def.tiroir.map(function (x, i) { return def.tiroir.length - 1 - i; })].forEach(function (ordre) {
        var cc = { v: c.v, miroir: c.miroir, sens: c.sens, ordre: ordre }, r = examine(def, cc, age); total++;
        r.soucis.forEach(function (s) { soucis.push('[variante ' + c.v + (c.miroir ? ', miroir' : '') + (c.sens < 0 ? ', moteur inversé' : '') + (ordre ? ', tiroir retourné' : '') + '] ' + s); });
        if (!ordre && !c.miroir && c.sens > 0) notes.push(r.note);
      });
    });
    // un tirage au hasard doit toujours tomber sur une présentation prévue, avec un tiroir complet
    for (var k = 0; k < 50; k++) {
      var t = Defis.tirer(def), d = Defis.lire(def, t);
      if (d.tiroir.length !== (def.variantes && def.variantes[t.v].tiroir || def.tiroir).length || d.tiroir.some(function (x) { return x === undefined; })) soucis.push('tirage : tiroir incomplet');
    }
    if (soucis.length) erreurs++;
    console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + def.titre + ' — ' + facons.length + ' présentations — ' + notes.join(' / ') + (soucis.length ? '\n    → ' + soucis.join('\n    → ') : ''));
  });
  if (liste.length < 8) { console.log('✗ il faut au moins 8 défis'); erreurs++; }
});
console.log('\n' + total + ' présentations de défis examinées.');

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

console.log(erreurs ? '\n' + erreurs + ' problème(s).' : '\nChaque défi a une solution, sous toutes ses présentations.');
process.exit(erreurs ? 1 : 0);
