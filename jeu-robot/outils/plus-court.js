#!/usr/bin/env node
// node jeu-robot/outils/plus-court.js : cherche, pour chaque mission, un programme gagnant plus court que la solution
// annoncée, parmi TOUS les programmes qu'on peut poser (boucles de 2 à 12 tours, « tant que », « si obstacle », fonction, deux boîtes
// l'une dans l'autre au plus). S'il n'y en a pas, le jeu a le droit de dire « impossible de faire plus court ».
// Les missions marquées « astuce » dans niveaux.js sont celles où un programme plus court existe : le jeu n'y dit pas
// « impossible de faire plus court ». Code de sortie 1 si une mission n'est pas ce qu'elle annonce.
// La recherche pose les blocs un par un en faisant rouler Boulon au fur et à mesure : dès qu'il tombe ou se cogne,
// toute la famille de programmes qui commence ainsi est abandonnée.
'use strict';
var R = require('../niveaux.js');
var GAGNE = 1, RATE = 2;

function chercher(niv, K) {
  var m = R.lire(niv), tout = (1 << m.cristaux.length) - 1, cmd = niv.cmd, trouve = null, essais = 0;
  var feuilles = 'AGDP'.split('').filter(function (t) { return cmd.indexOf(t) >= 0; });
  var boites = 'RST'.split('').filter(function (t) { return cmd.indexOf(t) >= 0; });
  function gagne(s) { return s.m === tout && (!m.base || (s.x === m.base.x && s.y === m.base.y)); }
  function devant(s) { return R.libre(m, s.x + R.DIRS[s.d][0], s.y + R.DIRS[s.d][1]); }
  // la même règle que niveaux.js, mais depuis n'importe quel état
  function rouler(seq, s, fn, prof) {
    for (var i = 0; i < seq.length; i++) {
      var n = seq[i], r = 0;
      if (++s.n > 400) return RATE;
      if (n.t === 'A') { if (!devant(s)) return RATE; s.x += R.DIRS[s.d][0]; s.y += R.DIRS[s.d][1]; }
      else if (n.t === 'G') s.d = (s.d + 3) % 4;
      else if (n.t === 'D') s.d = (s.d + 1) % 4;
      else if (n.t === 'P') { for (var k = 0; k < m.cristaux.length; k++) if (m.cristaux[k].x === s.x && m.cristaux[k].y === s.y) s.m |= 1 << k; }
      else if (n.t === 'R') { for (var j = 0; j < n.n; j++) { if (j && ++s.n > 400) return RATE; r = rouler(n.c, s, fn, prof); if (r) return r; } }
      else if (n.t === 'S') { if (!devant(s)) { r = rouler(n.c, s, fn, prof); if (r) return r; } }
      else if (n.t === 'T') { while (devant(s)) { if (++s.n > 400) return RATE; r = rouler(n.c, s, fn, prof); if (r) return r; } }
      else if (n.t === 'F') { if (prof < 1) { r = rouler(fn, s, fn, prof + 1); if (r) return r; } }
      if (gagne(s)) return GAGNE;
    }
    return 0;
  }
  function copie(s) { return { x: s.x, y: s.y, d: s.d, m: s.m, n: s.n }; }
  function inutile(pre, t) {           // des suites qui ont toujours un équivalent plus court ou déjà essayé
    var a = pre.length ? pre[pre.length - 1].t : '', b = pre.length > 1 ? pre[pre.length - 2].t : '';
    return (a === 'G' && t === 'D') || (a === 'D' && (t === 'G' || t === 'D')) || (a === 'G' && b === 'G' && t === 'G') || (a === 'P' && t === 'P');
  }
  // toutes les suites de « taille » blocs au plus, sans les faire rouler (corps de fonction, « si » dont l'obstacle n'est pas encore là)
  function aveugle(taille, prof, avecF, voir) {
    (function suite(pre, reste) {
      if (pre.length && voir(pre.slice(), taille - reste)) return true;
      if (reste < 1) return false;
      var f = avecF ? feuilles.concat('F') : feuilles;
      for (var i = 0; i < f.length; i++) { if (inutile(pre, f[i])) continue; pre.push({ t: f[i] }); if (suite(pre, reste - 1)) return true; pre.pop(); }
      if (prof > 0 && reste >= 2) for (var b = 0; b < boites.length; b++) {
        if (aveugle(reste - 1, prof - 1, avecF, function (corps, c) {
          for (var n = 2; n <= (boites[b] === 'R' ? 12 : 2); n++) {
            pre.push(boites[b] === 'R' ? { t: 'R', n: n, c: corps } : { t: boites[b], c: corps });
            var r = suite(pre, reste - 1 - c); pre.pop(); if (r) return true;
          }
          return false;
        })) return true;
      }
      return false;
    })([], taille);
    return !!trouve;
  }
  // les suites posées bloc après bloc, Boulon roulant à mesure ; voir(suite, étatAprès, blocsUtilisés) pour chaque suite non vide
  function pose(pre, s, reste, prof, fn, haut, memo, voir) {
    var f = fn ? feuilles.concat('F') : feuilles, i, r;
    for (i = 0; i < f.length; i++) {
      if (inutile(pre, f[i])) continue;
      var s2 = copie(s); essais++;
      r = rouler([{ t: f[i] }], s2, fn, haut ? 0 : 0);
      pre.push({ t: f[i] });
      if (r === GAGNE) { trouve = { pre: pre.slice() }; return true; }
      if (!r && suiteDe(pre, s2, reste - 1, prof, fn, haut, memo, voir)) return true;
      pre.pop();
    }
    if (prof > 0 && reste >= 2) for (var b = 0; b < boites.length; b++) {
      var t = boites[b];
      if (t === 'S' ? devant(s) : t === 'T' && !devant(s)) {        // la boîte ne s'ouvre pas au premier passage : son corps ne roule pas tout de suite
        if (haut) continue;                 // tout en haut du programme, une boîte qui ne s'ouvre pas ne sert à rien
        if (aveugle(reste - 1, prof - 1, !!fn, function (corps, c) {
          pre.push({ t: t, c: corps }); var x = suiteDe(pre, copie(s), reste - 1 - c, prof, fn, haut, memo, voir); pre.pop(); return x;
        })) return true;
        continue;
      }
      if (pose([], copie(s), reste - 1, prof - 1, fn, false, null, function (corps, apres, c) {
        if (t === 'S') { pre.push({ t: 'S', c: corps.slice() }); var x = suiteDe(pre, copie(apres), reste - 1 - c, prof, fn, haut, memo, voir); pre.pop(); return x; }
        var s3 = copie(apres), corps2 = corps.slice();
        if (t === 'T') {
          while (devant(s3)) {
            if (++s3.n > 400) return false;
            var w = rouler(corps2, s3, fn, 0); essais++;
            if (w === GAGNE) { trouve = { pre: pre.concat({ t: 'T', c: corps2 }) }; return true; }
            if (w) return false;
          }
          pre.push({ t: 'T', c: corps2 }); var z = suiteDe(pre, s3, reste - 1 - c, prof, fn, haut, memo, voir); pre.pop(); return z;
        }
        for (var n = 2; n <= 12; n++) {
          if (++s3.n > 400) break;
          var q = rouler(corps2, s3, fn, 0); essais++;
          pre.push({ t: 'R', n: n, c: corps2 });
          if (q === GAGNE) { trouve = { pre: pre.slice() }; return true; }
          if (q) { pre.pop(); break; }
          var y = suiteDe(pre, copie(s3), reste - 1 - c, prof, fn, haut, memo, voir); pre.pop(); if (y) return true;
        }
        return false;
      })) return true;
    }
    return false;
  }
  function suiteDe(pre, s, reste, prof, fn, haut, memo, voir) {
    if (voir && voir(pre, s, taille(pre))) return true;
    if (reste < 1) return false;
    if (memo) { var cle = s.x + ',' + s.y + ',' + s.d + ',' + s.m; if (memo[cle] >= reste) return false; memo[cle] = reste; }
    return pose(pre, s, reste, prof, fn, haut, memo, voir);
  }
  function taille(seq) { return R.compter(seq); }
  function depart() { return { x: m.depart.x, y: m.depart.y, d: m.depart.d, m: 0, n: 0 }; }

  // sans fonction
  pose([], depart(), K, 2, null, true, {}, null);
  if (trouve) return { main: R.ecrire(trouve.pre), fn: '', essais: essais };
  // avec une fonction : il faut l'appeler au moins deux fois pour y gagner, donc 2 blocs au moins dans le programme
  if (cmd.indexOf('F') >= 0) {
    var fnTrouvee = null;
    aveugle(K - 2, 2, false, function (corps, c) {
      if (c < 2) return false;
      var fn = corps;
      if (pose([], depart(), K - c, 2, fn, true, {}, null)) { fnTrouvee = fn.slice(); return true; }
      return false;
    });
    if (trouve) return { main: R.ecrire(trouve.pre), fn: R.ecrire(fnTrouvee), essais: essais };
  }
  return { main: null, essais: essais };
}

if (require.main !== module) { module.exports = chercher; return; }
var erreurs = 0;
// --groupe 4, 7 ou 9 (les grandes missions) : un seul groupe, pour les lancer côte à côte
var groupe = process.argv.indexOf('--groupe') > 0 ? process.argv[process.argv.indexOf('--groupe') + 1] : '';
[4, 7, 9].filter(function (a) { return !groupe || String(a) === groupe; }).forEach(function (age) {
  (age === 9 ? R.GRANDES : R.NIVEAUX[age]).forEach(function (niv, i) {
    // tourner l'île ou la regarder dans un miroir ne change rien à la longueur des programmes : on essaie chaque île une fois
    var iles = [niv].concat((niv.autres || []).map(function (p) { var v = {}, c; for (c in niv) v[c] = niv[c]; for (c in p) v[c] = p[c]; return v; }));
    iles.forEach(function (v, k) {
      var par = R.compter(R.analyser(v.sol)) + R.compter(R.analyser(v.fn || '')), t = Date.now(), r = chercher(v, par - 1);
      var nom = age + ' ans, mission ' + (i + 1) + (k ? ' (île ' + (k + 1) + ')' : '') + ' « ' + niv.titre + ' »', sol = v.sol + (v.fn ? ' avec F=' + v.fn : '');
      if (r.main !== null) {
        var court = r.main + (r.fn ? ' avec F=' + r.fn : ''), fin = R.executer(v, R.analyser(r.main), R.analyser(r.fn)).fin;
        if (niv.astuce && fin === 'gagne') console.log('  ok  ' + nom + ' : marquée « astuce », et en effet ' + court + ' gagne en moins de ' + par + ' blocs (le jeu ne dit pas « impossible de faire plus court »)');
        else { erreurs++; console.log(' RATÉ ' + nom + ' : ' + court + ' gagne aussi (' + fin + ') en moins de ' + par + ' blocs, la solution ' + sol + ' n’est pas la plus courte'); }
      } else if (niv.astuce) { erreurs++; console.log(' RATÉ ' + nom + ' : marquée « astuce », mais rien n’est plus court que ' + sol); }
      else console.log('  ok  ' + nom + ' : rien de plus court que ' + sol + ' (' + par + ' blocs ; ' + r.essais + ' essais, ' + (Date.now() - t) + ' ms)');
    });
  });
});
console.log(erreurs ? '\n' + erreurs + ' mission(s) où la solution annoncée n’est pas ce que le jeu en dit.' : '\nLes solutions annoncées sont bien les plus courtes (sauf les missions « astuce », qui ne le prétendent pas).');
process.exit(erreurs ? 1 : 0);
