// Vérifie tous les défis avec la mécanique du jeu : node jeu-engrenages/verifier.js
// Engrenages : on essaie TOUTES les façons de poser les roues du tiroir sur les axes. Le départ ne doit pas être gagné,
// la solution annoncée doit gagner, et aucune position permise ne doit laisser deux roues se frôler sans s'engrener.
// Questions, bascules, pentes, poulies et plans inclinés : la réponse annoncée doit être celle que calcule sim.js.
// Chaque défi est vérifié sous TOUTES ses présentations (miroir, moteur dans l'autre sens, tiroir retourné).
'use strict';
var Sim = require('./sim.js'), Defis = require('./grands.js');
var erreurs = 0, total = 0, presentations = 0;
function attend(nom, ok) { console.log((ok ? '✓ ' : '✗ ') + nom); if (!ok) erreurs++; }

function poses(defi) {                       // toutes les façons de garnir les axes avec les roues du tiroir
  var pieces = Defis.tiroir(defi), n = defi.axes.length, vues = {}, liste = [];
  (function va(i, pose, prises) {
    if (i === n) { var cle = pose.join(','); if (!vues[cle]) { vues[cle] = 1; liste.push(pose.slice()); } return; }
    pose[i] = 0; va(i + 1, pose, prises);
    pieces.forEach(function (z, k) { if (prises[k]) return; prises[k] = true; pose[i] = z; va(i + 1, pose, prises); prises[k] = false; });
    pose[i] = 0;
  })(0, [], []);
  return liste;
}
function contient(pieces, pose) {             // la solution n'utilise que des roues du tiroir
  var reste = pieces.slice();
  return pose.every(function (z) { if (!z) return true; var k = reste.indexOf(z); if (k < 0) return false; reste.splice(k, 1); return true; });
}

var verifs = {
  roues: function (defi, soucis) {
    var gagnantes = [], permises = 0, frole = 0;
    if (Defis.juge(defi, Defis.depart(defi)).gagne) soucis.push('déjà gagné au départ');
    var sol = Defis.juge(defi, defi.solution);
    if (!sol.gagne) soucis.push('la solution annoncée ne gagne pas');
    if (sol.res.chevauche.length) soucis.push('la solution fait se chevaucher des roues');
    if (!contient(Defis.tiroir(defi), defi.solution)) soucis.push('la solution demande des roues absentes du tiroir');
    if (Sim.engrenages(Defis.scene(defi, Defis.depart(defi))).chevauche.length) soucis.push('chevauchement au départ');
    poses(defi).forEach(function (p) {
      var j = Defis.juge(defi, p);
      if (j.res.chevauche.length) return;                 // le jeu refuse de poser une roue qui en chevauche une autre
      permises++;
      if (j.res.frole.length) frole++;
      if (j.gagne) gagnantes.push(p.join('-'));
    });
    if (defi.but || defi.axes.some(function (a) { return a.but; }) || (defi.roues || []).some(function (r) { return r.but; })) { if (!defi.indice) soucis.push('pas d’indice qui explique'); }
    if (frole) soucis.push(frole + ' position(s) où deux roues se frôlent sans s’engrener');
    if (gagnantes.indexOf(defi.solution.join('-')) < 0) soucis.push('la solution n’est pas atteignable');
    return permises + ' positions permises, gagnante(s) : ' + gagnantes.join(' | ');
  },
  quiz: function (defi, soucis) {
    var r = Defis.reponse(defi), res = Sim.engrenages(Defis.scene(defi));
    if (r !== defi.reponse) soucis.push('réponse annoncée ' + defi.reponse + ', la simulation dit ' + r);
    if (res.frole.length || res.chevauche.length) soucis.push('roues mal placées');
    if (defi.question !== 'bloque' && res.bloque) soucis.push('train bloqué');
    if (/^(tours|moteur|repere)$/.test(defi.question) && (new Set(defi.choix).size !== defi.choix.length || defi.choix.indexOf(r) < 0 || r !== Math.round(r))) soucis.push('la réponse n’est pas dans les choix');
    if (defi.question === 'sens' && !r) soucis.push('la roue visée ne tourne pas');
    if (defi.question === 'rapide' || defi.question === 'lente') {
      // la loi enseignée, retrouvée sans la simulation : la plus petite roue est la plus rapide, la plus grande la plus lente
      var zs = defi.roues.map(function (x) { return x.z; }), z = defi.question === 'rapide' ? Math.min.apply(null, zs) : Math.max.apply(null, zs);
      if (zs.indexOf(z) !== zs.lastIndexOf(z)) soucis.push('deux roues de même taille : réponse ambiguë');
      if (r !== zs.indexOf(z)) soucis.push('la simulation ne désigne pas la roue de ' + z + ' dents');
    }
    if (!res.roues.every(function (e) { return e.lie; })) soucis.push('une roue n’est pas reliée au moteur');
    if (/^(moteur|repere)$/.test(defi.question)) {
      // la réponse, retrouvée sans la formule : on essaie 1 tour, 2 tours, 3 tours… jusqu'à ce que tout tombe juste
      var m = defi.roues.findIndex(function (x) { return x.moteur; }), t, bon = function (t) {
        return defi.question === 'moteur' ? Math.abs(Math.abs(res.roues[defi.cible].v) * t - defi.toursCible) < 1e-9 :
          res.roues.every(function (e) { var k = Math.abs(e.v) * t; return Math.abs(k - Math.round(k)) < 1e-9; });
      };
      for (t = 1; t < 200 && !bon(t); t++);
      if (t !== r) soucis.push('en essayant tour par tour, on trouve ' + t);
      if (defi.choix.filter(bon).length !== 1 && defi.question === 'moteur') soucis.push('plusieurs choix justes');
      if (Math.abs(res.roues[m].v) !== 1) soucis.push('le moteur doit faire 1 tour par tour');
    }
    return 'réponse : ' + r;
  },
  lourd: function (defi, soucis) {
    var l = Sim.levier([{ d: -2, p: defi.caisses[0] }, { d: 2, p: defi.caisses[1] }]);
    if (!l.penche || (l.penche > 0 ? 1 : 0) !== defi.reponse) soucis.push('la caisse annoncée n’est pas la plus lourde');
    return 'penche à ' + (l.penche > 0 ? 'droite' : 'gauche');
  },
  bascule: function (defi, soucis) {
    if (defi.mode === 'inconnu') {
      var cx = defi.fixes.filter(function (c) { return c.inconnu; });
      if (cx.length !== 1) { soucis.push('il faut une seule caisse mystère'); return ''; }
      var reste = defi.fixes.reduce(function (s, c) { return s + (c.inconnu ? 0 : c.p * c.d); }, 0), x = -reste / cx[0].d;
      if (x !== defi.reponse || cx[0].p !== x || defi.choix.indexOf(x) < 0) soucis.push('la caisse pèse ' + x);
      if (defi.choix.filter(function (c) { return !Defis.suppose(defi, c).penche; }).length !== 1) soucis.push('il faut un seul choix à l’équilibre');
      return 'caisse mystère : ' + x;
    }
    if (defi.places && defi.fixes.some(function (c) { return c.d > 0 && defi.places.indexOf(c.d) >= 0; })) soucis.push('une place est déjà prise');
    var pl = [0].concat(Defis.places(defi)), n = defi.pieces.length, gagnantes = [], k, pose, t = Math.pow(pl.length, n);
    if (Defis.pese(defi, defi.pieces.map(function () { return 0; })).gagne) soucis.push('déjà gagné au départ');
    if (!Defis.pese(defi, defi.solution).gagne) soucis.push('la solution annoncée ne gagne pas');
    for (k = 0; k < t; k++) {
      pose = []; for (var j = 0, r = k; j < n; j++) { pose.push(pl[r % pl.length]); r = Math.floor(r / pl.length); }
      if (Defis.pese(defi, pose).gagne) gagnantes.push(pose.join('-'));
    }
    // deux pièces de même poids sont interchangeables : on ne compte pas les doublons
    var types = {}; gagnantes.forEach(function (g) { var p = g.split('-'); types[defi.pieces.map(function (q, i) { return q + '@' + p[i]; }).sort().join(' ')] = 1; });
    if (Object.keys(types).length !== 1) soucis.push('solutions multiples ou absentes : ' + Object.keys(types).join(' | '));
    var f = Defis.pese(defi, defi.solution).levier;
    return 'gauche ' + f.gauche + ', droite ' + f.droite + ' → ' + Object.keys(types).join(' | ');
  },
  pente: function (defi, soucis) {
    var bons = [];
    for (var c = 1; c <= Defis.CRANS; c++) if (Defis.roule(defi, c) === 'gagne') bons.push(c);
    if (!bons.length) soucis.push('aucun cran ne gagne');
    if (bons.indexOf(defi.depart) >= 0) soucis.push('le cran de départ gagne déjà');
    if (defi.but === 'tapis' && bons.length !== 1) soucis.push('plusieurs crans s’arrêtent sur l’étoile');
    return 'cran(s) gagnant(s) : ' + bons.join(', ');
  },
  poulie: function (defi, soucis) {
    if (defi.mode === 'tirer') {
      var q = defi.question, h = q.pour || defi.hauteur, corde = Sim.palan(defi.brins, defi.charge).corde(h);
      var juste = q.sur === 'corde' ? corde : h, donnee = q.sur === 'corde' ? h : corde;
      if (q.reponse !== juste || q.choix.indexOf(juste) < 0) soucis.push('réponse de la question fausse (attendu ' + juste + ')');
      if (q.texte.indexOf(donnee + ' m') < 0) soucis.push('l’énoncé de la question ne cite pas ' + donnee + ' m');
      return 'corde ' + corde + ' m pour ' + defi.hauteur + ' m, effort ' + Sim.palan(defi.brins, defi.charge).effort + ' kg';
    }
    var bons = defi.choix.filter(function (c) { return defi.mode === 'systeme' ? Sim.monte(c, defi.charge, defi.robot) > 0 : Sim.monte(defi.brins, defi.charge, c) > 0; });
    if (!bons.length || Math.min.apply(null, bons) !== defi.reponse) soucis.push('réponse annoncée fausse');
    if (bons.length !== 1) soucis.push('plusieurs choix soulèvent la caisse : ' + bons.join(', '));
    return 'soulèvent la caisse : ' + bons.join(', ');
  },
  plan: function (defi, soucis) {
    var planches = defi.planche ? [defi.planche] : defi.choix;
    planches.forEach(function (l) {
      if (l <= defi.hauteur) soucis.push('planche de ' + l + ' m trop courte pour une estrade de ' + defi.hauteur + ' m');
      var e = Sim.plan(defi.charge, defi.hauteur, l).effort;
      if (e !== Math.round(e) && defi.mode !== 'planche' || Math.abs(e * 2 - Math.round(e * 2)) > 1e-9) soucis.push('effort pas entier avec la planche de ' + l + ' m');
    });
    if (defi.mode === 'pousser') {
      var q = defi.question, p = Sim.plan(defi.charge, defi.hauteur, defi.planche), juste = q.sur === 'travail' ? defi.charge * defi.hauteur : q.sur === 'effort' ? p.effort : p.chemin(defi.hauteur);
      if (q.reponse !== juste || q.choix.indexOf(juste) < 0) soucis.push('réponse de la question fausse (attendu ' + juste + ')');
      if (q.sur === 'travail' && p.effort * defi.planche !== juste) soucis.push('effort × chemin ne donne pas poids × hauteur');
      if (Math.abs(p.chemin(defi.hauteur) - defi.planche) > 1e-9) soucis.push('chemin incohérent');
      return 'planche ' + defi.planche + ' m pour ' + defi.hauteur + ' m, effort ' + p.effort + ' kg';
    }
    var bons = defi.choix.filter(function (c) { return defi.mode === 'robot' ? Defis.pousse(defi, defi.planche, c) > 0 : Defis.pousse(defi, c, defi.robot) > 0; });
    if (bons.length !== 1 || bons[0] !== defi.reponse) soucis.push('il faut un seul bon choix, celui annoncé (bons : ' + bons.join(', ') + ')');
    return (defi.mode === 'robot' ? 'robot qui monte : ' : 'planche qui convient : ') + bons.join(', ');
  }
};

['4', '7', '9'].forEach(function (age) {
  Defis.ATELIERS[age].forEach(function (at) {
    console.log('\n— série ' + age + ' · ' + at.nom + ' : ' + at.defis.length + ' défis —');
    if (at.defis.length < 4) { console.log('✗ un établi a au moins 4 défis'); erreurs++; }
    at.defis.forEach(function (defi, n) {
      var soucis = [], note = '';
      total++;
      ['titre', 'dire', 'bravo'].forEach(function (c) { if (!defi[c]) soucis.push('il manque « ' + c + ' »'); });
      if (defi.type === 'quiz' && !defi.explique) soucis.push('il manque « explique »');
      if (/'/.test(JSON.stringify([defi.titre, defi.dire, defi.bravo, defi.explique]))) soucis.push('apostrophe droite dans un texte');
      if (/ {2}|[\u00a0\u202f]/.test([defi.titre, defi.dire, defi.bravo, defi.explique].join('|'))) soucis.push('espace double ou insécable dans un texte (Dessin.typo s’en charge)');
      var facons = Defis.facons(defi);
      facons.forEach(function (c, k) {
        // chaque présentation, avec le tiroir dans l'ordre du défi puis retourné : rien ne doit changer
        [null, (defi.tiroir || []).map(function (x, i) { return defi.tiroir.length - 1 - i; })].forEach(function (ordre) {
          var d = Defis.presente(defi, { miroir: c.miroir, sens: c.sens, ordre: ordre }), s2 = [], r = '';
          presentations++;
          try { r = verifs[d.type](d, s2); } catch (x) { s2.push('erreur : ' + x.message); }
          if (!k && !ordre) note = r;
          if (age === '4' && d.type === 'roues' && r.split('gagnante(s) : ')[1].indexOf('|') >= 0) s2.push('à 4 ans, une seule bonne façon de poser les roues est attendue');
          s2.forEach(function (x) { soucis.push((k || ordre ? '[' + (c.miroir ? 'miroir ' : '') + (c.sens < 0 ? 'moteur inversé ' : '') + (ordre ? 'tiroir retourné' : '') + '] ' : '') + x); });
        });
      });
      for (var t = 0; t < 30; t++) {                        // un tirage au sort tombe toujours sur une présentation prévue, tiroir complet
        var c = Defis.tirer(defi), d = Defis.presente(defi, c);
        if (!facons.some(function (f) { return f.miroir === c.miroir && f.sens === c.sens; })) soucis.push('tirage hors des présentations prévues');
        if ((d.tiroir || []).slice().sort().join() !== (defi.tiroir || []).slice().sort().join()) soucis.push('tirage : tiroir incomplet');
      }
      note += ' — ' + facons.length + ' présentation' + (facons.length > 1 ? 's' : '');
      if (soucis.length) erreurs++;
      console.log((soucis.length ? '✗ ' : '✓ ') + (n + 1) + '. ' + defi.titre + ' [' + defi.type + '] — ' + note + (soucis.length ? '\n    → ' + soucis.join(' ; ') : ''));
    });
  });
});

// quelques vérités de mécanique, pour être sûr du moteur
console.log('\n— mécanique —');
function R(x, y, z, o) { return Defis.R(x, y, z, o); }
var deux = Sim.engrenages([R(0, 0, 10, { moteur: 1 }), R(3, 0, 20)]);
attend('deux roues voisines tournent en sens contraire', deux.roues[0].sens === 1 && deux.roues[1].sens === -1);
attend('10 dents entraînent 20 dents : 2 tours pour 1', deux.roues[1].w.n === -1 && deux.roues[1].w.d === 2);
var trois = Sim.engrenages([R(0, 0, 10, { moteur: 1 }), R(4, 0, 30), R(8, 0, 10)]);
attend('la roue du milieu ne change ni le sens final ni la vitesse', trois.roues[2].w.n === 1 && trois.roues[2].w.d === 1);
var h = Math.sqrt(12), tri = Sim.engrenages([R(0, 0, 20, { moteur: 1 }), R(4, 0, 20), R(2, h, 20)]);
attend('trois roues en triangle : bloqué, rien ne tourne', tri.bloque && tri.roues.every(function (e) { return e.bloque && e.v === 0; }));
var carre = Sim.engrenages([R(0, 0, 20, { moteur: 1 }), R(4, 0, 20), R(4, 4, 20), R(0, 4, 20)]);
attend('quatre roues en carré : ça tourne', !carre.bloque && carre.roues[2].sens === 1 && carre.roues[3].sens === -1);
var loin = Sim.engrenages([R(0, 0, 20, { moteur: 1 }), R(5, 0, 20)]);
attend('deux roues qui ne se touchent pas : la seconde reste immobile', loin.roues[1].v === 0 && !loin.roues[1].lie);
var dbl = Sim.engrenages([R(0, 0, 10, { moteur: 1 }), R(3, 0, 20, { axe: 'a' }), R(3, 0, 10, { axe: 'a', c: 1 }), R(6, 0, 20, { c: 1 })]);
attend('roue double : ÷2 puis ÷2 = ÷4, même sens que le moteur', dbl.roues[3].w.n === 1 && dbl.roues[3].w.d === 4 && dbl.roues[1].w.n === dbl.roues[2].w.n);
var gros = Sim.engrenages([R(0, 0, 20, { moteur: 1 }), R(3, 0, 20)]);
attend('deux roues trop serrées : chevauchement signalé', gros.chevauche.length === 1);
// l'engrènement : à tout instant, une dent de l'une tombe dans un creux de l'autre
(function () {
  var sc = [R(0, 0, 10, { moteur: 1 }), R(4, 0, 30), R(4, 4, 10), R(4, 7, 20)], res = Sim.engrenages(sc), ok = true;
  res.contacts.forEach(function (c) {
    var a = sc[c[0]], b = sc[c[1]], ea = res.roues[c[0]], eb = res.roues[c[1]], alpha = Math.atan2(b.y - a.y, b.x - a.x);
    [0, 0.13, 0.5, 2.77].forEach(function (t) {
      var ta = ea.phase + Sim.TAU * ea.v * t, tb = eb.phase + Sim.TAU * eb.v * t;
      var s = a.z * (ta - alpha) + b.z * (tb - alpha - Math.PI) - Math.PI, m = ((s % Sim.TAU) + Sim.TAU) % Sim.TAU;
      if (Math.min(m, Sim.TAU - m) > 1e-6) ok = false;
    });
  });
  attend('les dents restent calées dans les creux pendant la rotation (' + res.contacts.length + ' contacts)', ok && res.contacts.length === 3);
})();
attend('levier : 3 × 2 équilibre 2 × 3', Sim.levier([{ d: -2, p: 3 }, { d: 3, p: 2 }]).penche === 0);
attend('levier : 2 × 4 soulève 6 × 1', Sim.levier([{ d: -1, p: 6 }, { d: 4, p: 2 }]).penche === 1);
var b1 = Sim.bille(1), b3 = Sim.bille(3), b4r = Sim.bille(4, true);
attend('pente : un cran de plus = une case de plus (1 → ' + b1.cases + ', 3 → ' + b3.cases + ')', b1.cases === 1 && b3.cases === 3 && Sim.bille(5).cases === 5);
attend('pente : sur le tapis rugueux, moitié moins loin (cran 4 → ' + b4r.cases + ')', b4r.cases === 2);
attend('pente : la vitesse en bas ne dépend que de la hauteur, v² = (10/7) g h', Math.abs(b3.v * b3.v - (10 / 7) * 1100 * b3.h) < 1e-6);
attend('palan : 2 brins, effort divisé par 2 et corde doublée', Sim.palan(2, 6).effort === 3 && Sim.palan(2, 6).corde(2) === 4);
attend('plan incliné : planche 3 fois plus longue que haute, 3 fois moins d’effort', Sim.plan(12, 1, 3).effort === 4 && Sim.plan(12, 2, 6).effort === 4);
attend('plan incliné : pour monter de 1 m sur une planche de 4 m, on parcourt 4 m', Sim.plan(12, 1, 4).chemin(1) === 4);
attend('plan incliné : à égalité rien ne bouge, il faut pousser plus fort', Defis.pousse({ charge: 12, hauteur: 1 }, 2, 6) === 0 && Defis.pousse({ charge: 12, hauteur: 1 }, 2, 8) === 1 && Defis.pousse({ charge: 12, hauteur: 1 }, 2, 4) === -1);
attend('poulie simple : il faut plus que le poids de la charge', Sim.monte(1, 6, 6) === 0 && Sim.monte(1, 6, 8) === 1 && Sim.monte(2, 6, 4) === 1 && Sim.monte(2, 6, 3) === 0);

console.log('\n' + total + ' défis vérifiés sous ' + presentations + ' présentations. ' + (erreurs ? erreurs + ' problème(s).' : 'Tout est soluble.'));
process.exit(erreurs ? 1 : 0);
