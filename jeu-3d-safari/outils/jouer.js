#!/usr/bin/env node
// node jeu-3d-safari/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue toutes les missions des deux âges au doigt : la jeep, les photos (l'animal est touché là où la caméra le montre), les questions, les chaînes
// alimentaires. Une erreur à chaque étape, l'album, un rechargement dans la mission 3, l'autre âge après la mission 5, la fin et le retour.
'use strict';
var R = require('../../outils-jeux/robot.js');
var etape = function (J) { return J.eval(function () { var s = __safari, e = s.etapeIci(); if (!e) return null; var l = Object.keys(s.A);
  return { t: e.t, dire: e.dire, apres: e.apres, puis: e.puis, options: e.options, chaine: e.chaine, lieu: e.lieu, bons: e.t === 'photo' ? l.filter(function (i) { return e.bon(i); }) : [], ici: s.M.lieuIci, milieu: l.reduce(function (o, i) { o[i] = s.A[i].milieu; return o; }, {}), n: MISSIONS_N() };
  function MISSIONS_N() { return document.getElementById('num').textContent; } }); };

async function aller(J, k) {
  if (await J.eval(function (k) { return __safari.M.lieuIci === k && !__safari.M.enRoute; }, k)) return;
  await J.touche('#milieux button[data-k="' + k + '"]'); await J.attendre(function (k) { return __safari.M.lieuIci === k && !__safari.M.enRoute; }, k, 'l’arrivée dans le milieu ' + (k + 1)); await J.pause(1500);
}
// toucher un de ces animaux, ici ; s'il est caché ou hors de l'écran, on glisse pour regarder ailleurs, ou on attend qu'il marche
async function photo(J, ids) {
  for (var i = 0; i < 60; i++) {
    var c = await J.eval(function (ids) {
      var s = __safari, l = ids.filter(function (i) { return s.A[i].milieu === s.M.lieuIci; }), hors = null, marge = s.etat.age === 4 ? 44 : 24;
      for (var k = 0; k < l.length; k++) { var e = s.ou(l[k]); if (!e.devant) continue; for (var dx of [0, -.5, .5]) for (var dy of [0, -.5, .5]) { var x = e.x + dx * e.r, y = e.y + dy * e.r; if (x > 4 && y > 4 && x < innerWidth - 4 && y < innerHeight - 4 && document.elementFromPoint(x, y) === document.getElementById('toile') && s.Monde.animalSous(x, y, marge) === l[k]) return { x: x, y: y, id: l[k], cote: 2 * (e.r + marge) }; } hors = e; }
      return { hors: hors && hors.x };
    }, ids);
    if (c.id) {
      var avant = await J.eval(function () { return __safari.etat.erreurs; }); J.verifie(c.cote >= 44, c.id + ' offre moins de 44 px au doigt'); await J.point(c.x, c.y);
      if (await J.attendre(function (n) { return __safari.etat.erreurs > n || __safari.etat.attend !== 'photo'; }, avant, '', 1200)) return c.id;
    } else if (c.hors !== null && c.hors !== undefined && i % 3 === 2) { var w = J.taille[0], h = J.taille[1], s = c.hors < w / 2 ? 1 : -1; await J.glisser([{ x: w / 2, y: h * .5 }, { x: w / 2 + s * w * .2, y: h * .5 }]); }
    await J.pause(500);
  }
  await J.image('animal', true); throw new Error('impossible de photographier ' + ids);
}
async function bouton(J, zone, i) { await J.touche(zone + ' button[data-i="' + i + '"]'); }

async function jouerEtape(J, m, n, dernier) {
  var ou = 'm' + (m + 1) + ' étape ' + (n + 1); await J.attendre(function (a) { var e = __safari.etat; return e.ecran === 'jeu' && e.mission === a[0] && e.etape === a[1] && e.attend; }, [m, n], ou);
  var e = await etape(J), t = await J.consigne('#texte', ou); J.verifie(t.replace(/\s/g, '') === e.dire.replace(/\s/g, ''), ou + ' : autre consigne « ' + t + ' »'); if (!m && !n) await J.reecoute('#redire'); await J.marque(); await J.pause(700); await J.controle(ou);
  if (e.t === 'photo') {
    if (await J.voit('#ecoute')) await J.touche('#ecoute');
    var but = e.milieu[e.bons[0]], ici = Object.keys(e.milieu).filter(function (i) { return e.milieu[i] === e.ici && e.bons.indexOf(i) < 0; });
    if (!ici.length) { await aller(J, but); ici = Object.keys(e.milieu).filter(function (i) { return e.milieu[i] === but && e.bons.indexOf(i) < 0; }); }
    if (!ici.length) { await aller(J, (but + 1) % 4); ici = Object.keys(e.milieu).filter(function (i) { return e.milieu[i] === (but + 1) % 4 && e.bons.indexOf(i) < 0; }); }
    if (ici.length) { await J.marque(); await photo(J, ici); await J.consigne('#aide', ou + ', aide'); J.fautes++; await J.controle(ou + ' aide'); }
    if (e.bons.every(function (i) { return e.milieu[i] !== e.ici; }) || ici.length && e.milieu[ici[0]] !== but) await aller(J, but);
    await J.marque(); await photo(J, e.bons);
  } else if (e.t === 'choix') {
    J.verifie(e.options.filter(function (o) { return o.ok; }).length === 1, ou + ' : il faut une seule bonne réponse');
    for (var i = 0; i < e.options.length; i++) if (!e.options[i].ok) { await J.marque(); await bouton(J, '#choix', i); await J.consigne('#aide', ou + ', aide'); J.fautes++; } await J.controle(ou + ' aide');
    await J.marque(); await bouton(J, '#choix', e.options.findIndex(function (o) { return o.ok; }));
  } else {
    for (i = e.chaine.length - 1; i >= 0; i--) await bouton(J, '#tuiles', i); await J.consigne('#aide', ou + ', aide'); J.fautes++; await J.controle(ou + ' aide'); await J.pause(1300);
    for (i = 0; i < e.chaine.length; i++) if (await J.voit('#tuiles button[data-i="' + i + '"]:not(:disabled)')) await bouton(J, '#tuiles', i);
  }
  await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, ou + ' : la réussite'); await J.consigne('#texte', ou + ', réussite'); await J.controle(ou + ' réussite'); await J.marque(); await J.touche('#suite');
}
async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + age + '"]'); await J.attendre(function () { return __safari.etat.ecran === 'plan'; }, null, 'les missions'); if (age === 4) { await J.pause(200); J.verifie((await J.dit()).length > 10, 'la liste des missions n’est pas annoncée'); } }
async function partie(J, age) {
  await J.controle('accueil'); await choisir(J, age); await J.controle('missions'); var N = await J.eval(function () { return document.querySelectorAll('.mission').length; });
  J.verifie(await J.eval(function () { return document.querySelectorAll('.mission:not(:disabled)').length; }) === 1, 'au début, seule la première mission doit être ouverte'); await J.marque(); await J.touche('.mission:not(:disabled)');
  for (var m = 0; m < N; m++) {
    await J.attendre(function (m) { return __safari.etat.mission === m; }, m, 'mission ' + (m + 1)); var n = +(await J.texte('#num')).split('/')[1]; J.verifie(n > 0, 'mission sans étape');
    for (var k = 0; k < n; k++) {
      await jouerEtape(J, m, k);
      if (m === 2 && !k) { await J.recharger(); J.verifie(await J.eval(function () { return __safari.etat.ecran; }) === 'plan', 'après rechargement, on retrouve ses missions'); await J.marque(); await J.touche('.mission:nth-child(3)'); await jouerEtape(J, m, 0); }
    }
    await J.attendre(function () { return __safari.etat.ecran === 'fin'; }, null, 'fin de la mission ' + (m + 1)); await J.consigne('#finTitre', 'fin de mission', .3); await J.controle('fin m' + (m + 1)); J.verifie(await J.voit('#paquet'), 'pas de paquet de cartes'); J.defis++;
    if (!m) {
      await J.touche('#finPlan'); await J.marque(); await J.touche('#ouvreAlbum'); await J.pause(300); await J.controle('album'); if (age === 4) J.verifie((await J.dit()).length > 5, 'l’album s’ouvre sans un mot'); await J.marque(); await J.touche('.page:not(.vide)'); await J.consigne('#ficheFaits', 'fiche de l’album', .4); await J.controle('fiche'); await J.marque(); await J.touche('.page.vide');
      if (age === 4) { await J.pause(300); J.verifie(/Cet animal vit/.test(await J.dit()), 'page vide de l’album muette'); if (J.verifie(await J.voit('#albumRedire'), 'pas de bouton pour réécouter dans l’album')) await J.reecoute('#albumRedire', 'album'); } await J.touche('#fermeAlbum'); await J.marque(); await J.touche('.mission:nth-child(2)');
    } else if (m === 4 && N > 5) {
      await J.touche('#finPlan'); await J.touche('#changerAge'); await choisir(J, 11 - age); J.verifie(await J.eval(function () { return document.querySelectorAll('.mission:not(:disabled)').length; }) === 1, 'l’autre âge doit partir de la mission 1'); await J.marque(); await J.touche('.mission'); await jouerEtape(J, 0, 0);
      await J.touche('#versPlan'); await J.touche('#changerAge'); await choisir(J, age); await J.marque(); await J.touche('.mission:nth-child(6)');
    } else await J.touche('#finSuite');
  }
  await J.attendre(function () { return __safari.etat.ecran === 'plan'; }, null, 'les missions à la fin'); J.verifie(await J.eval(function () { return document.querySelectorAll('.mission.faite').length; }) === N, 'des missions réussies ne sont pas gardées'); await J.controle('missions faites'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-safari', en3d: true, vitesse: 6, pret: function () { return window.__safari && /accueil|plan/.test(__safari.etat.ecran); }, partie: partie });
