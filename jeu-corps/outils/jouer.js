#!/usr/bin/env node
// node jeu-corps/outils/jouer.js [--etapes=0,3] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue toutes les missions des six étapes (0 = l'étoile, puis 1 à 5) à la suite, au doigt : glisser, toucher, frotter, suivre le tube, battre le cœur, respirer, plier le pantin, mesurer.
// Une ou deux erreurs voulues par mission avec leur explication, un rechargement dans la mission 3, une autre étape, le paquet de chaque étape, la fin, le retour.
// (verifier.js, plus ancien, joue à la souris et essaie les navigateurs difficiles.)
'use strict';
var ETAPES = ((process.argv.join(' ').match(/--etapes=([0-5,]+)/) || [])[1] || '0,1,2,3,4,5').split(',').map(Number); process.argv.push('--age=4');   // une seule partie par écran
var R = require('../../outils-jeux/robot.js');
var sonde = function (J) { return J.eval(function () { return JeuCorps.sonde(); }); }, bravo = function (J) { return J.eval(function () { return JeuCorps.etat().bravo; }); };
var ecran = function (J, pts) { return J.eval(function (l) { return l.map(function (q) { var e = JeuCorps.ecran(q[0], q[1]); return { x: e[0], y: e[1] }; }); }, pts); };
async function toucher(J, x, y) { var q = (await ecran(J, [[x, y]]))[0]; await J.point(q.x, q.y); }
async function glisser(J, a, b, pas) { await J.glisser(await ecran(J, [a, b]), pas || 6); }
// une pièce doit pouvoir s'attraper sur 44 px
async function prise(J, pc, ou) {
  var n = await J.eval(function (q) { var e = JeuCorps.ecran(q.x, q.y), p = document.querySelector('#scene .piece[data-i="' + q.i + '"]'); return [[-21, 0], [21, 0], [0, -21], [0, 21]].filter(function (d) { var x = document.elementFromPoint(e[0] + d[0], e[1] + d[1]); return !x || x.closest('.piece') !== p; }).length; }, pc);
  J.verifie(n < 2, ou + ' : une pièce se laisse mal attraper (moins de 44 px)');
}
async function erreur(J, ou, faire) { await J.marque(); await faire(); await J.pause(250); J.fautes++; await J.consigne('#texte', ou + ', aide'); }
// en volume, le dos se cherche : on fait tourner l'enfant au doigt
async function tourner(J, z) { for (var k = 0; k < 8; k++) { var t = J.page.viewportSize(), y = t.height * .6, d = Math.min(t.width, 700) * .16; await J.page.mouse.move(t.width / 2 - d / 2, y); await J.page.mouse.down(); await J.page.mouse.move(t.width / 2, y); await J.page.mouse.move(t.width / 2 + d / 2, y); await J.page.waitForTimeout(120); await J.page.mouse.move(t.width / 2 + d / 2, y); await J.page.mouse.up(); await J.page.waitForTimeout(500); var s = await sonde(J), b = s && s.zones.filter(function (x) { return x.z === z; })[0]; if (b && b.vu) return b; } return null; }
async function libre(J, ou) { await J.attendre(function () { var s = JeuCorps.sonde(); return JeuCorps.etat().bravo || (s && !s.bloque && s.etat !== 'pause'); }, null, ou + ' : le jeu attend l’enfant'); }

var FACONS = {
  glisse: async function (J, s, ou) {
    var pc = s.pieces.filter(function (x) { return x.t && x.libre; })[0], faux = s.cibles.filter(function (c) { return c.t !== pc.t; })[0], intrus = s.pieces.filter(function (x) { return !x.t; });
    await prise(J, pc, ou);
    if (faux) for (var i = 0; i < 2; i++) { await erreur(J, ou, function () { return glisser(J, [pc.x, pc.y], [faux.x, faux.y]); }); J.verifie(!(await sonde(J)).pieces[pc.i].placee, ou + ' : mauvaise place acceptée'); await J.pause(700); }
    for (var n of intrus) { await erreur(J, ou, function () { return glisser(J, [n.x, n.y], [s.cibles[0].x, s.cibles[0].y]); }); await J.pause(700); var a = (await sonde(J)).pieces[n.i]; J.verifie(a.ecartee && !a.placee, ou + ' : intrus accepté'); }
    await glisser(J, [pc.x, pc.y], [pc.x + 30, pc.y > 300 ? pc.y - 90 : pc.y + 160]); await J.pause(600);       // lâchée n'importe où : elle revient
    for (var k = 0; k < 40 && !(await bravo(J)); k++) {
      s = await sonde(J); if (!s || s.bloque) { await J.pause(300); continue; }
      var p = s.pieces.filter(function (x) { return x.t && !x.placee && x.libre && s.cibles.some(function (q) { return q.t === x.t && q.libre; }); })[0], c = p && s.cibles.filter(function (q) { return q.t === p.t && q.libre; })[0]; if (!c) { await J.pause(300); continue; }
      await J.marque(); if (k % 3 === 2) { await toucher(J, p.x, p.y); await J.pause(200); await toucher(J, c.x, c.y); } else await glisser(J, [p.x, p.y], [c.x, c.y]);
      await J.pause(250); if (J.age === 4 && (await sonde(J)).pieces[p.i].placee) J.verifie((await J.dit()).length > 2, ou + ' : une pièce bien placée ne dit rien'); await J.pause(700);
    }
  },
  touche: async function (J, s, ou) {
    for (var e = 0; e < 2; e++) { var z = s.zones.filter(function (x) { return x.z !== s.z; })[e]; await erreur(J, ou, function () { return toucher(J, z.x, z.y); }); await J.pause(900); }
    var n = 0; while (!(await bravo(J)) && n++ < 30) {
      await libre(J, ou); s = await sonde(J); if (!s || !s.z || await bravo(J)) break; if (n > 1) await J.consigne('#texte', ou + ', question');
      var b = s.zones.filter(function (x) { return x.z === s.z; })[0]; if (b.vu === false) b = await tourner(J, s.z) || b; await J.marque(); await toucher(J, b.x, b.y); await J.pause(200); await J.consigne('#texte', ou + ', réponse'); await J.marque();
      if (!J.verifie((await sonde(J)).reste < s.reste || (await sonde(J)).bloque, ou + ' : la bonne partie du corps touchée ne compte pas (' + s.z + ')')) break; await J.pause(300);
      await J.attendre(function (r) { var x = JeuCorps.sonde(); return JeuCorps.etat().bravo || !x || !x.bloque; }, null, ou + ' : la suite');
    }
  },
  frotte: async function (J, s, ou) {
    var frotter = async function (c, n) { var l = []; for (var i = 0; i < n; i++) l.push([c[0] + (i % 2 ? 20 : -20), c[1] + ((i % 4) - 1.5) * 5]); await J.glisser(await ecran(J, l), 2); };
    await erreur(J, ou, function () { return frotter(s.autres[0], 14); }); J.verifie((await sonde(J)).prog === 0, ou + ' : frotter au mauvais endroit nettoie');
    for (var k = 0; k < 30 && !(await bravo(J)); k++) { await libre(J, ou); s = await sonde(J); if (!s || !s.z || await bravo(J)) break; await frotter(s.centres[0], 24); await J.pause(300); }
  },
  trajet: async function (J, s, ou) {
    var saute = false;
    for (var k = 0; k < 60 && !(await bravo(J)); k++) {
      s = await sonde(J); if (!s) break; if (s.etat === 'croque') { if (!k) { J.fautes++; await toucher(J, 800, 400); } await toucher(J, s.bouche[0], s.bouche[1]); await J.pause(300); continue; }
      if (s.etat !== 'glisse' || !s.pts.length) { await J.pause(300); continue; }
      if (s.seg === 3 && !saute) { saute = true; J.fautes++; await glisser(J, s.pts[0], s.pts[s.pts.length - 1], 4); var a = await sonde(J); J.verifie(a.seg === 3 && a.etat === 'glisse', ou + ' : sauter au bout de l’intestin est accepté'); continue; }
      await J.marque(); await J.glisser(await ecran(J, s.pts.filter(function (q, i) { return i % 3 === 0 || i === s.pts.length - 1; })), 1); await J.pause(300); await J.consigne('#texte', ou + ', étape');
    }
  },
  coeur: async function (J, s, ou) {
    var q = (await ecran(J, [[s.x, s.y]]))[0]; await erreur(J, ou, async function () { for (var i = 0; i < 8; i++) { await J.point(q.x, q.y); await J.pause(60); } }); J.verifie((await sonde(J)).bons === 0, ou + ' : marteler le cœur est accepté'); await J.pause(2800);
    for (var k = 0, prochain = 0; k < 90 && !(await bravo(J)); k++) {
      s = await sonde(J); if (!s) break; if (s.bloque) { await J.pause(300); prochain = 0; continue; }
      var t = Date.now(); if (prochain > t) await new Promise(function (r) { setTimeout(r, prochain - t); }); prochain = Date.now() + 60000 / s.tempo / J.vite; await J.point(q.x, q.y);
    }
  },
  poumons: async function (J, s, ou) {
    var q = (await ecran(J, [[s.x, s.y]]))[0], souffle = async function (tenir, lacher) { await J.doigt('touchStart', q.x, q.y); await J.pause(tenir); await J.doigt('touchEnd'); await J.pause(lacher); };
    await erreur(J, ou, async function () { for (var i = 0; i < 4; i++) await souffle(120, 200); }); J.verifie((await sonde(J)).bons === 0, ou + ' : respirer trop vite est accepté');
    for (var k = 0; k < 40 && !(await bravo(J)); k++) { s = await sonde(J); if (!s) break; if (s.bloque) { await J.pause(300); continue; } await souffle(s.lent ? 1350 : 300, s.lent ? 700 : 300); }
  }
};
FACONS.pantin = async function (J, s, ou) {
  await erreur(J, ou, function () { return glisser(J, s.de, s.faux); }); J.verifie((await sonde(J)).reste === s.reste, ou + ' : une mauvaise pose est acceptée'); await J.pause(700);
  for (var k = 0; k < 40 && !(await bravo(J)); k++) { s = await sonde(J); if (!s || s.bloque || !s.j) { await J.pause(300); continue; } await J.marque(); await glisser(J, s.de, s.a, 10); await J.pause(250); var a = await sonde(J); if (a && !a.bloque && a.j === s.j && k > 30) J.verifie(false, ou + ' : ' + s.j + ' ne se plie pas'); if (a && a.reste < s.reste) await J.consigne('#texte', ou + ', pose réussie'); await J.pause(250); }
};
FACONS.toise = async function (J, s, ou) {
  await erreur(J, ou, function () { return glisser(J, s.de, s.faux); }); J.verifie((await sonde(J)).reste === s.reste, ou + ' : une planche trop haute est acceptée'); var faux = {};
  for (var k = 0; k < 40 && !(await bravo(J)); k++) {
    s = await sonde(J); if (!s || s.bloque) { await J.pause(300); continue; } await J.marque();
    if (s.bon) { if (!faux[s.reste]) { faux[s.reste] = 1; await erreur(J, ou, function () { return toucher(J, s.faux[0], s.faux[1]); }); J.verifie((await sonde(J)).reste === s.reste, ou + ' : réponse fausse acceptée'); await J.pause(1000); continue; } await toucher(J, s.bon[0], s.bon[1]); } else await glisser(J, s.de, s.a);
    await J.pause(300); await J.consigne('#texte', ou + ', mesure');
  }
};
FACONS.calcul = async function (J, s, ou) {
  var taper = async function (t) { var p = s.touches[t]; await toucher(J, p[0], p[1]); await J.pause(60); }, ecrire = async function (n) { for (var c of String(n)) await taper(c); await taper('ok'); };
  await taper('5'); await taper('eff'); await taper('ok'); J.verifie(!(await sonde(J)).bloque, ou + ' : une réponse vide est acceptée');
  await erreur(J, ou, function () { return ecrire(s.rep + 1); }); J.verifie((await sonde(J)).reste === s.reste, ou + ' : une réponse fausse est acceptée'); await erreur(J, ou, function () { return ecrire(s.rep + 2); });
  for (var k = 0; k < 6 && !(await bravo(J)); k++) { await libre(J, ou); s = await sonde(J); if (!s || await bravo(J)) break; await J.controle(ou + ' problème ' + (k + 1)); await J.marque(); await ecrire(s.rep); await J.pause(250); await J.consigne('#texte', ou + ', réponse'); await J.attendre(function (r) { var x = JeuCorps.sonde(); return JeuCorps.etat().bravo || !x || !x.bloque; }, null, ou + ' : la suite'); }
};
async function mission(J, i, m) {
  await J.attendre(function (i) { var e = JeuCorps.etat(); return e.ecran === 'jeu' && e.mission === i && !e.bravo; }, i, 'mission ' + (i + 1)); await J.pause(500);
  var ou = 'e' + m + ' m' + (i + 1); await J.consigne('#texte', ou, .8); await J.controle(ou); if (i < 2) await J.reecoute('#redire'); await J.attendre(function () { return !!JeuCorps.sonde(); }, null, ou + ' : la mission arrive'); var s = await sonde(J); await FACONS[s.type](J, s, ou);
  await J.attendre(function () { return JeuCorps.etat().bravo; }, null, ou + ' : le bravo', 15000); J.defis++; await J.pause(400); var avant = J.age; if (m === 2 && await J.eval(function () { return document.documentElement.lang !== 'fr'; })) J.age = 7;   /* « Le sais-tu ? » is a piece of its own: outside French the robot cannot match it with what it heard */ await J.consigne('#savoir', ou + ', à retenir', .7); J.age = avant; await J.controle(ou + ' bravo');
}
async function choisir(J, m) {
  J.age = m < 3 ? 4 : 7; await J.attendre(function () { return document.body.dataset.ecran === 'accueil'; }, null, 'accueil'); await J.touche('.age[data-age="' + (m < 2 ? 4 : 7) + '"]');
  await J.attendre(function () { return JeuCorps.etat().ecran === 'carte'; }, null, 'la carte'); await J.pause(200); await J.marque(); await J.touche('.marche[data-m="' + m + '"]'); await J.pause(200);
  J.verifie(await J.eval(function () { return document.body.dataset.serie; }) === String(m), 'étape ' + m + ' : le bouton n’y mène pas'); if (m < 3) J.verifie(/mission/i.test(await J.dit()), 'la carte des missions est muette'); if (m < 2) await J.reecoute('#reecouter'); }
function faites(J) { return J.eval(function () { return document.querySelectorAll('.mission.faite').length; }); }
async function partie(J) {
  await J.controle('accueil');
  for (var m of ETAPES) {
    await choisir(J, m); await J.controle('carte ' + m); var n = await J.eval(function () { return document.querySelectorAll('.mission').length; }); await J.marque(); await J.touche('.mission[data-i="0"]');
    for (var i = 0; i < n; i++) {
      if (i === 2) { await J.pause(400); await J.recharger(); await choisir(J, m ? m - 1 : 5); J.verifie(await faites(J) === (ETAPES.indexOf(m ? m - 1 : 5) >= 0 && m ? n && await J.eval(function () { return document.querySelectorAll('.mission').length; }) : 0), 'les missions d’une étape passent à l’autre'); await J.touche('#changer'); await choisir(J, m); J.verifie(await faites(J) === 2, 'le rechargement perd des missions'); await J.marque(); await J.touche('.mission[data-i="2"]'); }
      await mission(J, i, m); await J.marque(); await J.touche('#suite');
    }
    await J.attendre(function () { return JeuCorps.etat().cadeau; }, null, 'le paquet de cartes'); await J.pause(400); await J.controle('paquet ' + m); await J.consigne('#cadeauTitre', 'paquet'); J.verifie(await J.voit('#ouvrir'), 'pas de lien vers le paquet'); await J.marque(); await J.touche('#continuer');
    await J.attendre(function () { return JeuCorps.etat().ecran === 'carte'; }, null, 'la carte à la fin'); J.verifie(await faites(J) === n, 'des missions réussies ne sont pas gardées'); await J.controle('carte finie ' + m); if (m !== ETAPES[ETAPES.length - 1]) await J.touche('#changer');
  }
  await J.retour();
}
R.lancer({ jeu: 'jeu-corps', vitesse: 3, pret: function () { return !!window.JeuCorps; }, partie: partie });
