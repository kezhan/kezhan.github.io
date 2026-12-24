#!/usr/bin/env node
// node jeu-3d-ocean/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les huit missions des deux âges au doigt : on touche l'eau pour avancer et l'animal pour le photographier. Une erreur par mission,
// l'aide, le carnet, un rechargement après la mission 3, l'autre âge après la mission 5, la fin, l'exploration et le retour.
'use strict';
var fs = require('fs'), path = require('path'), R = require('../../outils-jeux/robot.js');
var D = import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '..', 'donnees.js')).toString('base64'));

// on touche l'eau du côté où l'on veut aller, comme un enfant ; rend faux si une fenêtre s'est ouverte en chemin
async function piloter(J, x, y, tol, tours) {
  for (var i = 0; i < (tours || 400); i++) {
    var r = await J.eval(function (a) {
      var m = __plongee.monde, s = m.sub, dx = a.x - s.x, dy = a.y - s.y, d = Math.hypot(dx, dy), e = __plongee.etat(), t = document.querySelector('#toile'), a0 = Math.atan2(dy, dx);
      if (e.bloque || e.ecran !== 'jeu') return { bloque: 1 }; if (d < a.tol) return { fini: 1 };
      for (var da of [0, .35, -.35, .7, -.7]) for (var f of [1, .6, .35, .2]) {
        var pas = Math.min(da ? Math.max(d, 4) : d, 13 * f), c = m.ecran({ x: s.x + Math.cos(a0 + da) * pas, y: s.y + Math.sin(a0 + da) * pas, z: 0 });
        if (c.x > 6 && c.y > 6 && c.x < innerWidth - 6 && c.y < innerHeight - 6 && document.elementFromPoint(c.x, c.y) === t && !m.viser(c.x, c.y).animal) return { x: c.x, y: c.y };
      } return {};
    }, { x: x, y: y, tol: tol });
    if (r.fini) return true; if (r.bloque) return false; if (r.x) await J.point(r.x, r.y); await J.pause(260);
  }
  return false;
}
async function photographier(J, id, nom) {
  for (var i = 0; i < 400; i++) {
    var r = await J.eval(function (id) {
      var m = __plongee.monde, s = m.sub, a = null, d = 1e9; if (__plongee.etat().bloque) return { bloque: 1 };
      m.animaux.forEach(function (b) { var e = Math.hypot(b.pos.x - s.x, b.pos.y - s.y); if (b.id === id && e < d) { d = e; a = b; } });
      var c = m.ecran(a.pos), dans = c.x > 8 && c.y > 8 && c.x < innerWidth - 8 && c.y < innerHeight - 8;
      return { x: a.pos.x, y: a.pos.y, d: d, cx: c.x, cy: c.y, dans: dans, sx: s.x, rayon: a.rayon, vise: dans && a.vu && document.elementFromPoint(c.x, c.y) === document.querySelector('#toile') && m.viser(c.x, c.y).animal === a };
    }, id);
    if (r.bloque) {
      if (await J.voit('#photo')) { if ((await J.texte('#pNom')) === nom) return true; if (!await J.voit('#pSur.doux')) return false; await J.marque(); await J.touche('#pSuite'); }
      else if (await J.voit('#carnet')) await J.touche('#cFermer');   // le doigt a débordé sur le bouton du carnet, tout près
      await J.pause(300); continue;
    }
    if (r.vise && r.d < 30) { await J.marque(); await J.point(r.cx, r.cy); await J.attendre(function () { return !document.querySelector('#photo').hidden; }, null, '', 9000); continue; }
    if (r.d > 9 + r.rayon || !r.dans) await piloter(J, r.x + (r.sx < r.x ? -1 : 1) * (r.rayon + 5) * [1, .5, 0][i % 3], Math.min(-2.5, r.y + 1), 3, 6); else await J.pause(350);
  }
  throw new Error('impossible de photographier ' + id);
}
var FAUX = { 4: ['clown', 'tortue', 'clown', 'tortue', 'meduse', 'dauphin', 'requin', 'requin'], 7: { 1: 'meduse', 3: 'calmar', 4: 'lanterne', 5: 'calmar', 7: 'baudroie' } };

async function mission(J, d, age, i) {
  var m = d.MISSIONS[age][i];
  await J.attendre(function (i) { var e = __plongee.etat(); return e.iMission === i && !e.bloque && e.ecran === 'jeu' && document.querySelector('#mTexte').textContent; }, i, 'mission ' + (i + 1));
  await J.consigne('#mTexte', 'mission ' + (i + 1)); await J.pause(500); await J.controle('m' + (i + 1));
  if (i === 0) { await J.reecoute('#redire'); await J.marque(); await J.touche('#bAide'); await J.consigne('#aide', 'aide'); await J.controle('aide'); }
  if (m.type === 'photo') {
    var f = FAUX[age][i];
    if (f) {
      if (await photographier(J, f, d.animal(f).nom)) {              // en chemin, le doigt a pu trouver tout de suite le bon animal
        await J.consigne('#pAide', 'conseil après une mauvaise photo'); await J.controle('m' + (i + 1) + '-erreur'); J.fautes++;
        await J.touche('#pSuite'); await J.attendre(function () { return __plongee.etat().aideActive && !__plongee.etat().bloque; }, null, 'la flèche après une erreur');
      }
    }
    var but = m.cible[0]; await photographier(J, but, d.animal(but).nom); await J.consigne('#pFait', 'photo réussie'); await J.controle('m' + (i + 1) + '-photo');
    J.verifie(await J.eval(function () { return document.querySelector('#pImage').naturalWidth === 320; }), 'la photo est vide'); if (i < 2) await J.reecoute('#pRedire', 'photo'); await J.marque(); await J.touche('#pSuite');
  } else if (m.type === 'profondeur') {
    await piloter(J, 24, d.hauteur(190), 2); await J.attendre(function () { return /Trop bas/.test(document.querySelector('#aide').textContent); }, null, 'le conseil quand on descend trop bas'); J.fautes++;
    for (var t = 0; t < 8; t++) { await piloter(J, 24, d.hauteur(100), .7); if (await J.attendre(function () { return __plongee.etat().bloque || __plongee.etat().iMission; }, null, '', 1500)) break; }
  } else {
    // un animal passé sous le doigt a pu être photographié en chemin : on ferme sa photo et on continue
    for (var v = 0; v < 8 && !await piloter(J, 58, d.hauteur(m.sous) - 2.5, 2) && !await J.voit('#quiz'); v++) { await J.attendre(function () { return !document.querySelector('#photo').hidden || !document.querySelector('#quiz').hidden; }, null, '', 1500); if (await J.voit('#photo')) await J.touche('#pSuite', true); }
    await J.attendre(function () { return !document.querySelector('#quiz').hidden; }, null, 'la question'); await J.pause(500); await J.controle('m' + (i + 1) + '-question'); 
    // temps accéléré : notre dernier toucher sur l'eau peut arriver après la garde du jeu (450 ms) et répondre ; on le note et on passe la suite
    var deja = await J.voit('#qSuite'); if (deja) J.dis('le toucher sur l’eau est arrivé sur la bonne réponse');
    var bon = m.choix.findIndex(function (c) { return c.ok; });
    for (var k = 0; k < m.choix.length && !deja; k++) if (k !== bon && !await J.voit('#qChoix button:nth-child(' + (k + 1) + ').non')) { await J.touche('#qChoix button:nth-child(' + (k + 1) + ')'); await J.pause(300); J.verifie((await J.texte('#qAide')).length > 10 && !await J.voit('#qSuite'), 'mauvaise réponse sans indice'); J.fautes++; }
    await J.reecoute('#qRedire', 'question'); if (!deja) await J.touche('#qChoix button:nth-child(' + (bon + 1) + ')'); await J.attendre(function () { return !document.querySelector('#qSuite').hidden; }, null, 'Continuer'); await J.controle('m' + (i + 1) + '-reponse'); await J.marque(); await J.touche('#qSuite');
  }
  J.defis++;
}
async function choisir(J, age) { await J.marque(); J.age = age; await J.touche('.age[data-age="' + age + '"]'); }

async function partie(J, age) {
  var d = await D, n = d.MISSIONS[age].length; await J.controle('accueil'); await choisir(J, age);
  for (var i = 0; i < n; i++) {
    await mission(J, d, age, i);
    if (i === 1) { await J.attendre(function () { return !__plongee.etat().bloque; }, null, 'mission suivante'); await J.pause(700); await J.marque(); await J.touche('#bCarnet'); await J.consigne('#cLecture', 'carnet'); await J.controle('carnet'); await J.marque(); await J.touche('#cPages li:not(.pasvu) button'); await J.consigne('#cLecture', 'page du carnet'); await J.reecoute('#cRedire', 'carnet'); await J.touche('#cFermer'); await J.marque(); await J.touche('#redire'); }
    if (i === 2) { await J.attendre(function (i) { return __plongee.etat().iMission === i; }, 3, 'mission 4'); await J.recharger(); await choisir(J, age); }        // on reprend à la mission 4
    if (i === 4) { await J.touche('#maison'); await choisir(J, 11 - age); await J.attendre(function () { return __plongee.etat().iMission === 0 && document.querySelector('#mTexte').textContent && __plongee.etat().ecran === 'jeu'; }, null, 'l’autre âge à la mission 1'); await J.pause(900); await J.consigne('#mTexte', 'première mission de l’autre âge'); await J.controle('autre âge'); await J.touche('#maison'); await choisir(J, age); }
  }
  await J.attendre(function () { return __plongee.etat().ecran === 'final'; }, null, 'la fin'); await J.consigne('#fTexte', 'fin'); await J.controle('fin'); J.verifie(await J.voit('#fLien'), 'pas de paquet de cartes à la fin');
  await J.marque(); await J.touche('#explorer'); await J.consigne('#mTexte', 'exploration'); await J.controle('exploration'); await J.touche('#maison'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-ocean', en3d: true, vitesse: 8, pret: function () { return window.__plongee && document.body.dataset.ecran === 'accueil'; }, partie: partie });
