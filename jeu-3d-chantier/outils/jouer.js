#!/usr/bin/env node
// node jeu-3d-chantier/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les neuf missions des deux âges à la suite, au doigt : boutons gardés enfoncés, objets touchés dans la scène, en suivant ce que l'aide montre à l'enfant.
// Un geste faux par mission (avec son explication), toutes les mauvaises réponses des questions, un rechargement dans la mission 3, l'autre âge, la fin, le retour.
// (jouer.mjs et erreurs.mjs, plus anciens, jouent une mission à la fois.)
'use strict';
var R = require('../../outils-jeux/robot.js');
// le geste faux : « tenir » des boutons, « avant » un choix à faire d'abord, « touche » un mauvais endroit, « choix » une mauvaise réponse ; « jusque » : après ce message ; « pips » : après n étapes
var FAUX = {
  '4:1': { touche: function () { var j = __jeu.guide().toucheObjet; return __jeu.mission().point(j === 'camion' ? 'pelleteuse' : 'camion'); }, dit: /^Ça, c’est le camion-benne\./ },
  '4:2': { tenir: ['action'], dit: /godet est vide/ }, '4:3': { tenir: ['action', 'x+'], dit: /c’est la droite/ }, '4:4': { tenir: ['x-'], dit: /Reviens entre les cônes/ }, '4:5': { tenir: ['action'], dit: /tombe à côté/ },
  '4:6': { jusque: /Accroché/, tenir: ['x-'], dit: /cogne|Pas ici/ }, '4:7': { touche: function () { var m = __jeu.mission(); return m.point(m.pieces.find(function (p) { return p.n !== m.attendu; }).n); }, dit: /./ }, '4:8': { jusque: /Accroché/, tenir: ['x-'], dit: /cogne|Pas ici/ }, '4:9': { choix: 1, dit: /./ },
  '7:1': { touche: function () { var M = __jeu.M, g = __jeu.guide().toucheSol, s = g.x > 0 ? -3 : 3; return M.ecran(new M.T.Vector3(g.x + s * 2, 0, g.z)); }, dit: /Pas ici\. Compte les carreaux/ },
  '7:2': { pips: 1, tenir: ['y-'], dit: /Remonte-le tout en haut/ }, '7:3': { tenir: ['action'], dit: /Trop dur/ }, '7:4': { tenir: ['action'], dit: /Trop dur/ }, '7:5': { tenir: ['action'], dit: /frotte trop/ }, '7:6': { tenir: ['action'], dit: /Pas encore/ },
  '7:7': { pips: 1, tenir: ['action'], avant: '1', dit: /ouvrier qui décolle/ }, '7:8': { tenir: ['action'], dit: /bascule en avant/ }, '7:9': { jusque: /Accroché/, tenir: ['x-'], dit: /cogner|Pas ici/ }
};
var lire = function (J) { return J.eval(function () {
  var v = function (id) { return !document.getElementById(id).hidden; }, g = __jeu.guide(), M = __jeu.M, o = { ecran: __jeu.etat().ecran, bravo: v('bravo'), quiz: v('quiz'), aide: __jeu.etat().aide.replace(/[\u00a0\u202f]/g, ' '), texte: __jeu.etat().texte.replace(/[\u00a0\u202f]/g, ' '), pips: document.querySelectorAll('#compteur .plein').length, B: {}, g: g && JSON.parse(JSON.stringify(g)) };
  document.querySelectorAll('#commandes [data-cmd], #commandes [data-choix]').forEach(function (b) { var q = b.getBoundingClientRect(); if (q.width) o.B[b.dataset.cmd || 'c:' + b.dataset.choix] = { x: q.x + q.width / 2, y: q.y + q.height / 2 }; });
  if (g && (g.toucheObjet || g.touchePiece)) o.tape = __jeu.mission().point(g.toucheObjet || g.touchePiece); if (g && g.toucheSol) o.tape = M.ecran(new M.T.Vector3(g.toucheSol.x, M.sol.hauteur(g.toucheSol.x, g.toucheSol.z), g.toucheSol.z)); if (o.tape) o.tape = { x: o.tape.x, y: o.tape.y };
  if (o.tape) { var e = document.elementFromPoint(o.tape.x, o.tape.y); o.cache = !e || e.id !== 'toile'; } return o; }); };
// garder des boutons enfoncés, un doigt chacun ; une liste vide relève les doigts
async function tenir(J, noms, B) {
  noms = noms.filter(function (n) { return B[n]; }); var k = noms.join(); if (k === (J.tenus || '')) return; if (J.tenus) await envoyer(J, 'touchEnd', []); J.tenus = k; if (noms.length) await envoyer(J, 'touchStart', noms.map(function (n, i) { return { x: B[n].x, y: B[n].y, id: i }; }));
}
async function envoyer(J, type, pts) { J.cdp = J.cdp || await J.page.context().newCDPSession(J.page); await J.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts }); }

async function quiz(J, ou) {
  await tenir(J, [], {}); await J.pause(700); await J.consigne('#qQuestion', ou + ', question'); await J.controle(ou + ' question');
  while (await J.voit('#qChoix button:not([data-ok]):not(:disabled)')) { await J.marque(); await J.touche('#qChoix button:not([data-ok]):not(:disabled)'); await J.consigne('#qAide', ou + ', explication'); J.fautes++; }
  await J.controle(ou + ' question, aide'); await J.marque(); await J.touche('#qChoix button[data-ok]'); await J.consigne('#qAide', ou + ', bonne réponse'); await J.controle(ou + ' question, réussie'); await J.reecoute('#qRedire', 'question'); await J.marque(); await J.touche('#qSuite');
}
async function faux(J, f, ou) {
  await tenir(J, [], {}); var s = await lire(J), avant = f.jusque ? s.aide : '', fin = Date.now() + 15000, p; await J.marque();
  if (f.touche) { p = await J.eval(f.touche); await J.point(p.x, p.y); }
  if (f.avant) { await J.touche('#commandes [data-choix="' + f.avant + '"]'); await J.pause(300); s = await lire(J); }
  if (f.choix) { p = Object.keys(s.B).filter(function (b) { return /^c:/.test(b) && b !== 'c:' + s.g.choix; })[0]; await J.touche('#commandes [data-choix="' + p.slice(2) + '"]'); }
  if (f.tenir) await tenir(J, f.tenir, s.B);
  do { s = await lire(J); } while (!(s.aide && s.aide !== avant && f.dit.test(s.aide)) && Date.now() < fin); J.fautes++;
  if (J.verifie(s.aide && s.aide !== avant && f.dit.test(s.aide), ou + ' : pas d’explication après le geste faux (« ' + s.aide + ' »)')) await J.consigne('#aide', ou + ', aide'); await tenir(J, [], {}); await J.controle(ou + ' aide'); await J.pause(600);
}
async function mission(J, m) {
  var ou = 'm' + (m + 1), f = FAUX[J.age + ':' + (m + 1)], faite = false, cle = '', bouge = Date.now(), dernier = '', texte = '';
  await J.attendre(function (m) { var e = __jeu.etat(); return e.ecran === 'jeu' && e.i === m; }, m, ou); await J.pause(500);
  while (true) {
    var s = await lire(J), g = s.g; if (s.bravo) break; if (s.quiz) { await quiz(J, ou); await J.attendre(function () { return document.getElementById('quiz').hidden; }, null, ou + ' : la question fermée'); bouge = Date.now(); continue; }
    if (s.texte !== texte) { texte = s.texte; await tenir(J, [], {}); for (var v = 0; J.age === 4 && v < 40 && (await J.dit()).length < 10; v++) await J.pause(100); if (J.age === 4) J.verifie((await J.dit()).length >= 10, ou + ' : consigne muette « ' + texte + ' »'); await J.consigne('#mTexte', ou, -1);      // la voix la dit avec d'autres mots
      await J.controle(ou + ' « ' + texte.slice(0, 30) + ' »'); if (!m && !faite) { await J.reecoute('#redire'); } await J.marque(); continue; }
    if (f && !faite && g && (f.jusque ? f.jusque.test(s.aide) : s.pips >= (f.pips || 0))) { faite = true; await faux(J, f, ou); continue; }
    var k = s.texte + s.pips; if (k !== cle) { cle = k; bouge = Date.now(); } dernier = JSON.stringify(g); if (Date.now() - bouge > 30000) { await J.image('blocage', true); throw new Error(ou + ' bloquée : « ' + s.texte + ' » ' + dernier); }
    if (!g) await tenir(J, [], {}); else if (g.choix !== undefined) { await tenir(J, [], {}); if (s.B['c:' + g.choix]) await J.touche('#commandes [data-choix="' + g.choix + '"]', true); await J.pause(300); }
    else if (s.tape) { await tenir(J, [], {}); J.verifie(!s.cache, ou + ' : cible cachée ou hors de l’écran, ' + dernier.slice(0, 60)); await J.point(s.tape.x, s.tape.y); await J.pause(300); }
    else await tenir(J, [].concat(g.cmd || []), s.B);
  }
  await tenir(J, [], {}); if (f) J.verifie(faite, ou + ' : le geste faux n’a pas pu être essayé'); J.defis++; await J.pause(300); await J.consigne('#bFait', ou + ', à retenir', .7); await J.controle(ou + ' réussite'); J.verifie(await J.voit('#bPaquet'), 'pas de paquet de cartes');
}
async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + age + '"]'); await J.attendre(function () { return __jeu.etat().ecran === 'menu'; }, null, 'les missions'); await J.consigne('#mPhrase', 'les missions'); }
async function partie(J, age) {
  await J.controle('accueil'); await choisir(J, age); await J.controle('missions'); var N = await J.eval(function () { return document.querySelectorAll('.mis').length; }); J.verifie(await J.eval(function () { return document.querySelectorAll('.mis.fermee').length; }) === N - 1, 'au début, seule la première mission doit être ouverte');
  await J.marque(); await J.touche('.mis.fermee'); await J.consigne('#mPhrase', 'mission fermée'); await J.marque(); await J.touche('.mis[data-m="1"]');
  for (var m = 0; m < N; m++) {
    if (m === 2) { await J.attendre(function () { return __jeu.etat().ecran === 'jeu'; }, null, 'mission 3'); await J.recharger(); await choisir(J, age); await J.marque(); await J.touche('.mis[data-m="3"]'); }
    await mission(J, m); if (!m && age === 4) await J.reecoute('#bRedire', 'fenêtre de réussite'); await J.marque(); await J.touche('#bSuite');
    if (m === 4) {
      await J.attendre(function () { return __jeu.etat().i === 5; }, null, 'mission 6'); await J.touche('#maison'); await J.marque(); await J.touche('#bSavoir'); await J.pause(300); await J.controle('ce que je sais'); if (age === 4) J.verifie((await J.dit()).length > 20, 'la fenêtre « ce que je sais » est muette à 4 ans'); if (age === 4) await J.reecoute('#vRedire', 'ce que je sais'); await J.touche('#vFermer');
      await J.touche('#bAge'); await choisir(J, 11 - age); J.verifie(await J.eval(function () { return document.querySelectorAll('.mis.faite').length; }) === 0, 'les missions d’un âge passent à l’autre'); await J.touche('.mis[data-m="1"]'); await J.pause(1000); await J.touche('#maison'); await J.touche('#bAge'); await choisir(J, age); await J.marque(); await J.touche('.mis[data-m="6"]');
    }
  }
  await J.attendre(function () { return __jeu.etat().ecran === 'menu'; }, null, 'la fin'); await J.consigne('#mPhrase', 'fin'); await J.controle('fin'); J.verifie(await J.eval(function () { return document.querySelectorAll('.mis.faite').length; }) === N, 'des missions réussies ne sont pas gardées'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-chantier', en3d: true, vitesse: 4, pret: function () { return window.__jeu && /accueil|menu/.test(__jeu.etat().ecran); }, partie: partie });
