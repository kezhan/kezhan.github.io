#!/usr/bin/env node
// node jeu-3d-abeilles/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les neuf missions des deux âges au doigt : dans le pré, le robot touche l'herbe pour s'approcher, puis la fleur, la bête ou le trou ; dans la ruche,
// l'alvéole ou l'abeille. Une erreur voulue par mission et à chaque question, l'aide, un rechargement dans la mission 3, l'autre âge, la fin et le retour.
// (jouer.mjs, plus ancien, joue aussi sans paquet.js et mesure les images par seconde.)
'use strict';
var R = require('../../outils-jeux/robot.js'), fs = require('fs'), path = require('path'), D;
var etat = function (J) { return J.eval(function () { var e = __ruche.etat(); return { ecran: e.ecran, id: e.id, bloque: e.bloque, erreurs: e.erreurs, n: e.e.n || 0, n2: e.e.n2 || 0, porte: e.e.porte, etape: e.e.etape }; }); };

// où mettre le doigt pour toucher « quoi » ; s'il n'est pas à l'écran, où toucher l'herbe pour s'en approcher
var chercher = function (J, q, essai) { return J.eval(function (a) {
  var q = a[0], essai = a[1], m = __ruche.monde, toile = document.getElementById('toile'), pre = m.lieu === 'pre', ab = m.abeille.pos, l = [], plein = function (x, y) { return x > 3 && y > 3 && x < innerWidth - 3 && y < innerHeight - 3 && document.elementFromPoint(x, y) === toile; };
  if (q.fleur) m.fleurs.forEach(function (f, i) { if (q.fleur.indexOf(f.espece) >= 0 && f.butinee <= 0 && !f.pollinisee && f.pousse >= 1 && f !== __ruche.etat().e.source) l.push([f.coeur, function (v) { return v.type === 'fleur' && v.ref === f; }]); });
  if (q.ruche) l.push([{ x: 0, y: 3.2, z: -6 }, function (v) { return v.type === 'ruche'; }]);
  if (q.bete) m.betes.forEach(function (b) { if (b.id === q.bete) l.push([b.pos, function (v) { return v.type === 'bete' && v.ref === b; }]); });
  if (q.trou) m.trous.forEach(function (t) { if (!t.plante) l.push([{ x: t.pos.x, y: t.pos.y + .3, z: t.pos.z }, function (v) { return v.type === 'trou' && v.ref === t; }]); });
  if (q.role) m.habitants.forEach(function (h) { if (h.role === q.role && h.mode !== 'cour') l.push([{ x: h.x, y: h.y, z: .6 }, function (v) { return v.habitant === h; }]); });
  if (q.cel) m.cellules.forEach(function (c) { if (q.cel.indexOf(c.etat) >= 0 && Math.abs(c.c - m.C0) <= q.dc && Math.abs(c.r - m.R0) <= q.dr && !c.nourrie && (q.lancees || !c.lance)) l.push([{ x: c.x, y: c.y, z: .1 }, function (v) { return v.cellule === c; }]); });
  if (q.cote !== undefined) { var c = m.cellule(m.C0, m.R0), g = q.cote * Math.PI / 3; l.push([{ x: c.x + Math.cos(g) * .87, y: c.y + Math.sin(g) * .87, z: 0 }, function (v) { return m.coteTouche(c, v.x, v.y) === q.cote; }]); }
  if (!l.length) return { rien: true };
  l.sort(function (a, b) { return Math.hypot(a[0].x - ab.x, a[0].z - ab.z) - Math.hypot(b[0].x - ab.x, b[0].z - ab.z); });
  for (var i = 0; i < l.length; i++) { var s = m.ecran(l[i][0]); for (var o of [[0, 0], [0, -10], [10, 0], [-10, 0], [0, 12]]) if (plein(s.x + o[0], s.y + o[1]) && l[i][1](m.viser(s.x + o[0], s.y + o[1]))) {          // la cible au doigt, mesurée
    var x = s.x + o[0], y = s.y + o[1], cote = function (dx, dy) { for (var k = 0; k < 80; k += 4) if (!l[i][1](m.viser(x + dx * k, y + dy * k))) return k; return 80; }; return { x: x, y: y, l: cote(1, 0) + cote(-1, 0), h: cote(0, 1) + cote(0, -1) }; } }
  if (!pre) return { cache: true };
  var c0 = l[0][0], bx = c0.x + (essai > 6 ? (essai % 4 < 2 ? 2.5 : -2.5) : 0), bz = c0.z + (essai > 12 ? 1.5 : 3.5), mieux = null;
  for (i = 0; i <= 14; i++) for (var j = 0; j <= 12; j++) { x = 12 + (innerWidth - 24) * i / 14; y = 60 + (innerHeight - 72) * j / 12; if (!plein(x, y)) continue; var v = m.viser(x, y); if (v.type !== 'sol') continue; var d = Math.hypot(v.pos.x - bx, v.pos.z - bz); if (!mieux || d < mieux.d) mieux = { x: x, y: y, d: d, sol: true }; }
  return mieux || { cache: true };
}, [q, essai || 0]); };
async function toucher(J, q, fini, v, ou) {
  for (var k = 0; k < 40; k++) {
    if (k && await J.eval(fini, v)) return true;      // machine lente : le toucher d'avant a compté pendant qu'on attendait
    var c = await chercher(J, q, k); if (c.x === undefined) { await J.pause(500); continue; }
    if (!c.sol && c.l < 44 && c.h < 44) J.dis(ou + ' : au doigt ' + c.l + 'x' + c.h + ' px pour ' + JSON.stringify(q)); await J.point(c.x, c.y);
    if (c.sol) { await J.attendre(function () { return !__ruche.monde.abeille.but; }, null, '', 1800); continue; }
    if (await J.attendre(fini, v, '', 3500)) return true; await repos(J);
  }
  await J.image('blocage', true); throw new Error(ou + ' : jamais réussi à toucher ' + JSON.stringify(q));
}
var repos = function (J) { return J.attendre(function () { var m = __ruche.monde, a = m.abeille; return __ruche.etat().bloque || m.lieu !== 'pre' || a.action <= 0 && !a.but; }, null, '', 12000); };
var plus = function (n) { return __ruche.etat().e.n > n; };
async function avance(J, q, ou) { await J.attendre(function () { return !__ruche.etat().bloque; }, null, ou + ' : le jeu libre'); await toucher(J, q, plus, (await etat(J)).n, ou); await repos(J); }
// se tromper exprès : une aide s'écrit et, à 4 ans, se dit ; « compte » : le jeu la compte comme une erreur
async function faute(J, q, ou, motif) {
  await J.attendre(function () { return !__ruche.etat().bloque; }, null, ou + ' : le jeu libre'); await J.eval(function () { document.getElementById('aide').hidden = true; }); await J.marque();
  await toucher(J, q, function () { return !document.getElementById('aide').hidden; }, null, ou + ', erreur'); var t = await J.consigne('#aide', ou + ', aide'); if (motif) J.verifie(motif.test(t) || /^Coucou/.test(t), ou + ' : aide sans rapport « ' + t + ' »'); J.fautes++; await J.controle(ou + ' aide'); await repos(J);
}
async function quiz(J, q, ou) {
  await J.attendre(function (t) { return !document.getElementById('quiz').hidden && document.getElementById('qQuestion').textContent.replace(/\s/g, '') === t; }, q.question.replace(/\s/g, ''), ou + ' : la question'); await J.controle(ou + ' question');
  while (await J.voit('#qChoix button:not([data-ok]):not(:disabled)')) { await J.marque(); await J.touche('#qChoix button:not([data-ok]):not(:disabled)'); await J.consigne('#qAide', ou + ', aide'); J.fautes++; } await J.controle(ou + ' question, aide');
  await J.touche('#qChoix button[data-ok]'); await J.attendre(function () { return !document.getElementById('qSuite').hidden; }, null, ou + ' : la suite'); await J.controle(ou + ' question, réussie'); await J.reecoute('#qRedire', 'question'); await J.touche('#qSuite');
}
var SORTES = {
  butiner: async function (J, m, ou) {
    var autres = ['pissenlit', 'bleuet', 'lavande', 'marguerite', 'coquelicot'].filter(function (f) { return m.especes.indexOf(f) < 0; }); await faute(J, { fleur: autres }, ou, J.age === 4 ? /Cherche une fleur/ : /pollen/);
    for (var i = 0; i < m.n; i++) await avance(J, { fleur: m.especes }, ou);
    if (m.retour) { await J.attendre(function (t) { return document.getElementById('mTexte').textContent.replace(/\s/g, '') === t; }, m.texteRetour.replace(/\s/g, ''), ou + ' : le retour'); await toucher(J, { ruche: 1 }, function () { return __ruche.etat().bloque; }, null, ou); }
  },
  ruche: async function (J, m, ou) { await faute(J, { fleur: ['pissenlit', 'bleuet', 'lavande', 'marguerite', 'coquelicot'] }, ou, /ruche/); await toucher(J, { ruche: 1 }, function () { return __ruche.etat().bloque; }, null, ou); },
  betes: async function (J, m, ou) {
    if (!m.demandes) { await faute(J, { bete: 'araignee' }, ou, /pas un insecte/); await faute(J, { bete: 'escargot' }, ou, /pas un insecte/); for (var b of m.bons) await avance(J, { bete: b }, ou); return; }
    await faute(J, { bete: 'coccinelle' }, ou, /papillon/); for (var d of m.demandes) { await J.attendre(function (t) { return document.getElementById('mTexte').textContent.replace(/\s/g, '') === t; }, d.texte.replace(/\s/g, ''), ou + ' : ' + d.id); await J.consigne('#mTexte', ou, .4); await J.marque(); await avance(J, { bete: d.id }, ou); }
  },
  polliniser: async function (J, m, ou) {
    for (var i = 0; i < m.n; i++) { await toucher(J, { fleur: ['lavande', 'pissenlit', 'bleuet'] }, function () { return !!__ruche.etat().e.porte; }, null, ou); await repos(J); var p = (await etat(J)).porte; if (!i) await faute(J, { fleur: ['lavande', 'pissenlit', 'bleuet', 'marguerite'].filter(function (f) { return f !== p; }) }, ou, /ne sert qu/); await avance(J, { fleur: [p] }, ou); }
    await quiz(J, m.quiz, ou);
  },
  planter: async function (J, m, ou) { for (var i = 0; i < m.n; i++) await avance(J, { trou: 1 }, ou); },
  proteger: async function (J, m, ou) { for (var q of m.questions) await quiz(J, q, ou); await J.attendre(function () { return __ruche.etat().e.etape === 'semer'; }, null, ou + ' : le semis'); await J.consigne('#mTexte', ou, .1); await SORTES.planter(J, m, ou); },
  roles: async function (J, m, ou) {
    await faute(J, { role: m.demandes[0].role === 'reine' ? 'ouvriere' : 'reine' }, ou, /Ça, c’est/); for (var d of m.demandes) { await J.attendre(function (t) { return document.getElementById('mTexte').textContent.replace(/\s/g, '') === t; }, d.texte.replace(/\s/g, ''), ou + ' : ' + d.role); await J.controle(ou + ' ' + d.role); await avance(J, { role: d.role }, ou); }
  },
  remplir: async function (J, m, ou) { await faute(J, { cel: ['miel', 'ferme'], dc: 5, dr: 3 }, ou, /vide/); for (var i = 0; i < m.n; i++) await avance(J, { cel: ['vide'], dc: 3, dr: 1 }, ou); },
  nourrir: async function (J, m, ou) { await faute(J, { cel: ['couvain'], dc: 3, dr: 1 }, ou, /larve/); for (var i = 0; i < m.n; i++) await avance(J, { cel: ['larve'], dc: 3, dr: 1 }, ou); },
  cotes: async function (J, m, ou) { for (var i = 0; i < 6; i++) { await avance(J, { cote: i }, ou); if (i === 2) await faute(J, { cote: 1 }, ou, /déjà compté/); } await quiz(J, m.quiz, ou); },
  cycle: async function (J, m, ou) { await faute(J, { cel: ['nymphe'], dc: 3, dr: 0 }, ou, /premier/); for (var i = 0; i < 4; i++) { await avance(J, { cel: [m.etapes[i].etat], dc: 3, dr: 0 }, ou); if (i === 0) await faute(J, { cel: ['naissance'], dc: 3, dr: 0 }, ou, /juste après/); } },
  miel: async function (J, m, ou) {
    await faute(J, { cel: ['ferme', 'miel'], dc: 4, dr: 2 }, ou, /nectar/); for (var i = 0; i < 3; i++) await toucher(J, { cel: ['nectar'], dc: 2, dr: 0 }, function (n) { return __ruche.etat().e.cels.filter(function (c) { return c.lance; }).length > n; }, i, ou);
    await J.attendre(function (t) { return __ruche.etat().e.etape === 'fermer' && document.getElementById('mTexte').textContent.replace(/\s/g, '') === t; }, m.texteFermer.replace(/\s/g, ''), ou + ' : le miel prêt'); await J.controle(ou + ' fermer');
    for (i = 0; i < 3; i++) await toucher(J, { cel: ['nectar', 'miel'], dc: 2, dr: 0, lancees: 1 }, function (n) { return __ruche.etat().e.n2 > n; }, i, ou); await quiz(J, m.quiz, ou);
  },
  danse: async function (J, m, ou) {
    for (var k = 0; k < m.manches.length; k++) {
      await J.attendre(function (k) { return !document.getElementById('dChoix').hidden && !__ruche.etat().bloque && __ruche.etat().e.k === k; }, k, ou + ' : la danse ' + (k + 1)); await J.pause(400); await J.controle(ou + ' danse ' + (k + 1));
      for (var a of [0, 90, 180, 270]) if (a !== m.manches[k].angle) { await J.marque(); await J.touche('#dBoutons button[data-angle="' + a + '"]'); await J.consigne('#aide', ou + ', aide'); J.fautes++; } await J.controle(ou + ' danse ' + (k + 1) + ' aide');
      await J.touche('#dBoutons button[data-angle="' + m.manches[k].angle + '"]'); await J.attendre(plus, k, ou + ' : la danse comprise');
    }
  }
};
async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + age + '"]'); await J.attendre(function () { return __ruche.etat().ecran === 'rayon'; }, null, 'le rayon'); await J.consigne('#rTexte', 'le rayon'); }
async function mission(J, k) { await J.marque(); await J.touche('.alv[aria-label^="Mission ' + (k + 1) + ' "]'); await J.attendre(function (k) { var e = __ruche.etat(); return e.ecran === 'jeu' && e.iMission === k; }, k, 'mission ' + (k + 1)); }
async function partie(J, age) {
  D = D || await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '../donnees.js')).toString('base64')); var L = D.MISSIONS[age], N = L.length;
  await J.controle('accueil'); await choisir(J, age); await J.controle('rayon'); J.verifie(await J.eval(function () { return document.querySelectorAll('.alv.fermee').length; }) === N - 1, 'au début, seule la première mission doit être ouverte'); await J.marque(); await J.touche('.alv.fermee'); await J.consigne('#rTexte', 'mission fermée'); await mission(J, 0);
  for (var k = 0; k < N; k++) {
    var m = L[k], ou = 'm' + (k + 1) + ' ' + m.id; await J.attendre(function (id) { var e = __ruche.etat(); return e.ecran === 'jeu' && e.id === id && document.getElementById('mTexte').textContent; }, m.id, ou);
    if (k === 2) { await J.recharger(); await choisir(J, age); await mission(J, 2); }
    await J.consigne('#mTexte', ou, /proteger/.test(ou) ? .1 : .4); await J.pause(700); await J.controle(ou); if (!k) await J.reecoute('#redire'); if (m.type !== 'proteger') { await J.marque(); await J.touche('#bAide'); await J.consigne('#aide', ou + ', aide demandée'); await J.controle(ou + ' aide demandée'); }
    await J.marque(); await SORTES[m.type](J, m, ou); await J.attendre(function () { return !document.getElementById('bravo').hidden; }, null, ou + ' : la réussite'); J.defis++;
    var t = await J.consigne('#bFait', ou + ', à retenir', .7); J.verifie(t.replace(/\s/g, '') === m.fait.replace(/\s/g, ''), ou + ' : autre fait affiché'); await J.pause(400); await J.controle(ou + ' réussite'); J.verifie(await J.voit('#bPaquet'), 'pas de paquet de cartes');
    if (age === 4 && !k) await J.reecoute('#bRedire', 'fenêtre de réussite'); await J.marque(); await J.touche('#bSuite');
    if (k === 4) {
      await J.attendre(function () { return __ruche.etat().ecran === 'jeu' && __ruche.etat().iMission === 5; }, null, 'mission 6'); await J.touche('#maison'); await J.touche('#rAge'); await choisir(J, 11 - age); J.verifie(await J.eval(function () { return document.querySelectorAll('.alv.faite').length; }) === 0, 'les missions d’un âge passent à l’autre');
      await mission(J, 0); await J.pause(1000); await J.touche('#maison'); await J.touche('#rAge'); await choisir(J, age); await mission(J, 5);
    }
  }
  await J.attendre(function () { return __ruche.etat().ecran === 'final'; }, null, 'la fin'); await J.consigne('#fTexte', 'fin'); await J.controle('fin'); await J.recharger(); await choisir(J, age); J.verifie(await J.eval(function () { return document.querySelectorAll('.alv.faite').length; }) === N, 'des missions réussies ne sont pas gardées'); await J.controle('rayon plein'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-abeilles', en3d: true, vitesse: 5, pret: function () { return window.__ruche && /accueil|rayon/.test(__ruche.etat().ecran); }, partie: partie });
