// Les cinq âges d'essai pour outils-jeux/ages.js : la carte ouverte pour le joueur, puis des missions programmées bloc après bloc, au doigt.
'use strict';
var R = require('../niveaux.js');
async function tape(J, sel, fois) { for (var i = 0; i < (fois || 1); i++) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); } }
function existe(J, sel) { return J.page.locator(sel).count(); }
async function auBout(J, suite) {               // remettre le curseur à la fin d'une suite, par sa case « + »
  var s = await existe(J, suite + ' > .fin') ? suite + ' > .fin' : null;
  if (s) await tape(J, s); else if (!await existe(J, suite + ' > .curseur')) await J.eval(function (q) { var e = document.querySelector(q), r = e.getBoundingClientRect(); e.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, clientX: r.right - 3, clientY: r.bottom - 3, pointerId: 7 })); }, suite);
}
async function poser(J, seq, suite) {
  for (var k = 0; k < seq.length; k++) {
    var n = seq[k]; await tape(J, '#palette .bloc[data-t="' + n.t + '"]');
    if (!n.c) continue;
    var id = await J.eval(function () { return Math.max.apply(null, [].map.call(document.querySelectorAll('#feuille [data-id]'), function (e) { return +e.dataset.id; })); }), moi = '#feuille [data-id="' + id + '"]';
    if (n.t === 'R' && n.n > 2) await tape(J, moi + ' > .tete .pm[data-d="1"]', n.n - 2);
    await poser(J, n.c, moi + ' > .suite'); if (k < seq.length - 1) await auBout(J, suite);
  }
}
async function vider(J) {
  for (var garde = 0; garde < 30; garde++) {
    var q = await J.eval(function () { var e = document.querySelector('#prog > [data-id], #fn > [data-id]'); return e ? { id: e.dataset.id, b: e.classList.contains('boite') } : null; }); if (!q) return;
    await tape(J, '#feuille [data-id="' + q.id + '"]' + (q.b ? ' > .tete .ote' : ''));
  }
}
async function course(J, quoi) {
  await J.pause(500); await tape(J, '#partir');
  await J.attendre(function () { return !document.querySelector('#bravo').hidden || !document.body.dataset.marche && document.querySelector('#consigne').classList.contains('alerte'); }, null, quoi, 40000); await J.pause(400);
}
function niv(J) { return J.eval(function () { var n = Robot.courant; return { sol: n.sol, fn: n.fn || '', bogue: n.bogue || '', cmd: n.cmd, titre: n.titre }; }); }
async function mission(J, i, dur) {
  await J.pause(600); var n = await niv(J), nom = 'm' + (i + 1);
  J.verifie(parseInt(await J.page.textContent('#num'), 10) === i + 1, 'mission ' + (i + 1) + ' ouverte'); await J.controle(nom + ' debut');
  if (dur) {                                    // un premier essai faux (le programme à bogue, ou un pas seul), et l'indice
    if (!n.bogue) await tape(J, '#palette .bloc[data-t="A"]');
    await course(J, 'l’essai faux de la mission ' + (i + 1)); await J.controle(nom + ' faux'); await tape(J, '#indice'); await J.pause(400); await J.controle(nom + ' indice');
  }
  await vider(J); await auBout(J, '#prog'); await poser(J, R.analyser(n.sol), '#prog'); if (n.fn) { await auBout(J, '#fn'); await poser(J, R.analyser(n.fn), '#fn'); }
  await J.controle(nom + ' programme'); await course(J, 'la fin de la mission ' + (i + 1));
  J.verifie(await J.eval(function () { return !document.querySelector('#bravo').hidden && document.querySelectorAll('#bravo .etoiles .on').length === 3; }), 'mission ' + (i + 1) + ' « ' + n.titre + ' » gagnée avec trois étoiles'); await J.pause(700); await J.controle(nom + ' bravo');
}
module.exports = {
  pret: function () { return !!window.Robot && !!document.querySelector('#scene') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic('.age[data-age="' + (age <= 5 ? 4 : 7) + '"]'); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { var l = document.querySelectorAll('#balises button'); return { ici: parseInt(document.querySelector('#balises .ouvert:not(.calme)').textContent, 10), vus: l.length, ouverts: document.querySelectorAll('#balises button:not([disabled])').length, autre: !document.querySelector('#autrePage').hidden }; }), i, l;
    J.note('mission proposée ' + c.ici + ', ' + c.ouverts + ' ouvertes sur ' + c.vus);
    J.verifie(c.ici === { 3: 1, 5: 5, 7: 1, 9: 10, 12: 15 }[age] && c.vus === (age === 12 ? 10 : 12) && c.autre === age >= 9, age + ' ans : ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(600); await J.controle('autre page'); await J.clic('#autrePage'); await J.pause(600); }
    l = { 3: [0, 1], 5: [4], 7: [0], 9: [9, 12, 13], 12: [14, 15, 16, 17, 18, 19, 20, 21] }[age];
    if (process.env.MISSIONS) l = l.filter(function (i) { return process.env.MISSIONS.split(',').indexOf(String(i + 1)) >= 0; });      // pour partager l'essai : MISSIONS=15,16
    for (i of l) {
      if (age >= 9) {                           // on ouvre la mission voulue comme si les précédentes étaient faites (à 12 ans, seulement depuis la 15e : la suite doit s'ouvrir quand même)
        await J.eval(function (i) { var m = { 4: [], 7: [], muet: false }, k; for (k = 0; k < i; k++) m[7].push(i >= 14 && k < 14 ? 0 : 3); localStorage.setItem('robot-progres', JSON.stringify(m)); history.replaceState(null, ''); }, i);
        await J.page.reload(); await J.page.waitForSelector('.age[data-age="7"]'); await J.pause(500); await J.clic('.age[data-age="7"]'); await J.pause(600);
        if (await J.eval(function (i) { return document.querySelector('#autrePage').textContent !== (i >= 12 ? 'Premières missions' : 'Grandes missions'); }, i)) await J.clic('#autrePage');
      }
      await tape(J, '#balises button[aria-label^="Mission ' + (i + 1) + '"]'); await mission(J, i, age >= 9);
      if (i === 21) { await J.pause(500); await tape(J, '#suivant'); await J.pause(900); await J.controle('final'); J.verifie(await J.eval(function () { return document.body.dataset.ecran === 'final' && /labyrinthe/.test(document.querySelector('#finalTexte').textContent); }), 'la fête des grandes missions'); }
      else { await J.pause(400); await J.eval(function () { document.querySelector('#maison').click(); }); await J.pause(500); }
    }
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
