// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre l'atelier, les premiers défis des petits, puis (dès 9 ans) chaque grand établi, avec des erreurs.
'use strict';
async function zone(J, id) {
  var p = await J.eval(function (id) { var e = document.querySelector('#sv [data-id="' + id + '"] .zone'); if (!e) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, id);
  if (!p) throw new Error('introuvable : ' + id); await J.page.touchscreen.tap(p.x, p.y); await J.pause(120);
}
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); }
async function pave(J, rep) { for (var c = 0; c < rep.length; c++) { if (rep.length > 1) await tape(J, '.champ[data-v="' + c + '"]'); for (var t of String(rep[c])) await tape(J, '.pave [data-a="chiffre"][data-v="' + t + '"]'); } await J.controle((await defi(J)).d.act + ' tape'); await tape(J, '.pave [data-a="ok"]'); }
async function defi(J) { return J.eval(function () { var e = Mesures.encours; return { d: e.d, sol: Mesures.resoudre(e.d) }; }); }
async function pret(J, k) { await J.attendre(function (k) { return document.body.dataset.ecran === 'jeu' && Mesures.encours.d.k === k && !Mesures.jeu.bloque; }, k, 'défi ' + (k + 1), 20000); await J.pause(500); }
async function faire(J, x) {
  var d = x.d, i;
  if (d.type === 'touche') await zone(J, 'o' + x.sol.choix);
  else if (d.type === 'circuit') await zone(J, 'o' + x.sol.choix);
  else if (d.type === 'cubes') { for (i = 0; i < d.n; i++) await zone(J, 'tas'); await tape(J, '.nombres [data-v="' + d.n + '"]'); }
  else if (d.type === 'compare') await tape(J, '.choix[data-v="' + x.sol.choix + '"]');
  else await pave(J, x.sol.rep);
}
async function etabli(J, n, faute) {
  for (var k = 0, x; k < n; k++) {
    await pret(J, k); x = await defi(J); await J.controle(x.d.act + (k + 1));
    if (faute && k % 2 === 0) {
      if (x.d.type === 'compare') await tape(J, '.choix[data-v="' + (x.d.rep === '=' ? '<' : '=') + '"]'); else await pave(J, x.sol.rep.map(function (v) { return v + 1; }));
      await J.attendre(function () { return document.querySelector('#texte').className === 'aide'; }, null, 'une aide'); await J.controle(x.d.act + (k + 1) + ' aide');
      if (x.sol.rep) for (var c = 0; c < x.sol.rep.length; c++) { await tape(J, '.champ[data-v="' + c + '"]'); for (var z = 0; z < String(x.sol.rep[c] + 1).length; z++) await tape(J, '.pave [data-a="efface"]'); }
    }
    await faire(J, x); await J.attendre(function () { return document.querySelector('#texte').className === 'oui' || document.body.dataset.ecran === 'fete'; }, null, 'bonne réponse acceptée (' + x.d.act + ' ' + (k + 1) + ')'); if (faute) await J.controle(x.d.act + (k + 1) + ' juste');
  }
  await J.attendre(function () { return document.body.dataset.ecran === 'fete'; }, null, 'la fête', 20000); await J.pause(700);
}
module.exports = {
  pret: function () { return !!window.Mesures && !!Mesures.essai && !!document.querySelector('.porte .dessin svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '#age4' : '#age7'); await J.pause(600); await J.controle('carte');
    var c = await J.eval(function () { return { i: +document.querySelector('.etabli.prochain').dataset.i, n: Mesures.essai.liste().length, vus: document.querySelectorAll('.etabli').length, autre: !document.querySelector('#autrePage').hidden }; }), i;
    J.note('départ à l’établi ' + (c.i + 1) + ' sur ' + c.n); J.verifie(c.i === { 3: 0, 5: 2, 7: 0, 9: 8, 12: 15 }[age] && c.n === (age <= 5 ? 6 : age < 9 ? 9 : 18) && c.vus === (age <= 5 ? 6 : 9) && c.autre === age >= 9, age + ' ans : atelier ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(400); await J.controle('autre page'); await J.clic('#autrePage'); await J.pause(300); }
    await J.page.locator('.etabli.prochain').tap({ force: true }); await J.pause(500); await J.controle('premier');
    J.verifie(await J.eval(function () { return Mesures.jeu.defis.length; }) === (age === 3 ? 3 : 5), 'nombre de défis');
    for (i of age === 3 ? [0, 1, 2] : age === 5 ? [2] : age === 7 ? [6] : age === 9 ? [9, 10, 11, 12, 13] : [14, 15, 16, 17]) { await J.eval(function (i) { Mesures.essai.lancer(i); }, i); await etabli(J, age === 3 ? 3 : 5, age >= 9); if (i === 17 || i === 0) await J.controle('fete'); }
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
