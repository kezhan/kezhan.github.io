// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre le plan du jardin, puis des parterres joués en entier (aide et faute comprises dès 9 ans).
'use strict';
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); }
function etat(J) { return J.eval(function () { var e = Jardin.etat; return { p: e.mod && e.mod.p, type: document.body.dataset.type, manche: e.manche, fini: e.fini, ecran: document.body.dataset.ecran }; }); }
async function chiffres(J, n) { for (var c of String(n)) await tape(J, '.touche[data-k="' + c + '"]'); await tape(J, '.touche[data-k="ok"]'); }
async function marques(J, sol, n) { for (var a = 0; a < n; a++) for (var k = 0; k < 2; k++) await tape(J, '.marque[data-a="' + a + '"][data-h="' + sol(a) + '"]'); }
async function juste(J, e, nom) {
  var p = e.p, i, r, c, k;
  if (e.type === 'grille') for (r = 0; r < p.spec.n; r++) for (c = 0; c < p.spec.n; c++) { if (!p.grille[r][c]) { if (!await J.page.locator('.piece.choisi[data-v="' + p.sol[r][c] + '"]').count()) await tape(J, '.piece[data-v="' + p.sol[r][c] + '"]'); await tape(J, '.case[data-r="' + r + '"][data-c="' + c + '"]'); } }
  if (e.type === 'tableau') for (var t of p.trous) { i = p.plateau.findIndex(function (x) { return x.f === p.formes[t.r] && x.c === p.couleurs[t.c]; }); await tape(J, '.piece[data-i="' + i + '"]'); await tape(J, '.case[data-r="' + t.r + '"][data-c="' + t.c + '"]'); }
  if (e.type === 'laby') for (k = 0; k < 99; k++) {
    c = await J.eval(function () { var m = Jardin.etat.mod, s = m.etat(), sol = Logique.laby.resoudre(m.p, s.pos, s.poche); return Jardin.etat.fini || !sol || sol.chemin.length < 2 ? null : sol.chemin; }); if (!c) break;
    await tape(J, '.pas[data-i="' + c[1] + '"]'); await J.attendre(function (v) { return Jardin.etat.fini || Jardin.etat.mod.etat().pos === v; }, c[1], 'un pas');
  }
  if (e.type === 'maisons') for (i = 0; i < p.n; i++) { await tape(J, '.piece[data-a="' + i + '"]'); await tape(J, '.logis[data-h="' + p.sol[i] + '"]'); }
  if (e.type === 'deduction') await marques(J, function (a) { return p.sol[a]; }, p.n);
  if (e.type === 'formes' || e.type === 'matrice') await tape(J, '.piece[data-i="' + p.reponse + '"]');
  if (e.type === 'nombres') await chiffres(J, p.termes[p.trou]);
  if (e.type === 'pesees') for (i of p.reponse.split(',')) await tape(J, '.piece[data-i="' + i + '"]');
  if (e.type === 'balance') {
    for (k = 0; k < p.pesees; k++) {                 // trois tas presque égaux parmi les suspectes, à chaque pesée
      await J.attendre(function () { return !document.querySelector('.peser').disabled; }, null, 'la balance prête', 8000);
      for (i = 0; i < 6; i++) { await tape(J, '.plateauCible.g'); await tape(J, '.plateauCible.d'); }
      var s = await J.eval(function () { return Jardin.etat.mod.suspects(); }), n = Math.ceil(s.length / 3);
      if (s.length === 1) { s = [s[0], (s[0] + 1) % p.n]; n = 1; }
      for (i = 0; i < n; i++) { await tape(J, '.piece.pomme[data-i="' + s[i] + '"]'); await tape(J, '.plateauCible.g'); await tape(J, '.piece.pomme[data-i="' + s[n + i] + '"]'); await tape(J, '.plateauCible.d'); }
      await J.controle(nom + ' pesee' + (k + 1)); await tape(J, '.peser');
    }
    await J.attendre(function (n) { return document.querySelectorAll('.piece.pomme:not(:disabled)').length === n && document.querySelector('.peser').disabled; }, p.n, 'le moment de montrer la pomme', 8000);
    s = await J.eval(function () { return Jardin.etat.mod.suspects(); }); J.verifie(s.length === 1, p.n + ' pommes : une seule suspecte après ' + p.pesees + ' pesées'); await J.pause(150); await tape(J, '.piece.pomme[data-i="' + s[0] + '"]');
  }
}
async function faute(J, e) {                         // une réponse fausse, là où une seule erreur suffit pour l'explication
  var p = e.p;
  if (e.type === 'deduction') await marques(J, function (a) { return (p.sol[a] + 1) % p.n; }, p.n);
  else if (e.type === 'formes' || e.type === 'matrice') await tape(J, '.piece[data-i="' + (p.reponse + 1) % p.choix.length + '"]');
  else if (e.type === 'nombres') await chiffres(J, p.termes[p.trou] + 1);
  else if (e.type === 'pesees') for (var i of p.reponse.split(',').reverse()) await tape(J, '.piece[data-i="' + i + '"]');
  else return false;
  return true;
}
async function parterre(J, i, dur) {
  await J.eval(function (i) { Jardin.lancer(i); }, i); await J.pause(700);
  for (var tour = 0, e, nom; tour < 9; tour++) {
    e = await etat(J); nom = 'p' + (i + 1) + '_' + e.type + (tour || ''); await J.controle(nom);
    if (tour === 0) { await tape(J, '#indice'); await J.pause(350); await J.controle(nom + ' indice'); }
    if (tour === 0 && dur && await faute(J, e)) {
      await J.attendre(function () { return !document.querySelector('#ok').hidden || Jardin.etat.erreurs > 0; }, null, 'l’explication', 6000); await J.pause(700); await J.controle(nom + ' faute'); await J.pause(1100);
      await tape(J, '#ok'); await J.pause(900); continue;
    }
    await juste(J, e, nom);
    await J.attendre(function (m) { return document.body.dataset.ecran === 'bravo' || Jardin.etat.manche > m && !Jardin.etat.fini; }, e.manche, 'bonne réponse acceptée (' + nom + ')', 9000); await J.pause(500);
    if ((await etat(J)).ecran === 'bravo') return;
  }
  throw new Error('parterre ' + (i + 1) + ' sans fin');
}
module.exports = {
  pret: function () { return !!window.Jardin && !!document.querySelector('#portrait7 svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic('.age[data-age="' + (age <= 5 ? 4 : 7) + '"]'); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { return { i: +document.querySelector('.plant.ici').dataset.i, n: Jardin.liste().length, vus: document.querySelectorAll('.plant').length, autre: !document.querySelector('#autrePage').hidden }; }), i;
    J.note('départ au parterre ' + (c.i + 1) + ' sur ' + c.n);
    J.verifie(c.i === { 3: 0, 5: 3, 7: 0, 9: 13, 12: 21 }[age] && c.n === (age <= 5 ? 12 : age < 9 ? 14 : 24) && c.vus === (age <= 5 ? 12 : age === 12 ? 10 : 14) && c.autre === age >= 9, age + ' ans : plan ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(500); await J.controle('autre page'); await J.clic('#autrePage'); await J.pause(500); }
    await tape(J, '.plant.ici'); await J.pause(500);
    for (i of { 3: [0, 1, 2, 3], 5: [3], 7: [6], 9: [14, 15, 16, 17, 18], 12: [19, 20, 21, 22, 23] }[age]) await parterre(J, i, age >= 9);
    // l'énigme finie reste en décor derrière le carton de fête (le robot du jeu contrôle cet écran) : ici, on contrôle le plan fleuri
    await J.pause(900); await tape(J, '#versCarte'); await J.pause(600); await J.controle('plan fleuri');
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
