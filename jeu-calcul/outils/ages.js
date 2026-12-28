// Les cinq âges d'essai pour outils-jeux/ages.js : l'œuf, la carte, une mission entière, puis (à 9 ans) chaque grande île, de tête et avec une erreur.
'use strict';
async function defis(J, faute) {      // joue la mission en cours jusqu'à la fin ; faute : se tromper une fois au clavier
  var n = 0, vu = {}, e, k, v;
  for (;;) {
    await J.attendre(function () { var e = Dragons.etat(); return e.ecran === 'fin' || e.attend || (e.pas && !e.verrou); }, null, 'le défi avance'); e = await J.eval(function () { return Dragons.etat(); });
    if (e.ecran === 'fin') return n;
    if (e.attend) { if (!vu.bon) { vu.bon = 1; await J.controle('réussi'); } await J.eval(function () { var b = document.getElementById('suite'); if (b) b.click(); }); await J.attendre(function (i) { var x = Dragons.etat(); return x.ecran === 'fin' || x.i > i; }, e.i, 'défi suivant'); n++; continue; }
    if (!vu[e.pas.t + e.secours]) { vu[e.pas.t + e.secours] = 1; await J.pause(500); await J.controle('defi ' + e.pas.t + (e.secours ? ' secours' : '')); }
    await J.pause(400);
    if (e.pas.t === 'clavier') { v = e.pas.bon; if (faute && !e.secours) { v = v > 1 ? v - 1 : 2; faute = false; vu.clavierfalse = 1; } for (k of String(v)) await J.clic('#clavier [data-t="' + k + '"]'); await J.clic('#clavier [data-t="ok"]'); }
    else if (e.pas.t === 'choix') { if (J.age === 3) J.verifie(await J.page.locator('#reponse .carte').count() === 2, 'à 3 ans, deux cartes'); await J.clic('#reponse .carte[data-v="' + e.pas.bon + '"]'); }
    else if (e.pas.t === 'pierre') await J.clic('.pierre[data-n="' + e.pas.bon + '"]');
    else if (e.pas.t === 'touche') await J.clic('.zone[data-z="' + e.pas.bon + '"]');
    else if (e.pas.t === 'mets') {
      for (k = 0; k < 40; k++) { var s = await J.eval(function () { return Dragons.etat(); }); if (s.ip !== e.ip || s.verrou || s.attend) break; var vers = e.pas.vers.filter(function (z) { return s.z[z] < e.pas.but[z]; })[0]; if (!vers) break; var de = e.pas.de.filter(function (z) { return s.z[z] > 0; })[0]; await J.clic(e.pas.vers.length > 1 ? '.zone[data-z="' + vers + '"]' : '.zone[data-z="' + de + '"] .jeton.' + e.pas.quoi); await J.pause(300); }
      if (e.pas.bouton) await J.clic('#pret');
    } else throw new Error('étape non prévue : ' + e.pas.t);
    await J.attendre(function (a) { var x = Dragons.etat(); return x.ecran === 'fin' || x.attend || (!x.verrou && (x.ip !== a.ip || x.i !== a.i || x.secours !== a.secours)); }, e, 'étape validée');
  }
}
module.exports = {
  pret: function () { return !!window.Dragons && !!document.querySelector('.age'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '.age[data-age="4"]' : '.age[data-age="7"]'); await J.clic('.couve'); await J.page.waitForSelector('#versCarte1', { state: 'visible' }); await J.pause(400); await J.clic('#versCarte1'); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { return { i: +document.querySelector('.tuile.prochaine').dataset.i, n: document.querySelectorAll('.tuile').length, ouvertes: document.querySelectorAll('.tuile:not(:disabled)').length, iles: !document.getElementById('versIles').hidden }; });
    J.note('départ à l’île ' + (c.i + 1) + ', ' + c.n + ' montrées'); J.verifie(c.i === { 3: 0, 5: 2, 7: 0, 9: 9, 12: 19 }[age] && c.iles === age >= 9 && c.ouvertes === c.n && c.n === (age <= 5 ? 10 : age === 12 ? 10 : 11), age + ' ans : carte ' + JSON.stringify(c));
    if (c.iles) { await J.clic('#versIles'); await J.pause(500); await J.controle('autres îles'); await J.clic('#versIles'); }
    await J.clic('.tuile.prochaine'); var n = await defis(J, age > 5); J.note(n + ' défis'); if (age === 3) J.verifie(n === 3, 'à 3 ans, trois défis'); await J.pause(800); await J.controle('fin'); J.verifie(await J.eval(function (a) { return Joueurs.force(Joueurs.actif(), 'jeu-calcul') > a - 0.1; }, age), 'le cran suit les réussites');
    if (age !== 9 && age !== 5) return;
    if (age === 5) { await J.clic('#encore'); await defis(J, false); return; }
    // les grandes îles s'ouvrent toutes : une mission de chacune, avec le secours au premier défi et une erreur
    await J.eval(function () { var m = JSON.parse(localStorage.getItem('course-dragons-1')); Defis[7].forEach(function (x) { m[7].faits[x.id] = 1; }); localStorage.setItem('course-dragons-1', JSON.stringify(m)); }); await J.page.reload(); await J.clic('.age[data-age="7"]'); await J.pause(500);
    var ids = J.taille[0] === 390 ? [11, 12, 13, 20] : J.taille[0] === 844 ? [14, 15, 16] : [17, 18, 19]; for (var i of ids) { if (!await J.page.locator('.tuile[data-i="' + i + '"]').count()) await J.clic('#versIles'); await J.clic('.tuile[data-i="' + i + '"]'); await J.pause(500); await J.controle('ile ' + (i + 1)); J.note(await defis(J, i === 20 || i % 2) + ' défis sur l’île ' + (i + 1)); await J.pause(400); await J.clic('#versCarte2'); await J.pause(300); }
  }
};
