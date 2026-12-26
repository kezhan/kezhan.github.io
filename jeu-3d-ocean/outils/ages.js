// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers du carnet ; à 9 et 12 ans, les deux premières missions en vrai
// (on photographie, on calcule une profondeur, on y pilote). Les dix missions : outils/jouer9.js.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-ocean'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { return __plongee.etat(); }); };
async function va(J, x, y, tol) {
  for (var i = 0; i < 300; i++) {
    var r = await J.eval(function (a) { var m = __plongee.monde, s = m.sub, dx = a.x - s.x, dy = a.y - s.y, d = Math.hypot(dx, dy); if (__plongee.etat().bloque) return { bloque: 1 }; if (d < a.tol) return s.vitesse < .8 ? { fini: 1 } : {}; var t = document.querySelector('#toile'), a0 = Math.atan2(dy, dx);
      for (var da of [0, .35, -.35, .7, -.7]) for (var f of a.i % 3 ? [1, .6, .35, .2] : [.5, .3, .2]) { var pas = Math.min(da ? Math.max(d, 4) : d, 13 * f), c = m.ecran({ x: s.x + Math.cos(a0 + da) * pas, y: s.y + Math.sin(a0 + da) * pas, z: 0 }); if (c.x > 6 && c.y > 6 && c.x < innerWidth - 6 && c.y < innerHeight - 6 && document.elementFromPoint(c.x, c.y) === t && !m.viser(c.x, c.y).animal) return { x: c.x, y: c.y }; } return {}; }, { x: x, y: y, tol: tol, i: i });
    if (r.fini) return true; if (r.bloque) { await J.pause(500); if (await J.eval(function () { return !document.getElementById('photo').hidden; })) { await J.clic('#pSuite'); continue; } if (await J.eval(function () { return !document.getElementById('carnet').hidden; })) { await J.clic('#cFermer'); continue; } return false; }
    if (r.x) await J.page.touchscreen.tap(r.x, r.y); await J.pause(260);
  } return false;
}
module.exports = {
  pret: function () { return !!window.__plongee && __plongee.etat().ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9, avant, n;
    var lancee = function (a) { return J.attendre(function (a) { var e = __plongee.etat(); return e.ecran === 'jeu' && e.age === a && !!document.getElementById('mTexte').textContent && !e.bloque; }, a, 'la série ' + a, 60000); };
    await J.pause(700); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.attendre(function () { return __plongee.etat().ecran === 'jeu'; }, null, 'la plongée', 90000); n = (await etat(J)).age; J.verifie(n === voulu, 'série ' + n + ' (attendue ' + voulu + ')'); J.note('série ' + n); await lancee(n); await J.pause(1200); await J.controle('mission 1');
    await J.clic('#bCarnet'); await J.pause(400); await J.controle('carnet'); var p = await J.eval(function () { return ['.plusFacile', '.plusDifficile'].map(function (s) { return !document.querySelector('#carnet ' + s).hidden; }).join(); }); J.verifie(p === (voulu !== 4) + ',' + (voulu !== 9), 'paliers : ' + p);
    if (voulu !== 9) { await J.clic('#cFermer'); return; }
    await J.clic('#carnet .plusFacile'); await lancee(7); await J.pause(900); await J.clic('#bCarnet'); await J.clic('#carnet .plusDifficile'); await lancee(9); await J.pause(900);
    for (var i = 0; i < 120 && (await etat(J)).iMission === 0; i++) {
      var a = await J.eval(function () { var w = __plongee.monde, a = w.animaux.find(function (b) { return b.id === 'dauphin'; }), c = w.ecran(a.pos); return { x: a.pos.x, y: a.pos.y, cx: c.x, cy: c.y, vise: a.vu && document.elementFromPoint(c.x, c.y) === document.querySelector('#toile') && w.viser(c.x, c.y).animal === a, photo: !document.getElementById('photo').hidden }; });
      if (a.photo) { await J.controle('photo'); await J.clic('#pSuite'); } else if (a.vise) { await J.page.touchscreen.tap(a.cx, a.cy); await J.pause(900); } else { await va(J, a.x, a.y - 1, 9); await J.pause(250); }
    }
    await lancee(9); J.verifie((await etat(J)).iMission === 1, 'le dauphin est trouvé'); await J.pause(700); await J.controle('calcul'); avant = await avis(J); J.verifie(avant > 0, 'la première mission compte pour le niveau');
    await J.clic('#ici'); await J.pause(300); await J.controle('erreur'); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau');
    J.verifie(await va(J, 24, -14 - 31 * 60 / 170, .6), 'on arrive à 90 mètres'); await J.clic('#ici'); await J.pause(400); await J.controle('réussi'); await J.clic('#suivante'); await J.attendre(function () { return __plongee.etat().iMission === 2; }, null, 'la mission 3', 30000);
    J.verifie(await J.eval(function () { var g = JSON.parse(localStorage.getItem('jeu-3d-ocean')); return g.finies[9] === 2 && g.partie[9] === 2; }), 'la partie est gardée');
  }
};
