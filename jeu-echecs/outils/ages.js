// Les cinq âges d'essai pour outils-jeux/ages.js : le royaume et le défi proposés ; à 9 et 12 ans, le défi proposé est joué jusqu'au bout, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-echecs'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.pas.prochain'); return { serie: +document.body.dataset.age, i: p.length === 1 ? +p[0].dataset.defi : -1, ferme: p.length === 1 && p[0].disabled, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
async function jouer(J, de, a) {      // comme un doigt : la pièce, puis la case
  await J.eval(function (c) { var s = RoyaumeEchecs.etat().s.w, p = document.getElementById('plateau'), b = p.getBoundingClientRect(); c.forEach(function (i) { var o = { bubbles: true, cancelable: true, pointerId: 1, isPrimary: true, button: 0, clientX: b.left + (i % s + 0.5) * b.width / s, clientY: b.top + (Math.floor(i / s) + 0.5) * b.height / s }; ['pointerdown', 'pointerup'].forEach(function (t) { (document.elementFromPoint(o.clientX, o.clientY) || p).dispatchEvent(new PointerEvent(t, o)); }); }); }, [de, a]);
}
module.exports = {
  pret: function () { return !!window.RoyaumeEchecs && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.pause(400); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(600); await J.controle('chemin');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : royaume ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0 && !c.ferme, 'un défi et un seul est proposé'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('royaume ' + c.serie + ', défi ' + (c.i + 1));
    if (voulu === 9) { await J.clic('#plusFacile'); await J.pause(600); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('royaume 7'); await J.clic('#plusDifficile'); await J.pause(600); J.verifie((await carte(J)).serie === 9, 'on remonte'); }
    await J.eval(function () { document.querySelector('.pas.prochain').click(); }); await J.pause(700); await J.controle('premier plateau');
    if (voulu !== 9) return;
    var avant = await avis(J), x, faute = false, manches = await J.eval(function () { return RoyaumeEchecs.etat().manches.length; }), tours = 0;
    for (;;) {
      await J.attendre(function () { var j = RoyaumeEchecs.etat(); return !document.getElementById('voile').hidden || !j.bloque; }, null, 'le plateau prêt', 20000);
      x = await J.eval(function () { var j = RoyaumeEchecs.etat(), l, g = j.defi.type === 'mat2' && j.m.temps ? 'mat' : j.defi.type; if (!document.getElementById('voile').hidden) return { fini: true }; if (!/^(special|tactique|mat|mat2)$/.test(j.defi.type)) return { autre: true }; l = Echecs.coups(j.s); function t(ok) { var m = l.filter(function (c) { return Defis.juger(g, j.s, c, j.m).ok === ok; })[0]; return [m.de, m.a]; } return { bon: t(true), faux: t(false) }; });
      if (x.fini) break; if (x.autre || ++tours > 20) { J.verifie(!!x.autre, 'le défi ne finit pas'); return; }
      if (!faute) { faute = true; await jouer(J, x.faux[0], x.faux[1]); await J.pause(500); J.verifie(await J.eval(function () { return document.getElementById('bulle').className === 'alerte'; }), 'une erreur est expliquée'); await J.controle('aide'); }
      else { await jouer(J, x.bon[0], x.bon[1]); } await J.pause(300);
    }
    await J.pause(500); await J.controle('réussi'); var n = await avis(J) - avant; J.verifie(n === manches, n + ' avis au moteur pour ' + manches + ' manches');
  }
};
