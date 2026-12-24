// Les cinq âges d'essai pour outils-jeux/ages.js : le chemin ouvert pour le joueur, puis des défis joués au doigt, une erreur voulue par manche.
'use strict';
var D = require('../grands.js');
function etat(J) {
  return J.eval(function () {
    var R = window.RoyaumeEchecs, e = R.etat(), D = window.Defis, C = window.Calcul, E = window.Echecs, r = { ecran: document.body.dataset.ecran, bravo: !document.querySelector('#voile').hidden, promo: !document.querySelector('#promo').hidden, texte: document.querySelector('#texte').textContent };
    if (!e) return r;
    var d = e.defi, c, tous;
    r.type = d.type; r.i = e.i; r.manche = e.manche; r.etape = e.etape; r.libre = !e.bloque && !e.fini && !(e.sourd > Date.now()) && !(e.s && d.type === 'partie' && e.s.tour !== 'w'); r.sel = e.sel;
    if (!r.libre || r.bravo || r.promo) return r;
    if (d.type === 'trouve') { r.bon = '[data-t="' + e.m.cible + '"]'; r.faux = '[data-t="' + e.m.choix.filter(function (x) { return x !== e.m.cible; })[0] + '"]'; r.nb = e.m.choix.length; }
    else if (D.reponses[d.type]) { c = D.bonneReponse(d, e.s); r.rep = D.reponses[d.type].findIndex(function (x) { return x[0] === c; }); r.repFaux = [0, 1, 2].filter(function (k) { return k !== r.rep && D.reponses[d.type][k]; }); }
    else if (d.type === 'case') { r.touche = e.m.cible; r.toucheFaux = (e.m.cible + 9) % 64; }
    else if (d.type === 'cloue') { r.touche = C.clouees(e.s, 'b')[0].i; r.toucheFaux = e.s.sq.findIndex(function (p, i) { return p && p.c === 'b' && i !== r.touche; }); }
    else if (d.type === 'danger') r.touche = e.cibles.filter(function (x) { return e.trouves.indexOf(x) < 0; })[0];
    else if (d.type === 'solo') { c = D.resoudre(d, e.s, e.reste)[0]; r.coup = { de: c.de, a: c.a }; }
    else if (d.type === 'partie') { c = E.choisir(e.s, 3, function () { return 0; }); r.coup = { de: c.de, a: c.a }; }
    else {
      tous = E.coups(e.s);
      if (D.motConseil(d)) { c = D.bonCoup(d, e.s, e.m, e.etape); r.coup = { de: c.de, a: c.a }; c = tous.filter(function (x) { return !D.estBon(d, e.s, x, e.m, e.etape) && !x.promo; }); c = c.filter(function (x) { return x.prise || E.enEchec(E.jouer(e.s, x), 'b'); })[0] || c[0]; }
      else { r.coup = tous.filter(function (x) { return D.juger(d.type, e.s, x).ok; })[0]; c = null; }
      if (c) r.coupFaux = { de: c.de, a: c.a };
    }
    return r;
  });
}
async function toucheCase(J, i) {
  var c = await J.eval(function (i) { var n = window.RoyaumeEchecs.etat().s.w, b = document.querySelector('#plateau').getBoundingClientRect(); return { x: b.left + (i % n + 0.5) * b.width / n, y: b.top + (Math.floor(i / n) + 0.5) * b.height / n }; }, i);
  await J.page.touchscreen.tap(c.x, c.y); await J.pause(60);
}
async function joue(J, x, c) { if (x.sel !== c.de) await toucheCase(J, c.de); await toucheCase(J, c.a); }
function libre(J) { return J.attendre(function () { var e = window.RoyaumeEchecs.etat(); return !document.querySelector('#voile').hidden || !document.querySelector('#promo').hidden || e && !e.bloque && !e.fini && !(e.sourd > Date.now()); }, null, 'le jeu redevient libre', 30000); }
async function defi(J, n, erreurs) {
  var clef = J.clef, nom = 'd' + (n + 1), vu = {}, x, tours = 0, cle, avant;
  await J.pause(450); await J.page.locator('.pas[data-defi="' + n + '"]').tap({ force: true }); await J.pause(700);
  for (;;) {
    if (++tours > 120) { J.verifie(false, nom + ' : défi sans fin'); return; }
    await libre(J); x = await etat(J); if (x.bravo) break;
    if (x.promo) { await J.pause(400); await J.clic('#promoChoix button'); continue; }
    if (!x.libre) { await J.pause(80); continue; }
    cle = x.manche + '.' + (x.etape || 0);
    if (!vu[cle]) {
      vu[cle] = 1; await J.controle(nom + '_' + cle + '_debut');
      if (x.type === 'trouve' && clef === '3') J.verifie(x.nb === 2, 'deux cartes à 3 ans');
      if (erreurs && (x.faux || x.repFaux || x.toucheFaux != null || x.coupFaux)) {
        avant = x.texte;
        if (x.faux) await J.page.locator('#cartes ' + x.faux).tap({ force: true }); else if (x.repFaux) await J.clic('#reponses button', x.repFaux[x.manche % x.repFaux.length]); else if (x.toucheFaux != null) await toucheCase(J, x.toucheFaux); else await joue(J, x, x.coupFaux);
        await J.pause(350); x = await etat(J); J.verifie(x.texte !== avant && x.texte.length > 20, nom + ' : une aide après l’erreur (« ' + x.texte + ' »)');
        await J.controle(nom + '_' + cle + '_aide'); continue;
      }
      if (erreurs && x.manche === 0 && !x.etape) { await J.clic('#indice'); await J.pause(200); await J.controle(nom + '_indice'); await J.clic('#indice'); await J.pause(300); await J.controle(nom + '_indice2'); await libre(J); x = await etat(J); if (!x.libre || x.bravo) continue; }
    }
    if (x.bon) await J.page.locator('#cartes ' + x.bon).tap({ force: true }); else if (x.rep != null) await J.clic('#reponses button', x.rep); else if (x.touche != null) await toucheCase(J, x.touche); else if (x.coup) await joue(J, x, x.coup);
    await J.pause(250); if (vu['r' + cle] || x.type === 'solo' || x.type === 'partie') continue;
    vu['r' + cle] = 1; await J.controle(nom + '_' + cle + '_reussi');
  }
  await J.pause(900); await J.controle(nom + '_carton');
  J.verifie(await J.eval(function (a) { return JSON.parse(localStorage.getItem('echecs-royaume')).fait[a[0]][a[1]] === 1; }, [clef, n]), nom + ' : réussite gardée');
  await J.clic('#versCarte'); await J.pause(700);
}
module.exports = {
  pret: function () { return !!window.RoyaumeEchecs; },
  partie: async function (J, age) {
    J.clef = age < 4 ? '3' : age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + (age < 6 ? 4 : 7) + '"]'); await J.pause(800);
    var c = await J.eval(function () { return { palier: document.body.dataset.palier, n: document.querySelectorAll('.pas').length, ouverts: document.querySelectorAll('.pas:not(:disabled)').length, suite: +document.querySelector('.pas.prochain').dataset.defi, autres: !document.querySelector('#autres').hidden }; });
    // attendu, d'après la table des âges : les défis qui s'apprennent au moins un an avant l'âge du joueur sont ouverts
    var ages = D.ages[J.clef], attendu = 0; while (attendu < ages.length - 1 && ages[attendu] <= age - 1) attendu++;
    J.verifie(c.palier === J.clef && c.n === D[J.clef].length && c.suite === attendu && c.ouverts === attendu + 1 && c.autres === age >= 9, age + ' ans : ' + JSON.stringify(c) + ' (attendu ' + attendu + ')');
    await J.controle('chemin');
    if (c.autres) { await J.clic('#autres'); await J.pause(600); await J.controle('premiers défis'); J.verifie(await J.eval(function () { return document.querySelectorAll('.pas').length; }) === D[7].length, 'les premiers défis restent là'); await J.clic('#autres'); await J.pause(600); }
    // à 9 ans, les défis du début, dans l'ordre ; à 12 ans, ceux qui sont déjà ouverts, puis la suite
    var plan = J.plan || { 3: [0, 1, 2, 3, 4, 5], 5: [attendu], 7: [attendu], 9: [0, 1, 2, 3, 4], 12: [5, 6, 7, 8, 9, 10, 11, 12] }[age], i;
    if (age === 12 && J.taille[0] === 1024) plan.push(13);   // une fois, la partie entière du tournoi
    for (i = 0; i < plan.length; i++) { await defi(J, plan[i], true); J.note('défi ' + (plan[i] + 1)); }
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
