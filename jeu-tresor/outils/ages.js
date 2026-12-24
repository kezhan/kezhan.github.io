// Les cinq âges d'essai pour outils-jeux/ages.js : l'île où le voyage commence, puis des îles jouées au doigt, avec des erreurs voulues.
'use strict';
var D = require('../donnees.js'), C = require('../cartes.js'); require('../grands.js');
function net(t) { return String(t).replace(/[\u00a0]/g, ' '); }
function etat(J) {
  return J.eval(function () {
    var e = window.Tresor.encours; e.consigne = document.querySelector('#consigne').textContent; e.aide = (document.querySelector('#feuille p.aide') || {}).textContent || ''; e.doute = !!document.querySelector('#guideBulle.doute'); e.def = e.def && JSON.parse(JSON.stringify(e.def)); return e;
  });
}
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(120); }
function kase(c) { return '#feuille .travail .c[data-x="' + c[0] + '"][data-y="' + c[1] + '"], #feuille > .zoneCarte .c[data-x="' + c[0] + '"][data-y="' + c[1] + '"]'; }
// une réponse fausse, puis la bonne ; rend l'aide attendue (à lire à partir de 9 ans, à entendre à 3 ans)
async function jouer(J, d, nom) {
  var faux, e, i, dits, avant = [].concat(await J.dit()).length;
  async function rate(sel, attendue) {
    await tape(J, sel); await J.pause(250); e = await etat(J); J.verifie(e.doute, nom + ' : l’erreur se voit');
    if (J.age >= 9) J.verifie(e.aide.length > 15 && (!attendue || net(e.aide) === net(attendue)), nom + ' : l’erreur est expliquée : ' + e.aide);
    if (J.age === 3) { dits = [].concat(await J.dit()).slice(avant).join(' | '); J.verifie(/Cherche|Touche|va vers/.test(dits), nom + ' : l’erreur est expliquée à voix haute : ' + dits); }
    await J.pause(500); await J.controle(nom + ' aide');
  }
  if (d.choix && d.type !== 'ou') { faux = (d.reponse + 1) % d.choix.length; await rate('#feuille .reponses button[data-n="' + faux + '"]', d.choix[faux].aide); await tape(J, '#feuille .reponses button[data-n="' + d.reponse + '"]'); await J.pause(700); await J.controle(nom + ' réussite'); return; }
  if (d.type === 'ou') { await rate('.image >> nth=' + (1 - d.reponse)); await tape(J, '.image >> nth=' + d.reponse); return; }
  if (d.type === 'plan') { i = d.objets.indexOf(d.cible); await rate('.vueHaut >> nth=' + (1 - i)); await tape(J, '.vueHaut >> nth=' + i); return; }
  if (d.type === 'pres') { await rate(kase(d[d.mot === 'pres' ? 'loin' : 'pres'])); await tape(J, kase(d[d.mot])); return; }
  if (d.type === 'fleches') { i = C.VEC[d.dirs[0]]; await rate(kase([d.depart[0] - i[0], d.depart[1] - i[1]])); for (i = 1; i < d.chemin.length; i++) await tape(J, kase(d.chemin[i])); return; }
  if (d.type === 'laby') { for (i of C.route(d.w, d.h, d.depart, d.tresor, function (a, b, k) { return d.ouv[a[1] * d.w + a[0]] & (1 << k); }).slice(1)) await tape(J, kase(i)); return; }
  if (d.type === 'chaud') { await tape(J, kase(d.depart)); await tape(J, kase(d.tresor)); return; }
  if (d.type === 'vents') { await rate(kase(d.depart)); await tape(J, kase(d.arrivee)); return; }
  if (d.type === 'repere') { i = [d.cible[0] + d.w / 2, d.h / 2 - d.cible[1]]; await rate(kase([d.w - i[0], i[1]])); await tape(J, kase(i)); await J.pause(500); await J.controle(nom + ' réussite'); return; }
  if (d.type === 'coder') { for (i = 1; i < d.chemin.length; i++) { faux = [d.chemin[i][0] - d.chemin[i - 1][0], d.chemin[i][1] - d.chemin[i - 1][1]].join(); await tape(J, '.croixB .d' + { '0,-1': 'N', '1,0': 'E', '0,1': 'S', '-1,0': 'O' }[faux]); } await tape(J, '#feuille .valider'); return; }
  if (d.type === 'decoder') { await tape(J, '.reponses.abc button >> nth=' + d.reponse); return; }
  throw new Error('sorte inconnue de l’essai : ' + d.type);
}
async function ile(J, n, dernier) {
  var q = D.missions[J.clef][n], j, e;
  await tape(J, '.ileB >> nth=' + n);
  for (j = 0; j < q.etapes.length; j++) {
    await J.attendre(function (j) { var t = window.Tresor.encours; return t.def && t.e === j; }, j, q.titre + ', étape ' + (j + 1), 20000); await J.pause(700);
    e = await etat(J); J.verifie(e.age === J.clef && e.i === n && e.def.type === q.etapes[j].type, 'la bonne étape : ' + e.age + ' ' + e.i); await J.controle('i' + (n + 1) + '.' + (j + 1) + ' ' + e.def.type);
    if (J.age === 3) J.verifie([].concat(await J.dit()).map(net).join('|').indexOf(net(e.consigne).slice(0, 20)) >= 0, 'la consigne est dite : ' + e.consigne);
    await jouer(J, e.def, 'i' + (n + 1) + '.' + (j + 1));
  }
  await J.attendre(function () { return window.Tresor.encours.trouve; }, null, 'le trésor de ' + q.titre, 20000); await J.pause(1400); await J.controle('i' + (n + 1) + ' trésor');
  if (dernier) { await tape(J, '#suite'); await J.pause(3000); return; }
  await J.clic('#maison'); await J.pause(700);
}
module.exports = {
  pret: function () { return !!window.Tresor && !!document.querySelector('#decor svg'); },
  partie: async function (J, age) {
    J.clef = { 3: '3', 5: '4', 7: '7', 9: '9', 12: '9' }[age];
    var liste = D.missions[J.clef], porte = '.badge[data-age="' + (age <= 5 ? 4 : 7) + '"]', table = D.ages[J.clef] || [], attendu = 0, c, n, plan, m;
    await J.pause(500); await J.controle('accueil'); await J.clic(porte); await J.pause(1300); await J.controle('îles');
    c = await J.eval(function () { var t = [].slice.call(document.querySelectorAll('.ileB')); return { i: t.findIndex(function (b) { return b.classList.contains('prochaine'); }), n: t.length, autre: !document.querySelector('#autresIles').hidden }; });
    while (attendu < table.length - 1 && table[attendu] <= age - 1) attendu++;   // les îles d'au moins un an plus jeunes que le joueur sont passées d'avance
    J.verifie(c.i === attendu && c.n === liste.length && c.autre === age >= 9, age + ' ans : ' + JSON.stringify(c) + ', attendu ' + attendu); J.note('île ' + (c.i + 1));
    if (c.autre) { await J.clic('#autresIles'); await J.pause(1200); await J.controle('premières îles'); J.verifie((await etat(J)).age === '7', 'les premières îles restent là'); await J.clic('#autresIles'); await J.pause(900); }
    plan = { 3: [0, 1, 2, 3, 4, 5], 5: [2, 3], 7: [3], 9: [0, 1, 2, 3, 4, 5], 12: [6, 7, 8, 9] }[age];
    if (age === 5 || age === 7) plan = plan.filter(function (i) { return liste[i].etapes.every(function (d) { return ['chaud', 'fleches', 'laby', 'coder', 'decoder'].indexOf(d.type) >= 0; }); });
    for (n of plan) await ile(J, n, (age === 3 || age === 12) && n === liste.length - 1);
    if (age === 3 || age === 12) {
      await J.controle('brevet'); c = await etat(J); J.verifie(c.ecran === 'fin', 'le brevet arrive quand le voyage est fini : ' + c.ecran);
      m = await J.eval(function () { return Object.keys(localStorage).filter(function (k) { return /album/.test(k); }).map(function (k) { return k + localStorage.getItem(k); }).join(); }); J.verifie(m.indexOf('jeu-tresor-' + J.clef + '-') >= 0, 'un paquet de cartes, avec sa raison');
    }
    m = await J.eval(function () { return JSON.parse(localStorage.getItem('jeu-tresor')); });
    plan.forEach(function (i) { J.verifie(!!m.fait[J.clef][liste[i].memo], 'réussite gardée : ' + liste[i].titre); });
    if (plan.length && age !== 5) J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
