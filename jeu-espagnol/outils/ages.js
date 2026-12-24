// Les cinq âges d'essai pour outils-jeux/ages.js : la fête qui s'ouvre, le stand où Luz se pose, puis des stands joués en entier avec des erreurs voulues.
'use strict';
var E = require('../donnees.js'), GR = require('../grands.js');
async function tape(J, sel, n) { await J.page.locator(sel).nth(n || 0).tap({ force: true }); }
function etat(J) {
  return J.eval(function () {
    var R = Fiesta.tour(), S = Fiesta.stand(), e = document.body.dataset.ecran; if (e !== 'jeu' || !R) return { ecran: e };
    return { ecran: e, k: S.k, passe: S.passe, t: R.t, bon: R.bon, pieces: R.pieces, genre: R.genre, pq: R.pq, fautes: R.fautes, es: R.es, mots: R.mots, grand: !!R.grand, attend: !!R.attend, attendu: R.opts && R.opts.map(function (o) { return o.k; }), couleurs: R.file, cartes: R.cartes && R.cartes.map(function (c) { return c.id; }), n: R.n, mot: R.mot, mode: R.mode, total: R.total };
  });
}
function aide(J) { return J.eval(function () { return document.querySelector('#aide').textContent; }); }
async function mal(J, x, nom) {      // une erreur, et l'aide qu'elle donne
  if (x.t === 'choix') { var i = x.attendu.findIndex(function (k) { return k !== x.bon; }); await tape(J, '#zone .carte[data-k="' + x.attendu[i] + '"]'); }
  else if (x.t === 'ordre') { var t = Object.keys(x.pq || {})[0] || x.pieces.filter(function (p) { return p !== x.pieces[0]; })[0]; await J.eval(function (t) { [].filter.call(document.querySelectorAll('.tuile:not(.prise)'), function (b) { return b.dataset.t === t; })[0].click(); }, t); }
  else if (x.t === 'dictee') { await tape(J, '.t[data-c="z"]'); await tape(J, '.t[data-c="ok"]'); } else return;
  await J.pause(150); var a = await aide(J); J.verifie(a.length > 12, 'une erreur est expliquée (' + nom + ') : ' + a); await J.controle(nom + ' erreur'); await J.pause(900);
}
async function bien(J, x) {
  var i;
  if (x.t === 'fiche') { await tape(J, '#compris'); return; }
  if (x.t === 'decouvre') { for (i = 0; i < x.mots.length; i++) { await tape(J, '#zone .carte[data-id="' + x.mots[i] + '"]'); await J.pause(250); } if (await J.eval(function () { return !!document.querySelector('#parti'); })) await tape(J, '#parti'); return; }
  if (x.t === 'repete') { await J.attendre(function () { var b = document.querySelector('#atoi'); return b && !b.disabled; }, null, 'à toi'); await tape(J, '#atoi'); return; }
  if (x.t === 'choix') { await tape(J, '#zone .carte[data-k="' + x.bon + '"]'); return; }
  if (x.t === 'ordre') { for (i = 0; i < x.pieces.length; i++) { await J.eval(function (t) { [].filter.call(document.querySelectorAll('.tuile:not(.prise)'), function (b) { return b.dataset.t === t; })[0].click(); }, x.pieces[i]); await J.pause(120); } return; }
  if (x.t === 'dictee') { while (await J.eval(function () { return !!document.querySelector('.ecrit .pleine'); })) await tape(J, '.t[data-c="efface"]'); for (var c of x.es.toLowerCase()) await tape(J, '.t[data-c="' + c + '"]'); await tape(J, '.t[data-c="ok"]'); return; }
  if (x.t === 'pinata') { for (var id of x.couleurs) { await tape(J, '.pin[data-k="' + id + '"]'); await J.pause(1700); } return; }
  if (x.t === 'memoire') { for (var m of x.cartes.filter(function (y, k) { return x.cartes.indexOf(y) === k; })) for (i = 0; i < x.cartes.length; i++) if (x.cartes[i] === m) { await tape(J, '.memo[data-j="' + i + '"]'); await J.pause(300); } return; }
  if (x.t === 'panier') { for (i = 0; i < x.n; i++) { await tape(J, '.fruit[data-id="' + x.mot + '"]:not(.dedans)'); await J.pause(200); } if (x.mode !== 'tous') await tape(J, '#panier'); }
}
async function stand(J, id, fautes) {
  var x, k, avant, nom; await J.pause(700); await tape(J, '.stand[data-i="' + (await J.eval(function (id) { return FiestaDatos.ETAPES[Fiesta.lot()].findIndex(function (s) { return s.id === id; }); }, id)) + '"]');
  await J.attendre(function () { return document.body.dataset.ecran === 'jeu'; }, null, 'le stand ' + id);
  for (k = 0; k < 40; k++) {
    await J.pause(800); x = await etat(J); if (x.ecran !== 'jeu') break; nom = id + ' ' + (k + 1) + ' ' + x.t; await J.controle(nom); avant = (await J.dit()).length;
    J.verifie(J.age !== 3 || x.t !== 'choix' || x.attendu.length === 2, 'à 3 ans, deux réponses (' + nom + ')');
    if (J.age >= 9) { await tape(J, '#redire'); await J.pause(200); J.verifie((await J.dit()).slice(avant).length >= 1, 'la consigne s’écoute (' + nom + ')'); await J.pause(150); }
    if (fautes(k)) await mal(J, x, nom);
    await bien(J, x);
    if (x.attend) { await J.attendre(function () { return !!document.querySelector('#lasuite'); }, null, 'la suite de ' + nom); await J.pause(250); await J.controle(nom + ' réponse'); await J.pause(300); await tape(J, '#lasuite'); }
    await J.attendre(function (k) { return document.body.dataset.ecran !== 'jeu' || Fiesta.stand().k !== k; }, x.k, 'après ' + nom, 12000);
  }
  await J.attendre(function () { return document.body.dataset.ecran === 'fin'; }, null, 'la fin de ' + id); await J.pause(1500); await J.controle(id + ' fin');
  J.verifie(await J.eval(function (id) { return Fiesta.etat().fait[Fiesta.lot()][id] >= 1; }, id), 'stand réussi : ' + id); await tape(J, '#continuer'); await J.attendre(function () { return document.body.dataset.ecran === 'carte'; }, null, 'la place'); await J.pause(1300);
}
function place(J) { return J.eval(function () { return { lot: Fiesta.lot(), i: +document.querySelector('.stand.ici').dataset.i, n: document.querySelectorAll('.stand').length, ouverts: document.querySelectorAll('.stand:not(.ferme)').length, autre: document.querySelector('#autre').hidden ? '' : document.querySelector('#autre').textContent }; }); }
module.exports = {
  pret: function () { return !!window.Fiesta && !!document.querySelector('#vig4 svg'); },
  partie: async function (J, age) {
    var porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', attendu = { 3: ['3', 0, 6], 5: ['4', 3, 8], 7: ['7', 2, 10], 9: ['9', 0, 10], 12: ['9', 7, 10] }[age];
    await J.eval(function () { localStorage.setItem('joueurs-videos', 'non'); });      // la proposition de vidéo (videos/lecteur.js) se poserait sur les boutons touchés par l'essai
    await J.pause(600); await J.controle('accueil'); await J.clic(porte); await J.pause(1700); await J.controle('place');
    var c = await place(J); J.verifie(c.lot === attendu[0] && c.i === attendu[1] && c.n === attendu[2] && c.ouverts === attendu[1] + 1, age + ' ans, au départ : ' + JSON.stringify(c)); J.note('série ' + c.lot + ', stand ' + (c.i + 1));
    J.verifie(c.autre === { 3: 'Autres stands', 5: '', 7: '', 9: 'Premiers stands', 12: 'Premiers stands' }[age], 'le bouton de l’autre série : « ' + c.autre + ' »');
    if (age === 9) { await J.clic('#autre'); await J.pause(1300); await J.controle('premiers stands'); c = await place(J); J.verifie(c.lot === '7' && c.autre === 'Grands stands', 'les premiers stands restent là : ' + JSON.stringify(c)); await J.clic('#autre'); await J.pause(900); }
    var ids = age === 3 ? E.ETAPES['3'].map(function (s) { return s.id; }) : age === 5 ? ['animales'] : age === 7 ? ['loteria'] : GR.ETAPES.slice(age === 9 ? 0 : 5, age === 9 ? 5 : 10).map(function (s) { return s.id; }).sort(function (a, b) { return age === 12 ? (a === 'viajes' ? -1 : b === 'viajes' ? 1 : 0) : 0; });
    for (var id of ids) await stand(J, id, function (k) { return k % 4 === (age === 3 ? 1 : 2); });
    var m = await J.eval(function () { return JSON.parse(localStorage.getItem('fiesta-des-mots-espagnol')); }); J.verifie(ids.every(function (id) { return m.fait[attendu[0]][id] >= 1; }), 'réussites gardées');
    var g = await J.eval(function () { return JSON.parse(localStorage.getItem('joueurs-crans-essai1'))['jeu-espagnol']; }); J.verifie(g && g[1] >= 4 * ids.length, 'les réponses sont signalées, une par question : ' + JSON.stringify(g)); J.note('niveau ' + g);
    if (age === 3) { c = await J.eval(function () { return document.querySelector('.stand.fait') && document.querySelectorAll('.stand.fait').length; }); J.verifie(c === 6, 'six petits stands réussis'); }
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.pause(500); await J.controle('retour');
  }
};
