// Les cinq âges d'essai pour outils-jeux/ages.js : une journée entière à l'horloge, au doigt, avec des erreurs voulues.
// Le robot lit l'énoncé et refait le calcul lui-même ; il ne demande jamais la réponse au jeu.
'use strict';
var ORDRE = ['reveil', 'petitdej', 'neige', 'midi', 'gouter', 'reveillon', 'dodo', 'perenoel'];
function mod(a, n) { return (a % n + n) % n; }
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(80); }
async function lire(J) {
  var avant = -1, pareil = 0, e, i;                    // trois lectures égales : les aiguilles ne glissent plus
  for (i = 0; i < 120; i++) {
    e = await J.eval(function () { var r = /rotate\(([-\d.]+)/.exec(document.getElementById('aigH').getAttribute('transform')); function t(s) { var x = document.querySelector(s); return x ? x.textContent.replace(/\u00a0/g, ' ') : ''; } return { t: Math.round(r[1] * 2), type: document.body.dataset.type, badge: t('#images .badge'), num: parseInt(/\d+/.exec(t('#num'))[0], 10), sur: +/(\d+)$/.exec(t('#num'))[1], titre: t('#titre'), consigne: t('#consigne') }; });
    pareil = e.t === avant ? pareil + 1 : 0; if (pareil > 1) return e; avant = e.t; await J.pause(350);
  } return e;
}
function temps(t) { var l = [], re = /(\d+) h(?: (\d\d)(?!\d))?(?![a-zà-ÿ])|(\d+) minutes/g, m; while ((m = re.exec(t))) l.push(m[3] ? +m[3] : +m[1] * 60 + +(m[2] || 0)); return l; }
// l'heure à régler, d'après la carte
function demandee(age, e) {
  var b = e.badge, r, l = temps(e.titre);
  if (age <= 5) return +b * 60;
  if (b) {
    if (/^\+/.test(b)) return e.t + (/½/.test(b) ? 30 : /¼/.test(b) ? 15 : +/\d+/.exec(b)[0]);
    if ((r = /^(\d+) h moins (le quart|\d+)$/.exec(b))) return r[1] * 60 - (r[2] === 'le quart' ? 15 : +r[2]); return temps(b)[0];
  }
  if (/minuit sonne/.test(e.consigne)) return 1440 - l[0]; if (/minuit/.test(e.titre)) return 1440 - l[0];
  if (/finit|retour/.test(e.consigne)) return l[0] + l[1]; if (/enfourner|s’y mettre/.test(e.consigne)) return l[0] - l[1]; return l[0];
}
function reponse(e) {
  var l = temps(e.titre), r;
  function d(n) { return Math.floor(n / 60) + ' h' + (n % 60 ? ' ' + ('0' + n % 60).slice(-2) : ''); }
  if (/matin/.test(e.titre)) return /soleil se lève/.test(e.consigne) ? 'reveil' : 'petitdej'; if (/la nuit/.test(e.titre)) return 'dodo';
  if (/Combien de temps/.test(e.consigne)) return d(l[1] - l[0]); if (/angle/.test(e.titre)) return 30 * /(\d+) heures/.exec(e.titre)[1] + '°';
  if ((r = /(\d+),(\d+) heure/.exec(e.titre))) return d((r[1] + '.' + r[2]) * 60); if ((r = /(\d+) minutes et (\d+) secondes/.exec(e.titre))) return r[1] * 60 + +r[2] + ' secondes';
  if (/tours/.test(e.titre)) return /grande/.test(e.titre) ? '24 tours' : '2 tours';
  if ((r = /(\d+) km\/h/.exec(e.titre))) return r[1] * temps(e.titre.split('pendant')[1].replace(/min\./, 'minutes.'))[0] / 60 + ' km';
  if (/quel jour/.test(e.consigne)) return d(l[0] + l[1] - 1440) + 'le 25 décembre'; if (/avion/.test(e.titre)) return d(mod(l[0] + l[1] - l[2], 1440)); return d(l[0]);
}
async function regler(J, age, but) {
  var e, k, i, d, b, a; for (i = 0; i < 4; i++) {
    e = await lire(J); d = mod(but - e.t + 360, 720) - 360; if (!d) return;
    if (age <= 5) { for (k = Math.abs(d) / 60; k > 0; k--) { await tape(J, d > 0 ? '#btnPlus' : '#btnMoins'); await lire(J); } continue; }
    // au doigt : la grande aiguille va où l'on touche (au plus court), puis des tours complets
    b = await J.page.locator('#zone').boundingBox(); a = mod(but, 60) * 6 * Math.PI / 180;
    if (d % 60) { await J.page.touchscreen.tap(b.x + b.width / 2 + b.width * .37 * Math.sin(a), b.y + b.height / 2 - b.width * .37 * Math.cos(a)); await J.pause(700); e = await lire(J); d = mod(but - e.t + 360, 720) - 360; }
    for (k = Math.abs(d) / 5; k > 0; k--) { await tape(J, d > 0 ? '#btnPlus' : '#btnMoins'); await J.pause(200); }
  }
}
// la cloche ne répond pas tant que les aiguilles glissent : comme un enfant, on resonne
async function sonner(J) { for (var i = 0; i < 6; i++) { await tape(J, '#btnCloche'); if (await J.eval(function () { return !document.querySelector('#aide').hidden || document.querySelector('#carte').classList.contains('bravo') || document.body.dataset.ecran === 'fin'; })) return; await J.pause(600); } }
async function aide(J, nom) { await J.attendre(function () { return !document.querySelector('#aide').hidden; }, null, 'une aide après l’erreur (' + nom + ')'); await J.pause(300); await J.controle(nom); }
async function mission(J, age, i) {
  await J.attendre(function (n) { return document.querySelector('#num').textContent.indexOf('Mission ' + n + ' ') === 0 && !document.querySelector('#carte').classList.contains('bravo'); }, i + 1, 'la mission ' + (i + 1), 20000);
  var e = await lire(J); if (/^\+/.test(e.badge)) { await J.pause(2600); e = await lire(J); }      // une durée part de l'heure affichée : l'horloge doit y être arrivée
  var nom = 'm' + (i + 1), l, k, but, faux; await J.controle(nom);
  var dit = (await J.dit()).join(' ').replace(/\u00a0/g, ' '); J.verifie(age > 5 || dit.indexOf(e.consigne.slice(0, 30)) >= 0, 'consigne pas dite : ' + e.consigne);
  if (e.type === 'heure') {
    but = demandee(age, e); J.verifie(isFinite(but), 'énoncé illisible : ' + e.titre); if (i % 2 || age >= 9) { await sonner(J); await aide(J, nom + ' aide1'); if (age >= 9 && i > 5) { await tape(J, '#btnCloche'); await J.pause(400); await J.controle(nom + ' aide2'); } }
    await regler(J, age, but); await J.eval(function () { document.querySelector('#aide').hidden = true; }); await sonner(J);
  } else {
    l = await J.eval(function () { return [].map.call(document.querySelectorAll('.tuile'), function (b) { return b.dataset.k; }); });
    if (e.type === 'ordre') l.sort(function (a, b) { return ORDRE.indexOf(a) - ORDRE.indexOf(b); });
    else { but = reponse(e); k = l.filter(function (x) { return x.replace(/<[^>]*>/g, '') === but; }); J.verifie(k.length === 1, 'réponse calculée « ' + but + ' » absente de ' + l.join(' | ') + ' : ' + e.titre); l = k; if (age === 3) J.verifie(await J.page.locator('.tuile').count() === 2, 'deux images'); }
    if (i % 2 === 0 || age >= 9) { faux = await J.eval(function (b) { var n = -1; document.querySelectorAll('.tuile').forEach(function (x, i) { if (n < 0 && x.dataset.k !== b) n = i; }); return n; }, l[0]); await tape(J, '.tuile >> nth=' + faux); await aide(J, nom + ' aide1'); }
    for (k of l) { faux = await J.eval(function (b) { return [].findIndex.call(document.querySelectorAll('.tuile'), function (x) { return x.dataset.k === b; }); }, k); await tape(J, '.tuile >> nth=' + faux); }
  }
  if (i + 1 < e.sur) { await J.attendre(function () { return document.querySelector('#carte').classList.contains('bravo'); }, null, 'le bravo de « ' + e.titre + ' » (' + but + ')', 12000); await J.pause(400); await J.controle(nom + ' bravo'); }
  return e.sur;
}
module.exports = {
  tolere: /^cible .*(#zone|btn(Plus|Moins|Cloche))/,
  pret: function () { return document.body.dataset.ecran === 'titre' && !!document.querySelector('#guirlande i'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic('.age[data-age="' + (age <= 5 ? 4 : 7) + '"]'); var n = 10, i;
    for (i = 0; i < n; i++) n = await mission(J, age, i);
    J.verifie(n === (age === 3 ? 5 : 10), n + ' missions'); J.note(n + ' missions');
    await J.attendre(function () { return !document.querySelector('#final').hidden; }, null, 'minuit', 20000); await J.pause(900); await J.controle('final');
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')) && JSON.parse(localStorage.getItem('horloge-reveillon-v1')).fini[document.querySelector('#accueil') ? (+JSON.parse(localStorage.getItem('joueurs-v1')).liste[0].age <= 5 ? 4 : 7) : 4] === 1; }), 'la journée et les réussites sont notées');
  }
};
