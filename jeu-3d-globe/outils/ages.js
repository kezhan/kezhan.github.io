// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers du passeport ; à 9 et 12 ans, les deux lignes du quadrillage (après une erreur),
// la question du bateau et l'horloge de Paris amenée à midi. Les huit missions en entier : outils/essai.js 9 <largeur> <hauteur>.
'use strict';
var vu = function (J) { return J.eval(function () { var o = function (s) { return !document.querySelector('#passeport ' + s).hidden; }; return { serie: document.body.getAttribute('data-serie'), facile: o('.plusFacile'), difficile: o('.plusDifficile') }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-globe'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__globe && __globe.etat().ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, p, avant;
    var pose = function () { return J.attendre(function () { var v = __globe.monde.vue; return !v.anim && Math.abs(v.vLon) + Math.abs(v.vLat) < 0.5; }, null, 'le globe immobile', 60000); };
    var toucher = async function (lat, lon) { await pose(); p = await J.eval(function (a) { return __globe.monde.ecran(a[0], a[1], 1.01); }, [lat, lon]); await J.page.touchscreen.tap(p.x, p.y); await J.pause(500); };
    var suite = async function (s) { await J.attendre(function (b) { var e = document.querySelector(b); return !e.hidden && !e.closest('[hidden]'); }, s, s, 60000); await J.clic(s); await J.pause(900); await pose(); };
    await J.pause(700); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(1200); await pose(); await J.controle('mission 1');
    await J.clic('#bPasseport'); await J.pause(500); await J.controle('passeport'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9'), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') { await J.clic('#pFermer'); return; }
    await J.clic('#passeport .plusFacile'); await J.pause(900); await J.clic('#bPasseport'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend : ' + JSON.stringify(c));
    await J.clic('#passeport .plusDifficile'); await J.pause(900); J.verifie((await vu(J)).serie === '9', 'on remonte'); await pose();
    avant = await avis(J); await toucher(20, 40); J.verifie(/^Là, c’est \d+°/.test(await J.eval(function () { return document.getElementById('bTexte').textContent; })), 'l’erreur dit où on est'); await J.controle('erreur'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau');
    await toucher(0, 20); await J.attendre(function () { return __globe.etat().bloque; }, null, 'l’équateur accepté', 9000); await suite('#bSuite');
    avant = await avis(J); await J.eval(function () { return __globe.monde.voir(35, 0, 0.3); }); await toucher(20, 0); await J.attendre(function () { return __globe.etat().bloque; }, null, 'le méridien accepté', 9000); J.verifie(await avis(J) !== avant, 'la réussite change le niveau'); await suite('#bSuite');
    await J.attendre(function () { return !document.getElementById('quiz').hidden; }, null, 'la question', 30000); await J.pause(500); await J.controle('question'); await J.clic('#qChoix button:nth-child(1)'); await suite('#qSuite'); await J.controle('le bateau');
  }
};
