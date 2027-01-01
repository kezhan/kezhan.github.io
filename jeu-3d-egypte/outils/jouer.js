#!/usr/bin/env node
// node jeu-3d-egypte/outils/jouer.js [--age=4|6|7|8|9|11] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue toutes les missions d'une marche au doigt (sans --age : 4 et 7). Le robot regarde ce que la mission attend (un objet à toucher, une réponse, un ordre, un geste) et le fait,
// après s'être trompé exprès une fois par question. Rechargement dans la mission 3, autre marche après la mission 3, fins et retour.
// (jouer.cjs et cas.cjs, plus anciens, essaient aussi les pannes et les cas limites.)
'use strict';
var R = require('../../outils-jeux/robot.js'), V = require('../../outils-jeux/voix.js');
var aideVue = function (J, quoi) { return J.attendre(function () { return !document.getElementById('aide').hidden; }, null, quoi + ' : l’aide', 15000); };

// jusqu'à la marche 7, tout ce qui s'écrit doit s'entendre
async function entendu(J, t, quoi) {
  if (J.age > 7) return; var ok = false, fin = Date.now() + 1500;
  do { ok = (await J.eval(function () { return __voix.dit.slice(-14).map(function (d) { return d.texte; }); })).some(function (d) { return V.partage(t, d) >= .8; }); if (!ok) await J.pause(100); } while (!ok && Date.now() < fin);
  J.verifie(ok, quoi + ' écrit mais pas dit : « ' + t.slice(0, 90) + ' »');
}
async function faute(J, ou, faire) { J.fautes++; await faire(); await aideVue(J, ou); var t = await J.texte('#aide'); if (t) await entendu(J, t, ou + ', aide'); await J.controle(ou + ' aide'); }
// ce que la mission attend ; pour un objet, le point où le doigt le touche vraiment
var lire = function (J) { return J.eval(function () {
  var q = __jeu.etat, a = q.attend, v = document.getElementById('voile'), r = { ecran: q.ecran, texte: document.getElementById('texte').textContent.replace(/[\s\u00a0\u202f]+/g, ' ').trim(), attend: !!__jeu.vue.vol || v.classList.contains('vu') || getComputedStyle(v).opacity > .1 }; if (q.ecran !== 'jeu' || r.attend || !a) return r;
  r.suite = a.suite; r.choix = a.choix; r.libre = a.libre; r.ordre = a.ordre; r.regle = a.regle; r.lignes = a.lignes; if (!a.bon) return r; r.bon = a.bon; r.c = {};
  for (var n in a.parmi) { var e = __jeu.enveloppe(a.parmi[n]); r.c[n] = null; if (!e) continue; var pts = [[.5, .5], [.5, .3], [.5, .7], [.3, .5], [.7, .5], [.2, .2], [.8, .8], [.2, .8], [.8, .2], [.5, .1], [.5, .9]];
    for (var p of pts) { var x = e.x0 + e.l * p[0], y = e.y0 + e.t * p[1]; if (x > 0 && y > 0 && x < innerWidth && y < innerHeight && document.elementFromPoint(x, y) === document.getElementById('toile') && __jeu.vise(a.parmi, x, y) === n) { r.c[n] = { x: x, y: y }; break; } } }
  return r; }); };
// les gestes propres à certaines missions : ce que la « sonde » de la mission en dit
var sonder = function (J) { return J.eval(function () {
  var c = __jeu.etat.course, q = c && c.sonde, E = __jeu.ecran, V3 = __jeu.V3, r = { boutons: [].filter.call(document.querySelectorAll('#outils .outil'), function (b) { return b.getBoundingClientRect().width; }).map(function (b) { return b.dataset.dir || b.dataset.signe || b.dataset.lettre || b.dataset.note || b.textContent; }), curseur: !!document.querySelector('#outils input') }; if (!q) return r;
  if (q.reste && c.surTrace) { var o = Array.from(q.reste)[0]; if (o) { r.frotte = []; for (var k = 0; k < 16; k++) { var a = k * 2.4, d = .02 * k; r.frotte.push(E(new V3(o.position.x + Math.cos(a) * d, -.1, o.position.z + Math.sin(a) * d))); } } }
  if (q.reste && !c.surTrace && document.querySelector('[data-note]')) { o = q.objets.find(function (o) { return o.position.y > .1 && !o.userData.vu; }); if (o) r.note = ['ABCD'[Math.floor(o.position.x + 2)], String(Math.floor(o.position.z + 2) + 1)]; }
  if (q.bateau && q.but()) { var b = q.but().clone(), B = q.bateau.position; q.hip.forEach(function (h) { if (!h.actif()) return; var d = b.clone().sub(B), t = Math.max(0, Math.min(1, h.p.clone().sub(B).setY(0).dot(d) / d.lengthSq())), n = B.clone().addScaledVector(d, t); if (Math.hypot(n.x - h.p.x, n.z - h.p.z) < 6 && t > .02 && t < .98) { var s = Math.sign(n.x - h.p.x) || 1; b = new V3(h.p.x + s * 8, 0, h.p.z + 1.5); if (Math.abs(b.z - B.z) < 1) b.z += 4; } }); r.eau = E(b.setY(0)); }
  if (q.portes && !q.occupe()) {                     // le plus court chemin vers un trésor, puis vers le coffre
    var ou = q.ou(), i = ou[0], j = ou[1], cle = q.plan.join(''), pris = window.__pris = window.__pris || {}, but = []; if (/[a-c]/.test(q.plan[j][i])) pris[i + ',' + j + cle] = 1;
    q.plan.forEach(function (l, y) { l.split('').forEach(function (s, x) { if (/[a-c]/.test(s) && !pris[x + ',' + y + cle]) but.push(x + ',' + y); }); }); if (!but.length) but.push(q.but[0] + ',' + q.but[1]);
    var f = [[i, j, null]], vu = {}; vu[i + ',' + j] = 1; while (f.length) { var z = f.shift(); if (z[2] && but.indexOf(z[0] + ',' + z[1]) >= 0) { r.dir = z[2]; break; } [['h', 0, -1], ['b', 0, 1], ['g', -1, 0], ['d', 1, 0]].forEach(function (m) { var x = z[0] + m[1], y = z[1] + m[2]; if (!vu[x + ',' + y] && q.libre(x, y)) { vu[x + ',' + y] = 1; f.push([x, y, z[2] || m[0]]); } }); }
  }
  if (q.eau) r.dose = q.eau(); return r; }); };
async function regle(J, v) { var b = await J.eval(function () { var q = document.querySelector('#outils input').getBoundingClientRect(); return { x: q.x, y: q.y + q.height / 2, l: q.width }; }); await J.point(b.x + 8 + (b.l - 16) * v, b.y); await J.pause(700); }
async function fois(J, sel, n) { for (var i = 0; i < n; i++) { await J.touche(sel); await J.pause(230); } }

async function geste(J, s, t, ou, vus) {
  var une = !vus.geste;
  if (s.dir) { await J.touche('[data-dir="' + s.dir + '"]'); return J.pause(320); }
  if (s.note) {
    if (une) { vus.geste = 1; await faute(J, ou, async function () { await J.touche('[data-note="' + (s.note[0] === 'A' ? 'B' : 'A') + '"]'); await J.touche('[data-note="' + s.note[1] + '"]'); }); }
    await J.touche('[data-note="' + s.note[0] + '"]'); await J.touche('[data-note="' + s.note[1] + '"]', true); await J.pause(250); return J.eval(function () { var c = __jeu.etat.course; (c && c.sonde ? c.sonde.objets : []).forEach(function (o) { if (o.position.y > .1) o.userData.vu = 1; }); });
  }
  if (s.frotte) return J.glisser(s.frotte, 1);
  if (s.eau) { await J.doigt('touchStart', s.eau.x, s.eau.y); await J.pause(300); return J.doigt('touchEnd'); }
  if (s.curseur) { await faute(J, ou, function () { return J.touche('#outils .outil'); }); await regle(J, .95); await faute(J, ou, function () { return J.touche('#outils .outil'); }); await regle(J, .5); await J.touche('#outils .outil'); return J.pause(300); }
  if (s.dose !== undefined && s.boutons.indexOf('Verser') >= 0) {      // sable sec, puis trop mouillé, puis juste
    if (une) { vus.geste = 1; await faute(J, ou, function () { return J.touche('#outils .outil.or'); }); await fois(J, '#outils .outil', 9); await J.touche('#outils .outil.or'); await J.pause(2500); await J.touche('#outils .outil.clair'); await J.pause(230); }
    await fois(J, '#outils .outil', 5 - await J.eval(function () { return __jeu.etat.course.sonde.eau(); })); await J.touche('#outils .outil.or'); return J.pause(600);
  }
  if (s.boutons.indexOf('baton') >= 0) {
    var n = await J.eval(function () { return +document.querySelector('#outils .or').dataset.nombre || 0; }) || +t.replace(/[^\d]/g, ''); if (une) { vus.geste = 1; await faute(J, ou, async function () { await J.touche('[data-signe="baton"]'); await J.touche('#outils .or'); }); await J.touche('#outils .outil:not(.or):not(.clair)'); }
    for (var q of [[100000, 'tetard'], [10000, 'doigt'], [1000, 'lotus'], [100, 'corde'], [10, 'anse'], [1, 'baton']]) for (var k = Math.floor(n / q[0]) % 10; k > 0; k--) await J.touche('[data-signe="' + q[1] + '"]'); await J.touche('#outils .or'); return J.pause(300);
  }
  if (s.boutons.indexOf('Z') >= 0) { for (var a of 'ANOUK') await J.touche('[data-lettre="' + a + '"]'); await J.controle(ou + ' prénom'); await J.touche('#outils .large'); return J.pause(400); }
  if (s.boutons.indexOf('Ouvrir la pyramide') >= 0) { await J.touche('#outils .geant'); return J.pause(500); }
  return J.pause(150);
}
async function mission(J, m) {
  var dernier = '', bouge = Date.now(), vus = {}, erreurs = {}, textes = 0; await J.attendre(function (m) { return __jeu.etat.ecran === 'jeu' && __jeu.etat.i === m; }, m, 'mission ' + (m + 1));
  while (true) {
    if (Date.now() - bouge > 45000) { await J.image('blocage', true); throw new Error('mission ' + (m + 1) + ' bloquée après « ' + dernier + ' »'); }
    var e = await lire(J); if (e.ecran === 'fin') return textes; if (!J.verifie(e.ecran === 'jeu', 'mission ' + (m + 1) + ' : le jeu est revenu à ' + e.ecran)) throw new Error('mission ' + (m + 1) + ' interrompue');
    var ou = 'm' + (m + 1) + ' « ' + e.texte.slice(0, 40) + ' »'; if (e.texte && e.texte !== dernier) { dernier = e.texte; textes++; bouge = Date.now(); J.dis(ou); J.verifie(!/undefined|NaN|\[object/.test(e.texte), ou + ' : texte abîmé'); await entendu(J, e.texte, ou); if (!e.attend) await J.controle(ou); if (textes === 1 && !m) await J.reecoute('#redire'); continue; }
    if (e.attend) { await J.pause(150); continue; }
    if (e.suite) { await J.pause(400); await J.touche('#suite', true); await J.pause(150); continue; }     // à 4 ans la suite peut venir toute seule
    if (e.choix) {
      J.verifie(await J.eval(function () { return document.querySelectorAll('.rep').length < 2 || document.querySelectorAll('.rep[data-ok]').length === 1; }), ou + ' : il faut une seule bonne réponse');
      while (await J.voit('.rep:not([data-ok]):not(:disabled)')) await faute(J, ou, function () { return J.touche('.rep:not([data-ok]):not(:disabled)'); }); await J.touche('.rep[data-ok]:not(:disabled)', true); await J.pause(250); continue;
    }
    if (e.libre) { await J.touche('.rep[data-libre]:not(:disabled)', true); await J.pause(250); continue; }       // un avis : aucune réponse n'est fausse
    if (e.ordre !== undefined && e.ordre !== null) { if (!erreurs[e.texte] && await J.voit('.rep[data-rang="' + (e.ordre + 1) + '"]:not(:disabled)')) { erreurs[e.texte] = 1; await faute(J, ou, function () { return J.touche('.rep[data-rang="' + (e.ordre + 1) + '"]'); }); } await J.touche('.rep[data-rang="' + e.ordre + '"]'); await J.pause(250); continue; }
    if (e.regle !== undefined) {                        // vérifier tout de suite (faux), régler au doigt sur la barre, finir avec − et +
      await faute(J, ou, function () { return J.touche('#outils .or'); }); var b = await J.eval(function () { var q = document.querySelector('#outils input'), r = q.getBoundingClientRect(); return { x: r.x, y: r.y + r.height / 2, l: r.width, a: +q.min, z: +q.max }; }); await J.point(b.x + 9 + (b.l - 18) * (e.regle - b.a) / (b.z - b.a), b.y); await J.pause(250);
      for (var k = 0, v; k < 12 && (v = await J.eval(function () { return +document.querySelector('#outils input').value; })) !== e.regle; k++) { if (!k) J.verifie(Math.abs(v - e.regle) <= (b.z - b.a) * .12, ou + ' : la barre ne suit pas le doigt (' + v + ')'); await J.touche('[data-cran="' + (v < e.regle ? 1 : -1) + '"]'); } await J.controle(ou + ' réglé'); await J.touche('#outils .or'); await J.pause(300); continue;
    }
    if (e.lignes) { await J.touche('[data-ligne="2"]'); await faute(J, ou, function () { return J.touche('#outils .or'); }); await J.touche('[data-ligne="2"]'); for (var g of e.lignes) await J.touche('[data-ligne="' + g + '"]'); await J.controle(ou + ' coché'); await J.touche('#outils .or'); await J.pause(300); continue; }
    if (e.bon) {
      var c = e.c[e.bon[0]]; if (!c) { await J.pause(400); e = await lire(J); c = e.c && e.c[e.bon[0]]; if (!e.bon) continue; if (!J.verifie(c, ou + ' : ' + e.bon[0] + ' ne peut pas être touché')) throw new Error('mission ' + (m + 1) + ' bloquée'); }
      if (!erreurs[e.texte]) { var f = Object.keys(e.c).filter(function (n) { return e.bon.indexOf(n) < 0 && e.c[n]; })[0]; if (f) { erreurs[e.texte] = 1; await faute(J, ou, function () { return J.point(e.c[f].x, e.c[f].y); }); await J.pause(300); continue; } }
      await J.pause(210); await J.point(c.x, c.y); await J.pause(300); continue;
    }
    var s = await sonder(J); if (s.dir) bouge = Date.now(); await geste(J, s, e.texte, ou, vus);
  }
}
async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + (age === 4 ? 4 : 7) + '"]'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'les missions'); J.verifie(await J.eval(function () { return [].map.call(document.querySelectorAll('.marche'), function (b) { return b.textContent; }).join(''); }) === '★12345', 'les six marches ne sont pas montrées'); await J.touche('.marche[data-marche="' + age + '"]'); J.verifie(await J.eval(function (a) { return +document.body.dataset.serie === a; }, age), 'la série ' + age + ' ne s’ouvre pas'); if (age <= 7) { await J.pause(200); J.verifie((await J.dit()).length > 10, 'la liste des missions n’est pas annoncée'); } }
async function partie(J, age) {
  await J.controle('accueil'); await choisir(J, age); await J.controle('missions'); var N = await J.eval(function (a) { return __jeu.MISSIONS[a].length; }, age); await J.touche('.carte[data-i="0"]');
  for (var m = 0; m < N; m++) {
    if (m === 2) { await J.attendre(function () { return __jeu.etat.ecran === 'jeu' && document.getElementById('texte').textContent; }, null, 'la mission 3'); await J.recharger(); J.verifie(await J.eval(function (a) { var e = __jeu.etat; return e.ecran === 'jeu' && e.i === 2 && e.age === a; }, age), 'le rechargement ne reprend pas dans la mission en cours'); await J.pause(400); await J.reecoute('#redire', 'après rechargement'); await J.touche('#versPlan'); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte .ok').length; }) === 2, 'les missions réussies ne sont pas retrouvées après rechargement'); await J.touche('.carte[data-i="2"]'); }
    await J.marque(); await mission(J, m); J.defis++; await J.pause(300); await J.consigne('#finTxt', 'fin m' + (m + 1), .6); await J.controle('fin m' + (m + 1)); J.verifie(await J.voit('#paquet'), 'pas de paquet de cartes');
    if (!m && age === 4) await J.reecoute('#redire', 'fin de mission');
    if (m === 2) { await J.touche('#finPlan'); await J.touche('#changerAge'); await choisir(J, age === 4 ? 7 : 4); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte .ok').length; }) === 0, 'les missions d’un âge passent à l’autre'); await J.touche('.carte[data-i="0"]'); await J.pause(1500); await J.touche('#versPlan'); await J.touche('#changerAge'); await choisir(J, age); await J.touche('.carte[data-i="3"]'); }
    else if (m < N - 1) await J.touche('#finSuite');
  }
  J.verifie(/toutes les missions/.test(await J.texte('#finTitre')), 'la fin de toutes les missions n’est pas fêtée'); await J.touche('#finPlan'); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte .ok').length; }) === N, 'des missions réussies ne sont pas gardées'); await J.controle('missions faites'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-egypte', en3d: true, vitesse: 5, pret: function () { return window.__jeu && /accueil|plan|jeu/.test(__jeu.etat.ecran); }, partie: partie });
