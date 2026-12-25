// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée, puis des étapes jouées au doigt, avec une erreur voulue de temps en temps.
'use strict';
function etat(J) { return J.eval(function () { var j = window.__jeu, e = j.etat, q = e.q; return { serie: e.serie, faits: e.faits, iq: e.iq, occupe: e.occupe, lu: !!e.lu, q: q && { type: q.type, etape: q.etape, id: q.x && q.x.id || '', enigme: !!q.enigme, aide: q.x ? q.x.aide : '', c: q.x && q.x.c || null, animal: q.s && q.s.animal, avec: q.s && q.s.avec, le: q.s && q.s.le, lieu: q.type === 'mots' || q.type === 'suite' || q.type === 'paire' ? null : j.lieuCible(q), code: q.code || '' }, carte: !document.querySelector('#voile-carte').hidden, fin: !document.querySelector('#final').hidden }; }); }
// tout ce qu'il faut lire et toucher est entier dans le carnet, sans le faire défiler
async function entier(J, nom) {
  var l = await J.eval(function () {
    var p = document.querySelector('#carnet').getBoundingClientRect(), r = [];
    [].forEach.call(document.querySelectorAll('#consigne, #figure, #reponses button, #indices li, #btn-aide, #btn-dire'), function (e) { var b = e.getBoundingClientRect(); if (b.width && (b.top < p.top - 1 || b.bottom > p.bottom + 1 || b.left < p.left - 1 || b.right > p.right + 1 || b.bottom > innerHeight + 1)) r.push((e.id || e.textContent).slice(0, 30)); });
    var b = document.querySelector('#carnet'); if (b.scrollHeight > b.clientHeight + 2) r.push('le carnet défile de ' + (b.scrollHeight - b.clientHeight)); var g = document.querySelector('#globe-zone').getBoundingClientRect(); if (Math.min(g.width, g.height) < (document.body.dataset.q === 'globe' ? 230 : 110)) r.push('globe trop petit : ' + Math.round(g.width) + 'x' + Math.round(g.height)); return r;
  });
  J.verifie(!l.length, 'coupé (' + nom + ') : ' + l.join(', ')); await J.controle(nom);
}
async function toucherLieu(J, l) {
  await J.eval(function (l) { window.__jeu.vue.lam = l.lon; window.__jeu.vue.phi = Math.max(-72, Math.min(72, l.lat)); window.__jeu.forcer(); }, l); await J.pause(200);
  var p = await J.eval(function (l) { var p = window.__jeu.projeter(l.lat, l.lon), r = document.querySelector('#globe').getBoundingClientRect(); return { x: r.left + p.x, y: r.top + p.y }; }, l); await J.page.touchscreen.tap(p.x, p.y);
}
function reponse(J, nom) { return J.page.locator('#reponses button[data-nom="' + nom.replace(/"/g, '\\"') + '"]').tap({ force: true }); }
async function pose(J, avant) { await J.attendre(function (a) { var j = window.__jeu.etat; return !j.occupe && !j.lu && j.q && j.iq !== a; }, avant, 'la question suivante', 20000); await J.pause(1100); }
// à trois ans, le globe se tourne tout seul : on touche l'animal quand il ne bouge plus
async function immobile(J) {
  await J.eval(function () { window.__ici = null; });
  await J.attendre(function () {
    var ici = [].map.call(document.querySelectorAll('.pastille'), function (p) { var r = p.getBoundingClientRect(); return Math.round(r.left) + ',' + Math.round(r.top); }).join(' '), t = Date.now();
    if (window.__ici !== ici) { window.__ici = ici; window.__depuis = t; return false; } return t - window.__depuis > 600;
  }, null, 'le globe arrêté', 10000);
}
async function question(J, e, rate) {
  if (e.serie === 3) await immobile(J);
  var q = e.q, nom = (q.enigme ? 'enigme' : q.id || q.type) + '-' + (q.etape + 1); await entier(J, nom);
  if (rate) {
    if (q.type === 'mots') await reponse(J, q.c[2]); else if (q.type === 'suite') await reponse(J, q.c[1]);
    else if (q.type === 'paire') { await J.page.locator('#reponses button:not([data-nom="' + q.le + '"])').tap({ force: true }); }
    else if (q.type === 'animal') await J.page.locator('.pastille:not([aria-label="' + q.le + '"])').first().tap({ force: true });
    else await toucherLieu(J, q.code === 'AF' || q.lieu && Math.abs(q.lieu.lon - 25) < 25 ? { lat: 62, lon: 100 } : { lat: 0, lon: 22 });
    await J.pause(700); await entier(J, nom + ' erreur');
    if (q.aide && !q.enigme) { var h = await J.eval(function () { return document.querySelector('#indices').textContent; }); J.verifie(h.indexOf(q.aide) >= 0, 'l’erreur est expliquée (' + nom + ')'); }
    if (q.type === 'paire') J.verifie(await J.eval(function () { return !!document.querySelector('#reponses .cible'); }), 'la bonne image brille');
  }
  if (rate && e.serie === 3 && q.type === 'animal') { await J.attendre(function () { return window.__jeu.etat.montre; }, null, 'le jeu montre la réponse', 10000); await immobile(J); }      // après une erreur, le globe tourne vers la réponse
  if (q.type === 'mots') await reponse(J, q.c[0]); else if (q.type === 'suite') for (var c of q.c) { await reponse(J, c); await J.attendre(function (n) { return document.querySelector('#reponses button.pris[data-nom="' + n + '"]'); }, c, 'réponse prise : ' + c, 5000); }
  else if (q.type === 'paire') await reponse(J, q.le); else if (q.type === 'animal') { if ((await etat(J)).serie !== 3) { await J.eval(function (l) { var j = window.__jeu; j.tourner(l.lat, l.lon, 1, 0); return new Promise(function (fin) { requestAnimationFrame(function () { requestAnimationFrame(function () { requestAnimationFrame(fin); }); }); }); }, q.lieu); await J.pause(300); } await J.page.locator('.pastille[aria-label="' + q.le + '"]').tap({ force: true }); }
  else if (q.type === 'maison') await J.page.locator('.pastille[aria-label="la maison"]').tap({ force: true }); else await toucherLieu(J, q.lieu);
  await J.pause(300); var f = await etat(J); J.verifie(f.lu || f.occupe || f.iq !== e.iq, 'la bonne réponse est prise (' + nom + ')');
  if (f.lu) { await J.pause(400); await entier(J, nom + ' bien'); await J.clic('#btn-aide'); }
}
// joue n étapes (ou jusqu'à la fin)
async function etapes(J, n, sansErreur) {
  var debut = (await etat(J)).q.etape, k = 0;
  for (var t = 0; t < 90; t++) {
    var e = await etat(J); if (e.fin || e.q.etape >= debut + n) return;
    await question(J, e, !sansErreur && k++ % 3 === 0);
    await J.attendre(function (a) { var j = window.__jeu.etat; return !document.querySelector('#final').hidden || !document.querySelector('#voile-carte').hidden || !j.occupe && !j.lu && j.iq !== a; }, e.iq, 'la suite de la question ' + e.iq, 25000); e = await etat(J); if (e.fin) return;
    if (e.carte) { await J.pause(900); await J.controle('carte ' + (e.q.etape + 1)); J.note('étape ' + (e.q.etape + 1)); var a = e.iq; await J.clic('#carte-ok'); await pose(J, a); } else await pose(J, -1);
  }
}
function crans(J) { return J.eval(function () { var c = JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}'); return c['jeu-tour-du-monde'] || [0, 0]; }); }
function memoire(J) { return J.eval(function () { return JSON.parse(localStorage.getItem('noel-autour-du-monde') || '{}'); }); }
async function partir(J, porte) { await J.clic('.choix-age[data-age="' + porte + '"]'); await J.pause(300); await J.controle('accueil choisi'); await J.clic('#btn-partir'); await J.pause(1600); }
module.exports = {
  pret: function () { return !!window.__jeu; }, tolere: /Natural Earth|NASA Blue Marble/,
  partie: async function (J, age) {
    var porte = age <= 5 ? 4 : 7, serie = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age], debut = { 3: 0, 5: 1, 7: 0, 9: 0, 12: 9 }[age], nb = { 3: 9, 5: 2, 7: 2, 9: 2, 12: 9 }[age];
    J.verifie(!(await J.eval(function () { return window.__jeu.verifier(); })).length, 'positions'); await J.controle('accueil'); await partir(J, porte);
    var e = await etat(J); J.verifie(e.serie === serie && e.q.etape === debut, age + ' ans : bon départ ' + JSON.stringify([e.serie, e.q.etape])); J.note('voyage ' + e.serie + ', étape ' + (e.q.etape + 1));
    if (age === 9 && J.taille[0] === 844) nb = 3;
    await etapes(J, nb); var a = await crans(J); J.verifie(a[1] >= nb && a[1] < 60, 'les réponses comptent (' + a + ')');
    var m = await memoire(J); e = await etat(J);
    if (e.fin) { await J.pause(4000); await J.controle('fin'); J.verifie(m['fini' + serie] === true && m['p' + serie] === 0, 'le voyage fini est gardé'); J.verifie(!!m['v' + serie], 'étapes gardées'); }
    else { J.verifie(m['p' + serie] === debut + nb && m['t' + serie].length === nb, 'le voyage est gardé ' + JSON.stringify(m)); await J.clic('#btn-album'); await J.pause(300); await J.controle('album'); }
    if (age === 9) {      // la série d'avant reste là ; puis les autres étapes, par un départ plus loin
      await J.clic('#album-accueil'); await J.pause(400); await J.clic('.choix-age[data-age="7"]'); await J.clic('#autre-voyage'); await J.pause(200); await J.controle('voyage d’avant'); await J.clic('#btn-partir'); await J.pause(900); J.verifie((await etat(J)).serie === 7, 'le voyage d’avant s’ouvre');
      var saut = { 390: 3, 844: 5, 1024: 7 }[J.taille[0]]; await J.eval(function (n) { var k = 'noel-autour-du-monde', o = JSON.parse(localStorage.getItem(k)); o.p9 = n; localStorage.setItem(k, JSON.stringify(o)); }, saut); await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await partir(J, 7); J.verifie((await etat(J)).q.etape === saut, 'le voyage reprend à l’étape ' + (saut + 1)); await etapes(J, 2);
    }
    if (age === 12) {     // refait, un voyage ne compte plus ; et les étapes sautées sont là
      var n = (await crans(J))[1]; await J.clic('#final-rejouer'); await J.pause(500); await partir(J, 7); e = await etat(J); J.verifie(e.serie === 9 && e.q.etape === 0, 'on repart du début'); await etapes(J, 1, true); await J.pause(9000); J.verifie((await crans(J))[1] === n, 'un voyage refait ne compte pas');
    }
    if (age === 5) {      // cinq ans, mais un niveau de dix et demi : le grand tour, et tout s'écoute
      await J.eval(function () { var k = 'joueurs-crans-essai1', c = JSON.parse(localStorage.getItem(k)); c['jeu-tour-du-monde'] = [10.4, 30, 0, '7']; localStorage.setItem(k, JSON.stringify(c)); }); await J.vivant();
      await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic('.choix-age[data-age="7"]'); await J.eval(function () { __voix.dit.length = 0; }); await J.clic('#btn-partir'); await J.pause(1600); e = await etat(J); J.verifie(e.serie === 9 && e.q.etape === 4, 'niveau 10,4 : étape 5 ' + JSON.stringify(e));
      await J.eval(function () { var j = window.__jeu.etat; if (!document.querySelector('#album-timbres [data-aller]')) throw new Error('étapes sautées absentes'); }); await J.clic('#btn-album'); await J.pause(300); await J.controle('album étapes sautées'); await J.clic('#album-timbres [data-aller="2"]'); await J.pause(1500); e = await etat(J); J.verifie(e.q.etape === 2, 'on revient à une étape sautée');
      await J.pause(3000); var dit = (await J.dit()).join(' | '), t = await J.eval(function () { return document.querySelector('#consigne').textContent.replace(/\s+/g, ' '); }); J.verifie(dit.indexOf(t.slice(0, 25)) >= 0 && /Inde : /.test(dit), 'la question et le tableau sont dits : ' + dit); if (e.q.c) J.verifie(e.q.c.every(function (x) { return dit.indexOf(x.replace(/\s/g, ' ')) >= 0; }), 'les réponses sont dites : ' + dit);
      await etapes(J, 1); J.verifie((await etat(J)).q.etape === 4, 'puis on reprend à l’étape 5');
    }
  }
};
