#!/usr/bin/env node
// node jeu-3d-dinos/verifier.js : contrôle les missions sans navigateur : une seule bonne réponse, la vraie taille et la vraie période des animaux,
// tous les os à poser présents dans les modèles, textes. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé « ' + t + ' »'); }
function noms(id) { var b = fs.readFileSync(path.join(__dirname, 'modeles', id + '.glb')); var j = JSON.parse(b.toString('utf8', 20, 20 + b.readUInt32LE(12))); return { noeuds: j.nodes.map(function (n) { return n.name; }), gestes: (j.animations || []).map(function (a) { return a.name; }) }; }
(async function () {
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees.js')).toString('base64')), ids = Object.keys(D.ANIMAUX), periodes = D.PERIODES.map(function (p) { return p.cle; });
  // longueurs admises, en mètres (ptéranodon : du bec à la queue, ailes repliées à part)
  var LONG = { triceratops: 8.5, trex: 12, diplodocus: 26, stegosaure: 7, pteranodon: 2.5, plateosaure: 7 }, G = {};
  D.PERIODES.forEach(function (p) { texte(p.nom, p.cle); texte(p.dates, p.cle); });
  ids.forEach(function (id) {
    var a = D.ANIMAUX[id]; ['nom', 'le', 'indice', 'quand'].forEach(function (k) { texte(a[k], id + '.' + k); }); ok(periodes.indexOf(a.periode) >= 0, id + ' : période inconnue');
    var p = D.PERIODES[periodes.indexOf(a.periode)], ma = +(a.quand.match(/(\d+)( à \d+)? millions/) || [])[1], b = p.dates.match(/\d+/g).map(Number); ok(ma <= b[0] && ma >= b[1], id + ' : ' + ma + ' millions d’années ne tombe pas au ' + p.nom); ok(a.quand.indexOf(p.nom) > 0, id + ' : la phrase ne nomme pas le ' + p.nom);
    G[id] = noms(id); ok(G[id].noeuds.indexOf('animal') >= 0, id + ' : modèle sans animal'); ['repos', 'marche'].forEach(function (g) { ok(G[id].gestes.indexOf(g) >= 0, id + ' : pas de mouvement ' + g); });
  });
  function options(l, ou) { ok(l.filter(function (o) { return o.ok; }).length === 1, ou + ' : il faut une bonne réponse et une seule'); ok(l.length > 1 && new Set(l.map(function (o) { return o.t; })).size === l.length, ou + ' : réponses en double'); l.forEach(function (o) { texte(o.t, ou); if (!o.ok) texte(o.non, ou + ', explication'); }); }
  [4, 7].forEach(function (age) {
    ok(D.MISSIONS[age].length === D.SALLES[age].length * 4, age + ' ans : quatre missions par salle'); D.SALLES[age].forEach(function (s) { texte(s.nom, 'salle'); texte(s.quoi, 'salle'); });
    D.MISSIONS[age].forEach(function (m, i) {
      ok(m.ico, 'mission sans image'); ok(m.etapes.length, 'mission vide');
      m.etapes.forEach(function (e, n) {
        var ou = age + ' ans, mission ' + (i + 1) + ', étape ' + (n + 1);
        if (e.t === 'monte') {
          var a = D.ANIMAUX[e.a]; if (!ok(a, ou + ' : animal inconnu')) return; texte(a['vie' + age], ou); ok(a['faits' + age].length >= 2, ou + ' : fiche'); a['faits' + age].forEach(function (f) { texte(f[1], ou + ', fiche'); }); ok(a.vol || a.jambe && a.pas, ou + ' : marche');
          var os = G[e.a].noeuds.filter(function (x) { return /^os_/.test(x); }).map(function (x) { return x.slice(3); }), pris = [].concat.apply([], D.groupes(e.a, age).map(function (g) { texte(g.nom, ou); return g.membres; }));
          ok(new Set(pris).size === pris.length, ou + ' : un os dans deux morceaux'); pris.forEach(function (p) { ok(os.indexOf(p) >= 0, ou + ' : os absent du modèle, ' + p); }); os.forEach(function (p) { ok(pris.indexOf(p) >= 0, ou + ' : os jamais posé, ' + p); });
        } else if (e.t === 'touche') e.manches.forEach(function (M, k) {
          var o = ou + ', manche ' + (k + 1); texte(M.q, o); texte(M.bravo, o); ok(M.animaux.filter(function (x) { return x === M.cible; }).length === 1 && new Set(M.animaux).size === M.animaux.length && M.animaux.every(function (x) { return D.ANIMAUX[x]; }), o + ' : la cible doit être là une seule fois');
          if (M.echelle === 'vraie') M.animaux.forEach(function (x) { if (x !== M.cible) ok(/plus grand/.test(M.q) ? LONG[M.cible] > LONG[x] : LONG[M.cible] < LONG[x], o + ' : mauvaise taille'); }); else if (/vole/.test(M.q)) ok(D.ANIMAUX[M.cible].vol && M.animaux.filter(function (x) { return D.ANIMAUX[x].vol; }).length === 1, o + ' : un seul vole'); else ok(M.q.indexOf(D.ANIMAUX[M.cible].le) > 0, o + ' : la question ne nomme pas la cible');
        }); else if (e.t === 'choix') e.manches.forEach(function (M, k) {
          var o = ou + ', question ' + (k + 1); texte(M.q, o); texte(M.bravo, o); ok(['crane', 'animal', 'taille'].indexOf(M.scene.t) >= 0 && D.ANIMAUX[M.scene.a], o + ' : scène'); options(M.options, o);
          if (M.scene.t === 'crane') { var bon = M.options.filter(function (x) { return x.ok; })[0].t, d = D.ANIMAUX[M.scene.a].dents; ok(({ 'Des plantes': /plantes/, 'De la viande': /viande/, 'Des poissons': /poissons/ })[bon].test(d), o + ' : « ' + bon + ' » ne va pas avec « ' + d + ' »'); }
        }); else if (e.t === 'frise') { ok(new Set(e.animaux).size === e.animaux.length && e.animaux.every(function (x) { return D.ANIMAUX[x]; }), ou + ' : animaux'); periodes.forEach(function (p) { ok(e.animaux.some(function (x) { return D.ANIMAUX[x].periode === p; }), ou + ' : personne au ' + p); }); }
        else if (ok(e.t === 'fouille', ou + ' : sorte inconnue')) { texte(e.q, ou); texte(e.bravo, ou); options(e.options.map(function (x) { return { t: D.ANIMAUX[x].nom, ok: x === e.a, non: e.non }; }), ou); ok(G[e.a].noeuds.indexOf('os_crane') >= 0, ou + ' : pas de crâne'); }
      });
    });
  });
  // ---- la série difficile : réponses recalculées ici, sans se servir de donnees9.js
  var N = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees9.js')).toString('base64')), M = N.M9;
  ok(M.length === 8 && N.SALLES9.length === 2, 'série difficile : huit missions, deux salles'); N.SALLES9.forEach(function (s) { texte(s.nom, 'salle'); texte(s.quoi, 'salle'); });
  M.forEach(function (m, i) { ok(m.ico, 'image'); m.etapes.forEach(function (e, n) {
    var ou = 'série difficile, mission ' + (i + 1) + ', étape ' + (n + 1); if (e.scene) ok(['crane', 'animal', 'taille'].indexOf(e.scene.t) >= 0 && D.ANIMAUX[e.scene.a], ou + ' : scène');
    if (e.t === 'choix') e.manches.forEach(function (q) { texte(q.q, ou); texte(q.bravo, ou); ok(q.options.length === 3 && D.ANIMAUX[q.scene.a], ou); options(q.options, ou); });
    else if (e.t === 'chaine') { ok(e.cartes.length === 4 && new Set(e.cartes.map(function (c) { return c.t; })).size === 4, ou); texte(e.q, ou); texte(e.bravo, ou); e.cartes.forEach(function (c) { texte(c.t, ou); texte(c.aide, ou); ok(c.t.length <= 50, ou + ' : carte trop longue, ' + c.t); }); }
    else if (e.t === 'regle') { texte(e.q, ou); texte(e.bravo, ou); ok(e.val !== e.bon && (e.bon - e.min) % e.pas === 0 && e.bon < e.max && (e.val - e.min) % e.pas === 0, ou + ' : bonne valeur hors du curseur'); for (var v = e.min; v <= e.max; v += e.pas) if (v !== e.bon) texte((v < e.bon ? e.moins : e.plus)(v), ou + ' à ' + v); }
    else if (e.t === 'ligne') { texte(e.q, ou); texte(e.bravo, ou); ok(D.ANIMAUX[e.a] && e.bon % 2 === 0 && e.val % 2 === 0 && e.val !== e.bon, ou); for (v = 2; v <= 250; v += 2) if (v !== e.bon) { var t = (v > e.bon ? e.tot : e.tard)(v); texte(t, ou + ' à ' + v); ok(!/ -\d| 0 /.test(t), ou + ' : « ' + t + ' »'); } var ma = +(D.ANIMAUX[e.a].quand.match(/(\d+)( à \d+)? millions/) || [])[1]; ok(ma === e.bon, ou + ' : le jeu dit ' + ma + ' ailleurs'); }
    else ok(false, ou + ' : sorte inconnue');
  }); });
  var bonne = function (m, n) { return parseFloat(M[m].etapes[n].manches[0].options.filter(function (o) { return o.ok; })[0].t.replace(/[^\d,]/g, '').replace(',', '.')); }, bon = function (m, n) { return M[m].etapes[n].bon; };
  ok(bon(0, 0) === LONG.trex && bonne(0, 1) === 1200 / 40, 'tyrannosaure et maquette'); ok(bon(1, 0) === 4 * 85 && Math.abs(bon(1, 0) / 100 - D.ANIMAUX.trex.jambe) < .1, 'hanche, et la patte du modèle'); ok(bonne(1, 1) === 15 * 2 / 20, 'vitesse');
  ok(bon(2, 0) === LONG.diplodocus && bonne(2, 1) === Math.round(365 / 35), 'diplodocus et ses dents'); ok(bon(3, 1) === 25 * 10000, 'couches'); ok(bon(4, 0) === 150 + 60 && bon(4, 1) === 150 - 82 && 68 < 82, 'frise');
  ok(bon(5, 0) === 230 / 2 && bonne(5, 1) === 300000 / 2e6 * 10, 'ruban du temps'); ok(bonne(6, 1) === 230 - 66 && Math.abs(164 / .3 / 500 - 1) < .15, 'durée'); ok(bonne(7, 0) === 100 / 20, 'astéroïde'); ok(!/4 ans|7 ans/.test(JSON.stringify(M)), 'aucun âge affiché');
  console.log(faits + ' contrôles, ' + (rates ? rates + ' ÉCHEC(S)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
