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
  console.log(faits + ' contrôles, ' + (rates ? rates + ' ÉCHEC(S)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
