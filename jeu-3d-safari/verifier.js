#!/usr/bin/env node
// node jeu-3d-safari/verifier.js : contrôle les missions sans navigateur : chaque photo est réalisable (le bon animal existe et vit là où on l'annonce),
// une seule bonne réponse, une explication pour chaque erreur possible, textes. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé « ' + t + ' »'); }
(async function () {
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees.js')).toString('base64')), jeu = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8'), ids = D.ANIMAUX.map(function (a) { return a.id; }), vus = {};
  ok(new Set(ids).size === ids.length, 'deux animaux ont le même identifiant'); ok(D.ALBUM.length === 14, 'l’album compte ' + D.ALBUM.length + ' animaux (« 14 » est écrit dans le jeu)'); ok(D.MILIEUX.length === 4, 'quatre milieux');
  D.ANIMAUX.forEach(function (a) { ['nom', 'le', 'du', 'un', 'signe', 'verbe', 'cri'].forEach(function (k) { texte(a[k], a.id + '.' + k); }); ok(D.MILIEUX[a.milieu], a.id + ' : milieu inconnu'); ok(jeu.indexOf("case '" + a.id + "'") > 0, a.id + ' : pas de cri'); if (a.bebe) ok(ids.indexOf(a.bebe) >= 0, a.id + ' : parent inconnu'); else ['classe', 'mange', 'fait'].forEach(function (k) { texte(a[k], a.id + '.' + k); }); });
  var H = D.ANIMAUX.filter(function (a) { return a.histoire; }); ok(H.length >= 3, 'trois histoires au moins'); H.forEach(function (a) { var h = a.histoire; texte(h.q, a.id + ' histoire'); texte(h.puis, a.id + ' suite'); ok(/\?$/.test(h.q), a.id + ' : une histoire commence par une question'); ok(h.r.length === 3 && new Set(h.r).size === 3, a.id + ' : trois réponses'); if (h.lien) { texte(h.lien[1], a.id + ' lien'); ok(fs.existsSync(path.join(__dirname, h.lien[0].split('#')[0], 'index.html')), a.id + ' : le jeu relié n’existe pas'); } });
  [4, 7].forEach(function (age) {
    ok(D.MISSIONS[age].length >= 8, age + ' ans : missions');
    D.MISSIONS[age].forEach(function (m, i) {
      texte(m.titre, age + ' ans, mission ' + (i + 1)); ok(m.etapes.length, 'mission vide');
      m.etapes.forEach(function (e, n) {
        var ou = age + ' ans, mission ' + (i + 1) + ', étape ' + (n + 1); texte(e.dire, ou); texte(e.apres, ou); ok(e.lieu == null || D.MILIEUX[e.lieu], ou + ' : milieu inconnu'); if (e.vedette) ok(D.A[e.vedette] && D.A[e.vedette].milieu === e.lieu, ou + ' : ' + e.vedette + ' ne vit pas là'); if (e.image) ok(D.A[e.image], ou + ' : image inconnue');
        if (e.t === 'photo') {
          var bons = ids.filter(function (x) { return e.bon(x); }); ok(bons.length > 0 && bons.length < ids.length, ou + ' : aucun animal ne convient, ou tous'); texte(e.indice, ou);
          if (e.lieu != null) ok(bons.every(function (x) { return D.A[x].milieu === e.lieu; }), ou + ' : le bon animal ne vit pas dans le milieu annoncé');
          if (e.cri) ok(bons.indexOf(e.cri) >= 0, ou + ' : le cri n’est pas celui du bon animal'); if (e.montre) ok(bons.indexOf(e.montre) >= 0, ou + ' : l’image montrée n’est pas le bon animal'); if (e.empreinte) ok(new RegExp('\\b' + e.empreinte + ": '<svg").test(jeu), ou + ' : empreinte ' + e.empreinte + ' absente');
          bons.forEach(function (x) { vus[x] = 1; });
          if (typeof e.non === 'function') ids.forEach(function (x) { if (!e.bon(x)) texte(e.non(x), ou + ', erreur ' + x); }); else Object.keys(e.non || {}).forEach(function (k) { ok(D.A[k] && !e.bon(k), ou + ' : explication pour ' + k); texte(e.non[k], ou); });
        } else if (e.t === 'choix') {
          ok(e.options.filter(function (o) { return o.ok; }).length === 1, ou + ' : il faut une bonne réponse et une seule'); ok(new Set(e.options.map(function (o) { return o.txt || o.animal; })).size === e.options.length && e.options.length > 1, ou + ' : réponses en double');
          e.options.forEach(function (o) { ok(o.txt || D.A[o.animal], ou + ' : réponse vide'); if (!o.ok) texte(o.pourquoi, ou + ' explication'); });
        } else if (ok(e.t === 'ordre', ou + ' : sorte inconnue')) ok(new Set(e.chaine).size === e.chaine.length && e.chaine.length >= 3, ou + ' : chaîne');
      });
    });
  });
  console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
