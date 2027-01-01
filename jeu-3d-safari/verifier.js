#!/usr/bin/env node
// node jeu-3d-safari/verifier.js : contrôle les missions sans navigateur : chaque photo est réalisable (le bon animal existe et vit là où on l'annonce),
// une seule bonne réponse, une explication pour chaque erreur possible, textes. Les grandes enquêtes (grands.js) : chaque réponse est recalculée ici, à
// partir de ce que la scène montre (les bêtes posées, les empreintes, les règles, les croisements), sur des centaines de tirages à chaque niveau. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé « ' + t + ' »'); }
// ---------------------------------------------------------------- les grandes enquêtes
var TIRAGES = 120;
function nombres(t) { return (t.replace(/\u00a0/g, '').match(/\d+(,\d+)?/g) || []).map(function (x) { return +x.replace(',', '.'); }); }
function egal(a, b) { return Math.abs(a - b) < 1e-9; }
// le plus court chemin refait autrement : distances par vagues, sans la fonction du jeu
function distances(de, fermes, cols, rangs) { var D = {}, k = function (x, y) { return x + ',' + y; }, F = fermes.map(function (p) { return k(p[0], p[1]); }), ch = true; D[k(de[0], de[1])] = 0; while (ch) { ch = false; for (var x = 0; x < cols; x++) for (var y = 0; y < rangs; y++) { if (F.indexOf(k(x, y)) >= 0) continue; [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) { var v = D[k(x + d[0], y + d[1])]; if (v !== undefined && !(D[k(x, y)] <= v + 1)) { D[k(x, y)] = v + 1; ch = true; } }); } } return D; }
function dansCarre(g, i, b) { var u = (i % g.cols - (g.cols - 1) / 2) * g.cote, v = (Math.floor(i / g.cols) - (g.rangs - 1) / 2) * g.cote; return Math.abs(b.u - u) < g.cote / 2 && Math.abs(b.v - v) < g.cote / 2; }
function combien(l, id) { return l.filter(function (b) { return b.id === id; }).length; }
var REFAIT = {
  troupeau: function (q, s) {
    var N = s.grille.cols * s.grille.rangs, c = s.clair.map(function (i) { return s.betes.filter(function (b) { return dansCarre(s.grille, i, b); }).length; }), t = c.reduce(function (a, b) { return a + b; }, 0);
    ok(s.betes.every(function (b) { for (var n = 0, i = 0; i < N; i++) if (dansCarre(s.grille, i, b)) n++; return n === 1; }), 'troupeau : une bête sur une ligne');
    if (q.d.k === 'un') return c[0] * N; if (q.d.k === 'plusieurs') return t / c.length * N; if (q.d.k === 'ecart') return Math.abs(t / c.length * N - s.betes.length);
  },
  dejavus: function (q, s) { var r = s.betes.filter(function (b) { return b.marque; }).length, C = s.betes.length; if (q.d.k === 'revus') return r; if (q.d.k === 'total') return nombres(q.lignes[0][1])[0] * C / r;
    if (q.d.k === 'part') q.rep.forEach(function (x) { var n = nombres(x[0]); ok(egal(n[0] / n[1], r / C) === (x[1] === ''), 'déjà vus : la part ' + x[0] + ' pour ' + r + '/' + C); }); },
  soif: function (q, s) { var a = combien(s.betes, 'elephant'), j = combien(s.betes, 'elephanteau'), A = q.d.A, J = q.d.J, jour = a * A + j * J; ok(A >= 150 && A <= 200, 'soif : un adulte boit 150 à 200 L (voir sources.md)'); if (q.d.k === 'jour') { ok(nombres(q.lignes[0][1])[0] === A && nombres(q.lignes[1][1])[0] === J, 'soif : les lignes'); return jour; } if (q.d.k === 'duree') { ok(nombres(q.lignes[0][1])[0] === jour, 'soif : un jour'); return nombres(q.lignes[1][1])[0] / jour; } return nombres(q.dit)[0] * nombres(q.lignes[0][1])[0] * 7; },
  carte: function (q, s) {
    var c = s.carte, a = distances(c.camp, c.fermes, s.grille.cols + 1, s.grille.rangs + 1)[c.puits.join()], b = distances(c.puits, c.fermes, s.grille.cols + 1, s.grille.rangs + 1)[c.oasis.join()], L = a + b, n = nombres(q.dit);
    if (q.d.k === 'route') { ok(distances(c.camp, c.fermes.concat([c.oasis]), s.grille.cols + 1, s.grille.rangs + 1)[c.puits.join()] === a, 'carte : il faudrait passer par l’oasis avant le puits'); ok(q.bon === L, 'carte : le plus court fait ' + L + ', pas ' + q.bon); return; } if (q.d.k === 'km') { ok(nombres(q.lignes[0][1])[0] === L, 'carte : côtés'); return L * n[0]; }
    if (q.d.k === 'heures') { var km = nombres(q.lignes[0][1])[0]; return n.length === 1 ? km / n[0] : km - n[0] * n[1]; } return n[0] / n[1] * n[2];
  },
  ombre: function (q, s) { if (q.t !== 'calcul') return; var l = q.lignes.map(function (x) { return nombres(x[1])[0]; }), o = s.ombre, k = o.m ? 100 : 1; ok(l[0] * k === o.b && l[1] * k === o.ob && l[2] * k === o.oh, 'ombre : les lignes ne disent pas la scène'); ok(egal(o.ob / o.b, o.oh / o.h), 'ombre : deux soleils'); return l[2] * l[0] / l[1]; },
  pistes: function (q, s) {
    if (q.t === 'ordre') {   // à chaque loupe, deux empreintes se touchent et celle du dessus vient du passant le plus tardif
      var n = q.ordre.length; ok(s.loupes.length === n * (n - 1) / 2, 'pistes : toutes les paires ne se croisent pas'); var vu = {};
      s.loupes.forEach(function (c) { var l = s.traces.filter(function (t) { return Math.hypot(t.u - c[0], t.v - c[1]) < .05; }).sort(function (a, b) { return a.z - b.z; }); if (!ok(l.length === 2 && l[0].z < l[1].z, 'pistes : ' + l.length + ' empreintes sous la loupe')) return; ok(q.ordre.indexOf(l[0].qui) < q.ordre.indexOf(l[1].qui), 'pistes : ordre contraire au croisement'); vu[l[0].qui + l[1].qui] = 1; });
      ok(Object.keys(vu).length === n * (n - 1) / 2, 'pistes : l’ordre ne se déduit pas'); return;
    }
    if (q.d.k === 'pas') { var u = s.traces.map(function (t) { return t.u; }), r = s.regles[0]; ok(egal(r[2] - r[0], u[u.length - 1] - u[0]), 'pistes : le mètre ne va pas d’un bout à l’autre'); return Math.round((r[2] - r[0]) / (u.length - 1) * nombres(q.lignes[0][1])[0] * 1000) / 1000; }
    var j = s.traces.filter(function (t) { return t.qui === 'jaguar'; }); ok(j.every(function (t) { return !t.pluie; }) && s.traces.some(function (t) { return t.pluie; }), 'pistes : les gouttes'); var h = nombres(q.dit), bonne = q.rep.filter(function (x) { return !x[1]; })[0][0]; ok(h[1] - h[0] === 1 ? /moins d’une heure/.test(bonne) : nombres(bonne)[0] === h[1] - h[0], 'pistes : la durée');
  },
  course: function (q, s) {
    if (s.points && q.d.k === 'vitesse') { var p = s.points.map(function (x) { return x[0]; }); p.slice(1).forEach(function (x, i) { ok(egal(x - p[i], p[1] - p[0]), 'course : points irréguliers'); }); ok(egal(s.regles[0][0], p[0]) && egal(s.regles[0][2], p[p.length - 1]), 'course : la règle'); return p[1] - p[0]; }
    if (q.d.k === 'heure') return nombres(q.lignes[0][1])[0] * 60; var P = s.poursuite, T = P.G / (P.lion - P.z); if (q.d.k === 'rattrape') { var n = q.lignes.map(function (x) { return nombres(x[1])[0]; }); ok(egal(s.betes[0].u - s.betes[1].u, n[0]), 'course : l’avance montrée'); return n[0] / (n[1] - n[2]); }
    ok(nombres(q.dit)[0] === P.tient && (q.rep[0][1] === '') === (P.tient >= T) && (q.rep[1][1] === '') === (P.tient < T), 'course : rattrape ou non');
  },
  mare: function (q, s) { var v = s.vues.map(function (l) { return combien(l, 'zebre'); }), t = v.reduce(function (a, b) { return a + b; }, 0); if (q.t === 'barres') { ok(v.join() === q.bon.join(), 'mare : barres ' + q.bon + ' pour ' + v); return; } if (q.t === 'calcul') ok(s.barres.join() === v.join(), 'mare : graphique'); return q.d.k === 'ecart' ? Math.max.apply(0, v) - Math.min.apply(0, v) : q.d.k === 'total' ? t : q.d.k === 'moyenne' ? t / 4 : undefined; },
  sanslions: function (q, s, Eq) {
    var z = [], e = Eq.depart(), h = []; e.l = 0; e.z = s.savane[0].z; e.h = s.savane[0].h / 100; for (var a = 0; a <= 15; a++) { z.push(Math.round(e.z)); h.push(e.h); Eq.vivre(e, 1); } ok(z.join() === s.savane.map(function (p) { return p.z; }).join(), 'sans lions : la courbe'); ok(s.savane.every(function (p) { return p.l === 0; }), 'sans lions : un lion');
    var M = Math.max.apply(0, z), i = z.indexOf(M), m = Math.min.apply(0, z.slice(i + 1)); ok(M > z[0] + 5 && m < M - 5 && h[i + 2] < h[0], 'sans lions : l’histoire ne se voit pas'); if (q.d.k === 'cause') { var A = s.avec.map(function (p) { return p.z; }); ok(Math.max.apply(0, A) - Math.min.apply(0, A) < (M - m) / 2, 'sans lions : avec les lions, cela bouge autant'); } return { sommet: M, plus: M - z[0], perdus: M - m }[q.d.k];
  },
  banquise: function (q, s, Eq, G) { if (q.d.k === 'part') return s.glace.reduce(function (a, b) { return a + b; }, 0) / s.glace.length * 100; if (q.d.k === 'perte') { var n = nombres(q.dit), v = function (an) { var x = G.GLACE.v[an - 1979]; return s.courbe.rond ? Math.round(x) : Math.round(x * 10) / 10; }, a = n[n.length - 2], b = n[n.length - 1]; ok(s.courbe.reperes.join() === [a, b].join(), 'banquise : repères'); return Math.round((v(a) - v(b)) * 10) / 10; } ok(G.glace(2012) === 3.6 && G.glace(2013) === 5.2, 'banquise : 2012 et 2013'); }
};
async function grandes() {
  var G = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'grands.js')).toString('base64')), Eq = globalThis.Equilibre || require('./equilibre.js'), g = 1, al = function () { g = (g * 16807) % 2147483647; return g / 2147483647; };
  Eq = Eq.depart ? Eq : globalThis.Equilibre; ok(G.ENQUETES.length >= 8 && G.ENQUETES.length <= 11, 'huit à onze enquêtes'); ok(G.GLACE.v.length === 48, 'banquise : 48 années');
  G.ENQUETES.forEach(function (E) {
    texte(E.titre, E.id); texte(E.question, E.id); texte(E.retenir, E.id); texte(E.vrai, E.id); ok(/\?$/.test(E.question), E.id + ' : on commence par une question'); ok(G.FAMILLES[E.famille], E.id + ' : famille'); if (!ok(REFAIT[E.id], E.id + ' : aucun calcul refait')) return;
    for (var n = 1; n <= 4; n++) { var bons = {}; for (var k = 0; k < TIRAGES; k++) {
      var T = E.tours(n, al, Eq); ok(T.length >= 3 && T.length <= 5, E.id + ' : ' + T.length + ' tours');
      T.forEach(function (q, i) {
        var ou = E.id + ' niveau ' + n + ' tour ' + (i + 1); texte(q.dit, ou); texte(q.fait, ou); var r = REFAIT[E.id](q, q.scene, Eq, G);
        if (q.t === 'calcul') {
          ok(r !== undefined && egal(r, q.bon), ou + ' : ' + q.bon + ' annoncé, ' + r + ' recalculé'); ok(q.bon >= 0 && q.bon < 1e5 && (q.virgule ? egal(q.bon * 10, Math.round(q.bon * 10)) : Number.isInteger(q.bon)), ou + ' : réponse impossible à taper (' + q.bon + ')'); texte(q.aide, ou); ok(!(q.bon in q.pieges), ou + ' : la bonne réponse est un piège'); for (var p in q.pieges) texte(q.pieges[p], ou + ' piège'); q.lignes.forEach(function (l) { texte(l[0], ou); ok(!/undefined|NaN/.test(l[1]), ou + ' : ' + l[1]); });
          ok(nombres(q.fait).indexOf(q.bon) >= 0, ou + ' : l’explication ne dit pas ' + q.bon); bons[i + ':' + q.bon] = 1;
        } else if (q.t === 'choix') { ok(q.rep.length >= 2 && new Set(q.rep.map(function (x) { return x[0]; })).size === q.rep.length, ou + ' : réponses en double'); if (!q.libre) { ok(q.rep.filter(function (x) { return x[1] === ''; }).length === 1, ou + ' : une seule bonne réponse'); q.rep.forEach(function (x) { if (x[1]) texte(x[1], ou); }); } }
      }); }
      ok(Object.keys(bons).length >= (E.id === 'ombre' ? 4 : 5), E.id + ' niveau ' + n + ' : toujours les mêmes réponses'); }
  });
}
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
  await grandes(D);
  console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
