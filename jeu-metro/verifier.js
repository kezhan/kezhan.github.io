#!/usr/bin/env node
// node verifier.js : relit donnees.js et dessins.js et contrôle tout ce que le jeu sait.
// Les plans (aucun tronçon partagé, aucun croisement hors station, réseau d'un seul tenant), les plus courts chemins
// (recalculés ici autrement : parcours en largeur, Floyd-Warshall, parcours sur les lignes), puis chaque manche de chaque
// voyage sur des centaines de tirages : une solution existe, elle est juste, elle est la meilleure, et les mauvaises réponses sont refusées.
'use strict';
var fs = require('fs'), path = require('path');
var M = require('./grands.js');
global.window = {}; require('./dessins.js'); var D = global.window.Dessins;
var TIRAGES = +(process.argv[2] || 300), echecs = [], faits = 0;
function ok(v, quoi) { faits++; if (!v) { if (echecs.length < 60) console.log('  ✗ ' + quoi); echecs.push(quoi); } return v; }
function titre(s) { console.log(s); }
function hmInv(s) { var m = /(\d+)\s*h\s*(\d+)/.exec(String(s).replace(/\u00a0/g, ' ')); return m ? +m[1] * 60 + +m[2] : NaN; }
function nb(s) { return parseInt(String(s), 10); }
function propre(s) { return String(s).replace(/\u00a0/g, ' '); }

/* ───────── les données fixes ───────── */
titre('Données');
['Changer', 'Toutes'].forEach(function (x) { ok(M.MISSIONS[9].some(function (m) { return m.nom.indexOf(x) === 0; }), 'série difficile : ' + x); });
var noms = M.COURTS.concat(M.LONGS);
ok(new Set(noms).size === noms.length, 'noms de stations en double');
M.COURTS.forEach(function (n) { ok(n.length <= 5, 'nom court trop long : ' + n); });
M.LONGS.forEach(function (n) { ok(n.length >= 5 && n.length <= 9, 'nom long hors gabarit : ' + n); });
ok(new Set(M.COULS.map(function (c) { return c.id; })).size === M.COULS.length && new Set(M.COULS.map(function (c) { return c.c; })).size === M.COULS.length, 'couleurs de lignes en double');
M.ICONES.forEach(function (i) { ok(D.a(i.id), 'station en image sans dessin : ' + i.id); ok(/^(du |de la |de l’)/.test(i.de), 'article manquant : ' + i.de); });
M.ANIMAUX.forEach(function (a) { ok(D.a(a), 'voyageur sans dessin : ' + a); });
M.TRANSPORTS.forEach(function (t) { ok(D.a(t.id), 'transport sans dessin : ' + t.id); });
M.DEVINETTES.forEach(function (d) { ok(M.TRANSPORTS.some(function (t) { return t.id === d.ok; }), 'devinette sans transport : ' + d.q); });
ok(new Set(M.DEVINETTES.map(function (d) { return d.ok; })).size === M.TRANSPORTS.length, 'une devinette par transport');
M.GESTES.forEach(function (g) { ok(D.a(g.img) && (g.bac === 'oui' || g.bac === 'non'), 'geste mal formé : ' + g.mot); });
ok(M.GESTES.filter(function (g) { return g.bac === 'oui'; }).length >= 4 && M.GESTES.filter(function (g) { return g.bac === 'non'; }).length >= 4, 'pas assez de gestes de chaque sorte');
M.PICTOS.forEach(function (p) { ok(D.a(p.id), 'panneau sans dessin : ' + p.id); });
M.LIEUX.forEach(function (l) { ok(D.a(l.id), 'lieu sans dessin : ' + l.id); });
['oui', 'non', 'ticket', 'ticketOr', 'ticketArgent', 'ticketBronze', 'composteur', 'poubelle', 'boite', 'rame', 'son', 'depot', 'logo', 'billet', 'ecole', 'icoHorloge', 'quaiBon', 'quaiBord'].forEach(function (n) { ok(D.a(n), 'dessin manquant : ' + n); });
Object.keys(D.I).forEach(function (n) { var s = D.I[n]({}); ok(typeof s === 'string' && s.length > 20 && !/undefined|NaN/.test(s), 'dessin abîmé : ' + n); });
ok(/<svg/.test(D.svg(D.pistache('joie'))) && !/undefined|NaN/.test(D.pistache('') + D.pistache('joie') + D.pistache('oups') + D.tete('oups')), 'Pistache abîmée');
[4, 7, 9].forEach(function (a) {
  var ids = {};
  ok(M.MISSIONS[a].length === (a === 4 ? 8 : a === 7 ? 11 : 9), a + ' ans : nombre de voyages');
  M.MISSIONS[a].forEach(function (m) {
    ok(!ids[m.id], 'voyage en double : ' + m.id); ids[m.id] = 1;
    ok(m.nom && m.nom.length <= 22 && m.retenir && m.retenir.length <= 110 && /^#[0-9a-f]{6}$/.test(m.teinte) && D.a(m.ico), 'voyage mal formé : ' + m.id);
    ok(m.manches.length >= 3 && m.manches.length <= 6, 'voyage ' + m.id + ' : nombre de manches');
    m.manches.forEach(function (x) { ok(typeof M.GEN[x.gen] === 'function', 'générateur inconnu : ' + x.gen); });
  });
});
ok(M.GRADES.length === 5, 'cinq grades');

/* ───────── les plans ───────── */
titre('Plans');
function croise(a, b, c, d) {       // les segments ab et cd se touchent-ils ailleurs qu'à une extrémité commune ?
  function o(p, q, r) { return Math.sign((q[0] - p[0]) * (r[1] - p[1]) - (q[1] - p[1]) * (r[0] - p[0])); }
  function sur(p, q, r) { return o(p, q, r) === 0 && Math.min(p[0], q[0]) <= r[0] && r[0] <= Math.max(p[0], q[0]) && Math.min(p[1], q[1]) <= r[1] && r[1] <= Math.max(p[1], q[1]); }
  function eg(p, q) { return p[0] === q[0] && p[1] === q[1]; }
  var commun = eg(a, c) || eg(a, d) || eg(b, c) || eg(b, d);
  if (commun) { var autre1 = eg(a, c) || eg(a, d) ? b : a, autre2 = eg(a, c) || eg(b, c) ? d : c, pivot = eg(a, c) || eg(a, d) ? a : b; return o(pivot, autre1, autre2) === 0 && (autre1[0] - pivot[0]) * (autre2[0] - pivot[0]) + (autre1[1] - pivot[1]) * (autre2[1] - pivot[1]) > 0; }
  if (o(a, b, c) !== o(a, b, d) && o(c, d, a) !== o(c, d, b)) return true;
  return sur(a, b, c) || sur(a, b, d) || sur(c, d, a) || sur(c, d, b);
}
M.PLANS.forEach(function (P) {
  var segs = [], pts = {}, vus = {};
  ok(P.l.length >= 4 && P.l.length <= 5, P.id + ' : 4 ou 5 lignes');
  P.l.forEach(function (L, k) {
    var moi = {};
    ok(L.length >= 5 && L.length <= 6, P.id + ' ligne ' + k + ' : 5 ou 6 stations');
    L.forEach(function (p, i) {
      ok(p[0] >= 0 && p[0] <= 5 && p[1] >= 0 && p[1] <= 4, P.id + ' : point hors grille');
      ok(!moi[p], P.id + ' ligne ' + k + ' repasse par ' + p); moi[p] = 1; pts[p] = (pts[p] || 0) + 1;
      if (i) { var q = L[i - 1]; ok(Math.abs(p[0] - q[0]) <= 1 && Math.abs(p[1] - q[1]) <= 1, P.id + ' : stations trop éloignées ' + q + ' ' + p); var c = [String(q), String(p)].sort().join('|'); ok(!vus[c], P.id + ' : tronçon partagé ' + c); vus[c] = 1; segs.push([q, p]); }
    });
  });
  segs.forEach(function (s, i) { segs.slice(i + 1).forEach(function (t) { ok(!croise(s[0], s[1], t[0], t[1]), P.id + ' : deux tronçons se croisent hors station ' + JSON.stringify([s, t])); }); });
  Object.keys(pts).forEach(function (p) { var q = p.split(',').map(Number); segs.forEach(function (s) { if (String(s[0]) !== p && String(s[1]) !== p) ok(!((q[0] - s[0][0]) * (s[1][1] - s[0][1]) === (q[1] - s[0][1]) * (s[1][0] - s[0][0]) && Math.min(s[0][0], s[1][0]) <= q[0] && q[0] <= Math.max(s[0][0], s[1][0]) && Math.min(s[0][1], s[1][1]) <= q[1] && q[1] <= Math.max(s[0][1], s[1][1])), P.id + ' : une station au milieu d’un tronçon ' + p); }); });
  var corr = Object.keys(pts).filter(function (p) { return pts[p] > 1; }).length, simples = Object.keys(pts).length - corr;
  ok(corr >= 4 && corr <= M.COURTS.length && simples <= M.LONGS.length, P.id + ' : ' + corr + ' correspondances, ' + simples + ' stations simples');
  Object.keys(pts).forEach(function (p) { ok(pts[p] <= 2, P.id + ' : plus de deux lignes en ' + p); });
});

// des calculs de chemin refaits autrement, pour comparer
function largeur(R, a, coupe) { var d = R.st.map(function () { return Infinity; }), f = [a]; d[a] = 0; while (f.length) { var u = f.shift(); R.adj[u].forEach(function (x) { if (x.e !== coupe && d[x.v] === Infinity) { d[x.v] = d[u] + 1; f.push(x.v); } }); } return d; }
function floyd(R) { var n = R.st.length, d = [], i, j, k; for (i = 0; i < n; i++) { d.push([]); for (j = 0; j < n; j++) d[i].push(i === j ? 0 : Infinity); } R.ar.forEach(function (a) { d[a.a][a.b] = d[a.b][a.a] = a.min; }); for (k = 0; k < n; k++) for (i = 0; i < n; i++) for (j = 0; j < n; j++) if (d[i][k] + d[k][j] < d[i][j]) d[i][j] = d[i][k] + d[k][j]; return d; }
function parLignes(R, a, b) {        // le moins de changements : parcours en largeur sur les lignes
  if (a === b) return 0;
  var vu = {}, f = R.st[a].l.map(function (l) { vu[l] = 1; return [l, 0]; });
  while (f.length) { var x = f.shift(); if (R.li[x[0]].st.indexOf(b) >= 0) return x[1]; R.li[x[0]].st.forEach(function (s) { R.st[s].l.forEach(function (l) { if (!vu[l]) { vu[l] = 1; f.push([l, x[1] + 1]); } }); }); }
  return Infinity;
}
var nReseaux = 0;
M.PLANS.forEach(function (P) {
  for (var g = 0; g < 12; g++) {
    var R = M.reseau(P, M.alea(g * 77 + 5)); nReseaux++;
    ok(new Set(R.st.map(function (s) { return s.nom; })).size === R.st.length && R.st.every(function (s) { return s.nom; }), P.id + ' : noms de stations');
    ok(new Set(R.li.map(function (l) { return l.nom; })).size === R.li.length, P.id + ' : couleurs des lignes');
    ok(R.ar.every(function (a) { return a.min >= 2 && a.min <= 6; }), P.id + ' : minutes');
    R.st.forEach(function (s) { ok(s.l.length > 1 ? s.nom.length <= 5 : true, P.id + ' : nom trop long à une correspondance : ' + s.nom); });
    var F = floyd(R);
    ok(largeur(R, 0).every(function (x) { return x < Infinity; }), P.id + ' : réseau en plusieurs morceaux');
    for (var a = 0; a < R.st.length; a++) {
      var L = largeur(R, a);
      for (var b = 0; b < R.st.length; b++) if (a !== b && (a * 7 + b + g) % 3 === 0) {
        var p = M.chemin(R, a, b, 'pas'), m = M.chemin(R, a, b, 'min'), c = M.chemin(R, a, b, 'chg');
        ok(p.pas === L[b] && M.mesure(R, p.ch, -1).ok && M.mesure(R, p.ch, -1).pas === p.pas, P.id + ' : plus court en stations faux ' + a + '→' + b);
        ok(m.min === F[a][b] && M.mesure(R, m.ch, -1).ok && M.mesure(R, m.ch, -1).min === m.min, P.id + ' : plus rapide faux ' + a + '→' + b);
        ok(c.chg === parLignes(R, a, b) && M.mesure(R, c.ch, -1).ok && M.mesure(R, c.ch, -1).chg === c.chg, P.id + ' : moins de changements faux ' + a + '→' + b + ' : ' + c.chg + ' / ' + parLignes(R, a, b));
      }
    }
    var P1 = D.plan(R, { boutons: true, min: true, chemin: [0, R.adj[0][0].v], de: 0, vers: 3, coupe: 2 }), P2 = D.plan(R, { haut: true });
    ok(!/undefined|NaN/.test(P1.html + P2.html) && (P1.html.match(/role="button"/g) || []).length === R.st.length, P.id + ' : dessin du plan');
  }
});
console.log('  ' + M.PLANS.length + ' plans, ' + nReseaux + ' réseaux comparés');

/* ───────── chaque manche, sur beaucoup de tirages ───────── */
titre('Manches (' + TIRAGES + ' tirages par voyage)');
function texteBon(s, ou) {
  ok(typeof s === 'string' && s.length >= 3, ou + ' : texte vide');
  ok(!/undefined|NaN|null|  |\[object/.test(s), ou + ' : texte abîmé : ' + s);
  ok(!/ [?!:;]/.test(s), ou + ' : espace sécable avant une ponctuation double : ' + s);
  ok(!/[\u2190-\u2bff\ud83c-\ud83e\ufe0f]/.test(s), ou + ' : pictogramme dans un texte : ' + s);
  ok(!/'/.test(s), ou + ' : apostrophe droite : ' + s);
}
function ligneDe(R, txt) { var t = propre(txt), r = R.li.filter(function (l) { return t.indexOf('la ligne ' + l.nom) >= 0; }); return r; }
var CTRL = {};
CTRL.choix = function (d, ou) {
  var bons = d.rep.filter(function (r) { return r.ok; });
  ok(d.rep.length >= 2 && d.rep.length <= 4, ou + ' : nombre de réponses');
  ok(bons.length === 1, ou + ' : il faut une bonne réponse et une seule');
  ok(new Set(d.rep.map(function (r) { return r.mot + '|' + (r.img || '') + '|' + (r.coul || '') + '|' + (r.icone || ''); })).size === d.rep.length, ou + ' : réponses en double : ' + d.rep.map(function (r) { return r.mot; }).join(' / '));
  d.rep.forEach(function (r) { texteBon(r.mot + ' …', ou + ' réponse'); if (!r.ok) texteBon(r.aide || '', ou + ' aide'); if (r.img) ok(D.a(r.img), ou + ' : image inconnue ' + r.img); if (r.icone) ok(D.a(r.icone), ou + ' : image inconnue ' + r.icone); });
  var b = bons[0] || {}, v = d.vue || {}, t = propre(d.txt), i;
  if (d.gen === 'fiche') {
    var T = v.T, pasT = T[1] - T[0];
    ok(T.length === 8 && T.every(function (x, k) { return !k || x - T[k - 1] === pasT; }), ou + ' : fiche irrégulière');
    if (d.q === 'prochain') ok(hmInv(b.mot) === Math.min.apply(null, T.filter(function (x) { return x > v.now; })) && T.indexOf(v.now) < 0, ou + ' : prochain passage faux');
    if (d.q === 'attente') ok(nb(b.mot) === Math.min.apply(null, T.filter(function (x) { return x > v.now; })) - v.now, ou + ' : attente fausse');
    if (d.q === 'frequence') ok(nb(b.mot) === pasT, ou + ' : fréquence fausse');
    if (d.q === 'avant') ok(hmInv(b.mot) === Math.max.apply(null, T.filter(function (x) { return x < v.limite; })) && hmInv(t.split('avant')[1]) === v.limite, ou + ' : dernier métro faux');
    if (v.now) ok(t.indexOf(propre(M.hm(v.now))) >= 0, ou + ' : l’heure de la consigne n’est pas celle de la fiche');
  } else if (d.gen === 'duree') {
    if (d.q === 'duree') ok(nb(b.mot) === hmInv(v.arr) - hmInv(v.dep) && hmInv(v.arr) > hmInv(v.dep), ou + ' : durée fausse');
    if (d.q === 'arrivee') { ok(hmInv(b.mot) === hmInv(v.dep) + nb(v.dur) && hmInv(b.mot) % 60 < 60, ou + ' : arrivée fausse'); ok(/^\d+ h [0-5]\d$/.test(propre(b.mot)), ou + ' : heure mal écrite ' + b.mot); }
    if (d.q === 'ruban' || d.q === 'rubanArr') {
      var somme = 0; for (i = v.a; i < v.b; i++) somme += v.mins[i];
      ok(v.b - v.a >= 2 && new Set(v.noms).size === v.noms.length && t.indexOf(v.noms[v.a]) >= 0 && t.indexOf(v.noms[v.b]) >= 0, ou + ' : ruban mal formé');
      if (d.q === 'ruban') ok(nb(b.mot) === somme, ou + ' : somme des minutes fausse'); else ok(hmInv(b.mot) === hmInv(v.dep) + somme, ou + ' : arrivée (ruban) fausse');
    }
  } else if (d.gen === 'guichet') {
    var tf = d.tarif;
    if (d.q === 'prix') ok(nb(b.mot) === v.adulte * tf.adulte + v.enfant * tf.enfant && t.indexOf(v.adulte + ' adulte') >= 0 && t.indexOf(v.enfant + ' enfant') >= 0, ou + ' : prix faux');
    if (d.q === 'rendu') ok(nb(b.mot) === v.donne - v.prix && v.donne > v.prix && [5, 10, 20].indexOf(v.donne) >= 0 && t.indexOf(v.prix + ' €') >= 0 && t.indexOf(v.donne + ' €') >= 0, ou + ' : monnaie fausse');
    if (d.q === 'carnet') ok(/carnet/.test(b.mot) && tf.carnet < 10 * tf.enfant, ou + ' : le carnet n’est pas le moins cher');
  } else if (d.gen === 'plan') {
    var R = v.R, L = ligneDe(R, d.txt);
    ok(L.length === 1, ou + ' : la consigne doit nommer une ligne');
    if (d.q === 'compte') ok(nb(b.mot) === L[0].st.length, ou + ' : nombre de stations faux');
    if (d.q === 'direction') {
      var de = v.marque[0], vers = v.but, st = L[0].st, term = R.st.filter(function (s) { return propre(b.mot) === 'Direction ' + s.nom; })[0];
      ok(term && (term.id === st[0] || term.id === st[st.length - 1]), ou + ' : la direction doit être un terminus');
      var i1 = st.indexOf(de), i2 = st.indexOf(vers), it = term ? st.indexOf(term.id) : -1;
      ok(i1 >= 0 && i2 >= 0 && i1 !== i2 && Math.sign(i2 - i1) === Math.sign(it - i1) && it !== i1, ou + ' : direction fausse');
      ok(t.indexOf(R.st[de].nom) >= 0 && t.indexOf(R.st[vers].nom) >= 0, ou + ' : stations de la consigne');
    }
  } else if (d.gen === 'transport') {
    var tr = M.TRANSPORTS.filter(function (x) { return x.id === b.img; })[0];
    ok(d.rep.every(function (r) { return r.img; }), ou + ' : réponses en images (4 ans)');
    if (d.q === 'nomme') ok(t.indexOf(tr.le) >= 0, ou + ' : transport nommé');
    if (d.q === 'son') ok(d.son === b.img && v.son === b.img, ou + ' : le bruit n’est pas celui de la bonne réponse');
    if (d.q === 'devinette') ok(M.DEVINETTES.some(function (x) { return propre(M.typo(x.q)) === t && x.ok === b.img; }), ou + ' : devinette fausse');
  } else if (d.gen === 'rame') {
    ok(d.rep.every(function (r) { return r.img === 'rame'; }) && new Set(d.rep.map(function (r) { return r.coul; })).size === d.rep.length, ou + ' : rames');
    if (d.q === 'couleur') { var cl = M.COULS.filter(function (c) { return c.c === b.coul; })[0]; ok(v.coul === b.coul && t.indexOf('rame ' + cl.id) >= 0, ou + ' : couleur de la rame'); }
    else { var ic = M.ICONES.filter(function (x) { return x.id === b.icone; })[0]; ok(v.icone === b.icone && t.indexOf(propre(ic.de)) >= 0 && new Set(d.rep.map(function (r) { return r.icone; })).size === d.rep.length, ou + ' : image de la rame'); }
  } else if (d.gen === 'picto') {
    var pc = M.PICTOS.filter(function (x) { return x.id === b.img; })[0];
    ok(pc && propre(M.typo(pc.q)) === t, ou + ' : panneau faux');
  } else if (d.gen === 'geste') {
    ok(d.q === 'composter' ? b.img === 'composteur' : b.img === 'quaiBon', ou + ' : bon geste');
  } else ok(false, ou + ' : choix sans contrôle (' + d.gen + ')');
  return [d.rep.indexOf(b)];
};
CTRL.tri = function (d, ou) {
  ok(d.cartes.length === 4 && d.bacs.length === 2, ou + ' : quatre cartes, deux cases');
  d.cartes.forEach(function (c) { texteBon(c.mot, ou); var g = M.GESTES.filter(function (x) { return x.img === c.img; })[0]; ok(g && g.bac === c.bac && d.bacs.some(function (b) { return b.id === c.bac; }), ou + ' : carte mal rangée ' + c.mot); });
  ok(new Set(d.cartes.map(function (c) { return c.img; })).size === 4 && d.cartes.filter(function (c) { return c.bac === 'oui'; }).length === 2, ou + ' : deux cartes de chaque sorte, sans double');
};
CTRL.suivre = function (d, ou) {
  var n = d.lignes.length, c, croix = 0;
  ok(n >= 2 && n <= 4 && d.cible >= 0 && d.cible < n, ou + ' : lignes');
  for (c = 0; c < 5; c++) {
    var r = d.lignes.map(function (L) { return L.rangs[c]; });
    ok(r.slice().sort().join() === d.lignes.map(function (x, k) { return k; }).join(), ou + ' : deux lignes au même arrêt (colonne ' + c + ')');
    if (c) d.lignes.forEach(function (L) { ok(Math.abs(L.rangs[c] - L.rangs[c - 1]) <= 1, ou + ' : saut de plus d’un rang'); if (L.rangs[c] !== L.rangs[c - 1]) croix++; });
  }
  ok(d.lignes.every(function (L) { return L.rangs.length === 5; }) && croix >= 2, ou + ' : au moins un croisement');
  ok(d.lignes[d.cible].rangs[4] === d.lignes[d.cible].rangs[3], ou + ' : la ligne arrive droit sur sa station');
  ok(new Set(d.lignes.map(function (L) { return L.coul.id; })).size === n && new Set(d.lignes.map(function (L) { return L.icone.id; })).size === n, ou + ' : couleurs ou images en double');
  ok(propre(d.txt).indexOf('ligne ' + d.lignes[d.cible].coul.id) >= 0 && propre(d.savoir).indexOf(propre(d.lignes[d.cible].icone.de)) >= 0, ou + ' : consigne et ligne');
};
CTRL.arrets = function (d, ou) {
  ok(d.n >= 2 && d.n < d.total && d.total <= 6 && d.icones.length === d.total && new Set(d.icones.map(function (i) { return i.id; })).size === d.total, ou + ' : arrêts');
  ok(propre(d.txt).indexOf('au ' + M.ORD[d.n] + ' arrêt') >= 0 && propre(d.savoir).indexOf(propre(d.icones[d.n - 1].de)) >= 0, ou + ' : consigne et arrêt');
};
CTRL.wagons = function (d, ou) {
  var libre = d.sieges - d.deja.length;
  ok(d.sieges >= 3 && d.sieges <= 6 && libre >= 2 && d.quai.length > libre && d.quai.length <= 8, ou + ' : sièges ' + d.sieges + ', déjà ' + d.deja.length + ', quai ' + d.quai.length);
  ok(d.quai.concat(d.deja).every(function (a) { return D.a(a); }), ou + ' : voyageurs');
};
CTRL.station = function (d, ou) {
  var R = d.R, L = ligneDe(R, d.txt), t = propre(d.txt);
  ok(d.bons.length >= 1 && d.bons.every(function (s) { return R.st[s]; }), ou + ' : stations');
  texteBon(d.aide, ou);
  if (d.q === 'terminus') ok(L.length === 1 && d.bons.length === 2 && d.bons.indexOf(L[0].st[0]) >= 0 && d.bons.indexOf(L[0].st[L[0].st.length - 1]) >= 0, ou + ' : terminus faux');
  if (d.q === 'corr') { ok(L.length === 2, ou + ' : deux lignes nommées'); if (L.length === 2) { var juste = R.st.filter(function (s) { return s.l.indexOf(L[0].id) >= 0 && s.l.indexOf(L[1].id) >= 0; }).map(function (s) { return s.id; }); ok(juste.length >= 1 && juste.sort().join() === d.bons.slice().sort().join(), ou + ' : correspondance fausse'); } }
  if (d.q === 'nieme') {
    var k = M.ORD.indexOf((/au (\S+) arrêt/.exec(t) || [])[1]), de = d.marque[0], st = L[0].st, dirNom = (/direction ([^.]+)\./.exec(t) || [])[1], term = R.st.filter(function (s) { return s.nom === dirNom; })[0];
    ok(L.length === 1 && k >= 2 && term && (term.id === st[0] || term.id === st[st.length - 1]), ou + ' : consigne du nième arrêt');
    if (term) { var sens = term.id === st[0] ? -1 : 1; ok(st[st.indexOf(de) + sens * k] === d.bons[0] && d.bons.length === 1, ou + ' : nième arrêt faux'); }
  }
};
CTRL.trajet = function (d, ou, p) {
  var R = d.R, m = M.mesure(R, d.sol, d.coupe), j = M.jugeTrajet(d, d.sol), L = largeur(R, d.de, d.coupe), t = propre(d.txt);
  ok(m.ok && d.sol[0] === d.de && d.sol[d.sol.length - 1] === d.vers && j.ok, ou + ' : la solution n’est pas acceptée');
  ok(t.indexOf(R.st[d.de].nom) >= 0 && t.indexOf(R.st[d.vers].nom) >= 0, ou + ' : stations de la consigne');
  ok(M.entre(R, d.de, d.vers) < 0 && L[d.vers] >= 3, ou + ' : trajet trop simple');
  if (d.but === 'chg') ok(d.meilleur.chg === parLignes(R, d.de, d.vers) && d.meilleur.chg === p.chg && m.chg === p.chg, ou + ' : nombre de correspondances ' + d.meilleur.chg + ' au lieu de ' + p.chg);
  if (d.but === 'pas') ok(d.meilleur.pas === L[d.vers] && m.pas === L[d.vers], ou + ' : la solution n’est pas la plus courte');
  if (d.but === 'min') ok(d.meilleur.min === floyd(R)[d.de][d.vers] && m.min === d.meilleur.min && d.min, ou + ' : la solution n’est pas la plus rapide');
  if (d.but === 'tot') {                              // toutes les routes simples, à la main : aucune ne fait mieux que la réponse
    var mieux = Infinity, passe = {};
    (function va(u, l, tot, n) {
      if (tot >= mieux) return; if (u === d.vers) { mieux = tot; return; } if (n > 12) return;
      passe[u] = 1; R.ar.forEach(function (x) { var v = x.a === u ? x.b : x.b === u ? x.a : -1; if (v >= 0 && !passe[v]) va(v, x.l, tot + x.min + (l >= 0 && l !== x.l ? d.pen : 0), n + 1); }); passe[u] = 0;
    })(d.de, -1, 0, 0);
    ok(mieux === d.meilleur.tot && m.min + d.pen * m.chg === mieux && d.min && t.indexOf('prend ' + d.pen + ' minutes') >= 0, ou + ' : le meilleur total est ' + mieux + ', pas ' + d.meilleur.tot);
    ok(!!d.mauvais, ou + ' : pas de piège');
  }
  if (d.but === 'via') {
    var ordres = d.via.length === 1 ? [d.via] : [d.via, d.via.slice().reverse()], borneV = Math.min.apply(null, ordres.map(function (o) { var tot = 0, ici = d.de; o.concat([d.vers]).forEach(function (v) { tot += largeur(R, ici)[v]; ici = v; }); return tot; }));
    ok(d.via.length === p.via && m.pas === borneV && d.meilleur.pas === borneV && d.via.every(function (v) { return d.sol.indexOf(v) > 0 && t.indexOf(R.st[v].nom) >= 0; }), ou + ' : tournée fausse (' + m.pas + ' / ' + borneV + ')');
    ok(!!d.mauvais && d.mauvais.length - 1 < borneV, ou + ' : le chemin direct doit oublier la station imposée');
  }
  if (p.coupe) {
    var sans = largeur(R, d.de, -1)[d.vers], a = R.ar[d.coupe];
    ok(d.coupe >= 0 && L[d.vers] > sans && L[d.vers] < Infinity && t.indexOf(R.st[a.a].nom) >= 0 && t.indexOf(R.st[a.b].nom) >= 0, ou + ' : la coupure n’oblige à aucun détour');
    ok(!M.mesure(R, M.chemin(R, d.de, d.vers, 'pas').ch, d.coupe).ok, ou + ' : le chemin habituel devrait être fermé');
  } else ok(d.coupe === -1, ou + ' : coupure inattendue');
  if (d.mauvais) { var jm = M.jugeTrajet(d, d.mauvais); ok(M.mesure(R, d.mauvais, d.coupe).ok && !jm.ok && jm.pourquoi, ou + ' : un trajet moins bon est accepté'); texteBon(jm.pourquoi, ou); }
  // un chemin au hasard, valide : accepté si et seulement s'il vaut le meilleur
  var ch = [d.de], vu = {}, g = M.alea(d.de * 31 + d.vers), garde = 0; vu[d.de] = 1;
  while (ch[ch.length - 1] !== d.vers && garde++ < 40) { var v = R.adj[ch[ch.length - 1]].filter(function (x) { return !vu[x.v] && x.e !== d.coupe; }); if (!v.length) break; var x = v[Math.floor(g() * v.length)]; ch.push(x.v); vu[x.v] = 1; }
  if (ch[ch.length - 1] === d.vers) { var mm = M.mesure(R, ch, d.coupe), jj = M.jugeTrajet(d, ch), doit = d.but === 'chg' ? mm.chg <= d.meilleur.chg : d.but === 'tot' ? mm.min + d.pen * mm.chg === d.meilleur.tot : d.but === 'via' ? mm.pas === d.meilleur.pas && d.via.every(function (v) { return ch.indexOf(v) >= 0; }) : d.but === 'pas' ? mm.pas === d.meilleur.pas : mm.min === d.meilleur.min; ok(jj.ok === doit, ou + ' : jugement faux pour un chemin au hasard'); ok(d.but === 'chg' ? mm.chg >= d.meilleur.chg : d.but === 'pas' ? mm.pas >= d.meilleur.pas : d.but === 'via' ? mm.pas >= d.meilleur.pas || d.via.some(function (v) { return ch.indexOf(v) < 0; }) : d.but === 'tot' ? mm.min + d.pen * mm.chg >= d.meilleur.tot : mm.min >= d.meilleur.min, ou + ' : un chemin au hasard bat le « meilleur »'); CTRL.trajet.hasard++; }
  return d.mauvais ? 1 : 0;
};
CTRL.trajet.hasard = 0;
// chaque calcul est refait ici, d'une autre façon que dans grands.js : en comptant, minute par minute, billet par billet
var REFAIT = {
  'horaires corresp': function (n) { var t = n.arr + n.c; while (n.T.indexOf(t) < 0) t++; return t; },
  'horaires somme': function (n) { return n.t0 + n.a + n.w + n.b; },
  'horaires depart': function (n) { var t = n.fin; while (t + n.a + n.w > n.fin) t--; return t; },
  'horaires duree': function (n) { var k = 0; while (n.t0 + k < n.fin) k++; return k; },
  'horaires dernier': function (n) { return Math.max.apply(null, n.T.filter(function (t) { return t + n.a <= n.fin; })); },
  'frequence heure': function (n) { var k = 0, t; for (t = 0; t < 60; t += n.f) k++; return k; },
  'frequence ecart': function (n) { var f = 1; while (f * n.K < n.T) f++; return f * n.K === n.T ? f : -1; },
  'frequence combien': function (n) { var k = 0, t; for (t = 0; t < n.T; t += n.f) k++; return n.T % n.f ? -1 : k; },
  'frequence departs': function (n) { var k = 0, t; for (t = n.t0; t <= n.fin; t += n.f) k++; return (n.fin - n.t0) % n.f ? -1 : k; },
  'frequence voyageurs': function (n) { var k = 0, t; for (t = 0; t < 60; t += n.f) k += n.cap; return k; },
  'echelle reel': function (n) { return n.L * n.e; },
  'echelle inverse': function (n) { return n.D / n.e; },
  'echelle somme': function (n) { return n.s.reduce(function (a, b) { return a + b * n.e; }, 0); },
  'echelle trouve': function (n) { return n.D / n.L; },
  'echelle detour': function (n) { return n.c[0] * n.c[0] + n.c[1] * n.c[1] === n.c[2] * n.c[2] ? n.c[0] * n.e + n.c[1] * n.e - n.c[2] * n.e : -1; },
  'vitesse distance': function (n) { return n.v * n.m / 60; },
  'vitesse vitesse': function (n) { return n.d * 60 / n.m; },
  'vitesse arrets': function (n) { return (n.r * 60 + n.n * 30) / 60; },
  'vitesse tunnelier': function (n) { var j = 0, fait = 0; while (fait < n.D) { fait += n.v; j++; } return fait === n.D ? j : -1; },
  'vitesse avance': function (n) { return n.d / n.vv * 60 - n.d / n.vm * 60; },
  'tarifs reduc': function (n) { return n.A * (100 - n.r) / 100; },
  'tarifs groupe': function (n) { return n.a * n.b + n.e * n.b / 2; },
  'tarifs monnaie': function (n) { return n.A - n.n * n.b; },
  'tarifs seuil': function (n) { var k = 0; while (k * n.b <= n.A) k++; return k; },
  'tarifs carnets': function (n) { var m = Infinity, i, j; for (i = 0; i <= 9; i++) for (j = 0; j <= 60; j++) if (10 * i + j >= n.n) m = Math.min(m, i * n.c + j * n.u); return m; }
};
CTRL.calcul = function (d, ou) {
  var r = REFAIT[d.gen + ' ' + d.q], v = r && r(d.n), t = propre(d.txt), v0 = d.vue, montre = t + ' ' + (v0.cartes || []).map(function (c) { return c[0] + ' ' + propre(c[1] || ''); }).join(' ') + ' ' + JSON.stringify(v0.o || {}) + ' ' + (v0.T || []).map(function (x) { return propre(M.hm(x)); }).join(' ');
  if (!ok(!!r, ou + ' : calcul sans contrôle')) return;
  if (d.heure) v = Math.round(v / 60 - v % 60 / 60) * 100 + v % 60;
  ok(Math.abs(v - d.val) < 1e-6, ou + ' : réponse ' + d.val + ', attendue ' + v);
  ok(Number.isInteger(d.val) && d.val > 0 && d.val <= 99999 && (!d.heure || d.val % 100 < 60 && d.val < 2400), ou + ' : réponse impossible à taper ' + d.val);
  ok(d.heure || d.unite.length > 0, ou + ' : unité'); texteBon(d.aide, ou); ok(d.aide.length <= 170 && d.savoir.length <= 170, ou + ' : aide ou savoir trop long');
  // chaque nombre du calcul se lit dans la consigne, sur les cartes ou sur le dessin
  Object.keys(d.n).forEach(function (k) {
    [].concat(d.n[k]).forEach(function (x) {
      var vu = [String(x), propre(M.ecritNombre(x)), propre(M.hm(x)), d.q === 'monnaie' ? k === 'A' ? x / 100 + ' €' : (x / 100).toFixed(2).replace('.', ',') : '§'].some(function (f) { return montre.indexOf(f) >= 0; });
      ok(vu, ou + ' : le nombre ' + k + ' = ' + x + ' n’est montré nulle part');
    });
  });
  if (v0.sorte === 'etude') { ok(v0.cartes.filter(function (c) { return c[1] === null; }).length === 1, ou + ' : une seule inconnue'); var s = D.etude(v0.dessin, v0.o); ok(s.length > 200 && !/undefined|NaN/.test(s), ou + ' : dessin abîmé ' + v0.dessin); }
  else ok(v0.sorte === 'fiche' && v0.T.length === 8, ou + ' : vue');
  Object.keys(d.pieges).forEach(function (k) { ok(+k !== d.val && +k > 0, ou + ' : piège égal à la réponse'); texteBon(d.pieges[k], ou); });
};
CTRL.panier = function (d, ou) {
  var m = M.panierMin(d), best = Infinity, nbBest = 0, A = d.articles, n = [0, 0, 0], i, j, k;
  for (i = 0; i <= A[0].max; i++) for (j = 0; j <= A[1].max; j++) for (k = 0; k <= (A[2] ? A[2].max : 0); k++) {
    var enf = i + (A[2] ? 10 * k : 0), ad = j, cout = i * A[0].prix + j * A[1].prix + (A[2] ? k * A[2].prix : 0);
    if (enf === d.demande.enfant && ad === d.demande.adulte) { if (cout < best) { best = cout; nbBest = 1; n = [i, j, k]; } else if (cout === best) nbBest++; }
  }
  ok(m && m.cout === best && nbBest === 1, ou + ' : panier le moins cher faux ou pas unique');
  ok(propre(d.savoir).indexOf(best + ' €') >= 0 && propre(d.txt).indexOf(String(d.demande.enfant)) >= 0, ou + ' : textes du panier');
  ok(A.every(function (a, x) { return (m.n[x] || 0) <= a.max; }), ou + ' : il faut plus de billets que le compteur ne le permet');
  if (d.q === 'classe') ok(m.n[2] === 1 && m.n[0] === d.demande.enfant - 10 && best < d.demande.enfant * A[0].prix, ou + ' : le carnet devrait gagner');
};
CTRL.batir = function (d, ou, p) {
  var j = M.jugeBatir(d, d.sol), W = d.W, H = d.H, pos = [d.depot].concat(d.lieux.map(function (l) { return [l.x, l.y]; }), d.lacs);
  ok(j.ok && j.rails === d.min && d.budget === d.min + (p.marge || 0), ou + ' : la solution ne tient pas dans le budget');
  ok(new Set(pos.map(String)).size === pos.length && d.lieux.length === p.lieux && d.lacs.length === (p.lacs || 0), ou + ' : deux choses sur la même case');
  // borne basse, calculée autrement : parcours en largeur sur (case, lieux déjà reliés), en autorisant de repasser
  var mur = {}, lieu = {}, tout = (1 << d.lieux.length) - 1, vu = {}, f = [[d.depot[0], d.depot[1], 0, 0]], borne = Infinity;
  d.lacs.forEach(function (c) { mur[c] = 1; }); d.lieux.forEach(function (l, i) { lieu[[l.x, l.y]] = 1 << i; });
  vu[[d.depot[0], d.depot[1], 0]] = 1;
  while (f.length) { var e = f.shift(); if (e[2] === tout) { borne = e[3]; break; } [[1, 0], [0, 1], [-1, 0], [0, -1]].forEach(function (dd) { var x = e[0] + dd[0], y = e[1] + dd[1]; if (x < 0 || y < 0 || x >= W || y >= H || mur[[x, y]]) return; var m = e[2] | (lieu[[x, y]] || 0); if (vu[[x, y, m]]) return; vu[[x, y, m]] = 1; f.push([x, y, m, e[3] + 1]); }); }
  ok(borne === d.min, ou + ' : le nombre de rails minimal (' + d.min + ') devrait valoir le plus court parcours (' + borne + ')');
  ok(!M.jugeBatir(d, d.sol.slice(0, -1)).ok, ou + ' : une ligne incomplète est acceptée');
  ok(propre(d.txt).indexOf(d.budget + ' rails') >= 0 && d.lieux.every(function (l) { return propre(d.txt).indexOf(propre(l.le)) >= 0; }), ou + ' : consigne');
  return d.min - borne;
};
CTRL.regul = function (d, ou, p) {
  var cible = d.N / d.K, S, t, g;
  ok(Number.isInteger(cible) && cible >= 3 && d.pos.length === d.K && d.couls.length === d.K, ou + ' : boucle');
  ok(M.regulEcarts(d, M.regulDebut(d)).every(function (e) { return e >= 2; }) && M.regulEcarts(d, M.regulDebut(d)).reduce(function (a, b) { return a + b; }, 0) === d.N, ou + ' : départ');
  // le bon réflexe gagne, sans jamais de rattrapage
  S = M.regulDebut(d); g = false;
  for (t = 0; t < 90 && !g; t++) { S = M.regulTour(d, S, M.regulConseil(d, S)); if (S.faute) break; g = S.gagne; }
  ok(g && !S.faute, ou + ' : le bon réflexe ne gagne pas (tour ' + t + ')');
  // ne rien faire ne gagne jamais ; avec des arrêts prolongés, cela finit en rattrapage
  S = M.regulDebut(d); g = false; var faute = false;
  for (t = 0; t < 150 && !faute; t++) { S = M.regulTour(d, S, d.pos.map(function () { return false; })); faute = S.faute; g = g || S.gagne; }
  ok(!g, ou + ' : on gagne sans rien faire'); if (p.arrets) ok(faute, ou + ' : sans régulation, aucun rattrapage');
  // tout retenir ne gagne pas non plus
  S = M.regulDebut(d); g = false;
  for (t = 0; t < 60; t++) { S = M.regulTour(d, S, d.pos.map(function () { return true; })); g = g || S.gagne; }
  ok(!g, ou + ' : on gagne en retenant tout le monde');
  return t;
};

var total = 0, variete = {}, stricts = { pas: [0, 0], min: [0, 0] }, mauvais = [0, 0], ecartBatir = 0;
[4, 7, 9].forEach(function (a) {
  M.MISSIONS[a].forEach(function (m, k) {
    for (var g = 0; g < TIRAGES; g++) {
      var rnd = M.alea(g * 1000 + a * 100 + k), vus = {};
      m.manches.forEach(function (x, i) {
        var ou = a + ' ans, ' + m.id + ' manche ' + (i + 1) + ' (tirage ' + g + ')', d;
        try { d = M.concret(x, rnd, vus); } catch (e) { ok(false, ou + ' : ' + e.message); return; }
        total++;
        texteBon(d.txt, ou); texteBon(d.savoir, ou);
        ok(d.txt.length <= 190, ou + ' : consigne trop longue (' + d.txt.length + ')');
        ok(typeof CTRL[d.t] === 'function', ou + ' : sorte inconnue ' + d.t);
        var r = CTRL[d.t](d, ou, x.p || {});
        if (d.t === 'trajet') { mauvais[0] += r; mauvais[1]++; if (!x.p.coupe && d.but === 'pas') { stricts.pas[1]++; if (d.mauvais) stricts.pas[0]++; } if (d.but === 'min') { stricts.min[1]++; if (d.mauvais) stricts.min[0]++; } }
        if (d.t === 'batir') ecartBatir = Math.max(ecartBatir, r);
        if (a === 4) ok(d.t !== 'choix' || d.rep.every(function (r) { return r.img; }), ou + ' : à 4 ans, toutes les réponses sont des images');
        var cle = a + ' ' + m.id + ' ' + (i + 1); (variete[cle] = variete[cle] || new Set()).add(d.txt + '|' + JSON.stringify(d.vue && !d.vue.R ? d.vue : 0) + JSON.stringify([d.rep && d.rep.map(function (r) { return [r.mot, r.img, r.coul, r.icone]; }), d.sol, d.articles, d.demande, d.lignes, d.quai, d.deja, d.pos, d.cartes, d.bons, d.icones, d.n, d.arrets, d.couls]));
      });
    }
  });
});
Object.keys(variete).forEach(function (c) { var fixe = /gestes 1|voyage 1|gestes 3|guichet 4/.test(c); ok(variete[c].size >= (fixe ? 2 : 6), c + ' : pas assez de variété (' + variete[c].size + ' défis différents sur ' + TIRAGES + ')'); });
ok(stricts.pas[0] / stricts.pas[1] > 0.9, 'plus court : trop peu de défis où le chemin évident est plus long (' + stricts.pas.join('/') + ')');
ok(stricts.min[0] / stricts.min[1] > 0.9, 'plus rapide : trop peu de défis où le plus court n’est pas le plus rapide (' + stricts.min.join('/') + ')');
console.log('  ' + total + ' manches contrôlées ; ' + CTRL.trajet.hasard + ' chemins au hasard jugés ; plus court piégeux ' + stricts.pas.join('/') + ', plus rapide piégeux ' + stricts.min.join('/') + ' ; écart max rails/borne ' + ecartBatir);

/* ───────── les fichiers ───────── */
titre('Fichiers');
var ici = __dirname, html = fs.readFileSync(path.join(ici, 'index.html'), 'utf8');
(html.match(/(?:src|href)="([^"]+)"/g) || []).forEach(function (x) { var u = x.replace(/^[^"]+"|"$/g, ''); if (/^https?:/.test(u)) { ok(/fonts\.(googleapis|gstatic)\.com/.test(u), 'lien externe : ' + u); return; } if (u === '../jeux/') return; ok(fs.existsSync(path.join(ici, u.split('?')[0])), 'fichier manquant : ' + u); });
ok(/href="\.\.\/jeux\/"/.test(html) && /Baloo\+2/.test(html) && /lang="fr"/.test(html) && /\.\.\/cartes\/paquet\.js/.test(html), 'index.html : retour aux jeux, police, langue, paquets');
['index.html', 'style.css', 'donnees.js', 'grands.js', 'dessins.js', 'jeu.js'].forEach(function (f) {
  var s = fs.readFileSync(path.join(ici, f), 'utf8');
  ok(!/[\ud83c-\ud83e]|\ufe0f/.test(s), f + ' : emoji');
  ok(!/url\(\s*['"]?https?:|<img|\.png|\.gif|\.webp/.test(s), f + ' : image externe');
  if (f !== 'index.html') ok(!/https?:\/\//.test(s), f + ' : adresse externe');
});
var jeuJs = fs.readFileSync(path.join(ici, 'jeu.js'), 'utf8'), css = fs.readFileSync(path.join(ici, 'style.css'), 'utf8');
ok(/speechSynthesis/.test(jeuJs) && /fr-FR/.test(jeuJs) && /AudioContext/.test(jeuJs) && /localStorage/.test(jeuJs) && /Paquet\.donner/.test(jeuJs), 'jeu.js : voix, sons, mémoire, paquets');
ok(/prefers-reduced-motion/.test(css) && /prefers-reduced-motion/.test(jeuJs), 'moins de mouvement respecté');
Object.keys(M.GEN).forEach(function (g) { ok([4, 7, 9].some(function (a) { return M.MISSIONS[a].some(function (m) { return m.manches.some(function (x) { return x.gen === g; }); }); }), 'générateur inutilisé : ' + g); });
var ap = path.join(ici, 'apercu.jpg');
if (ok(fs.existsSync(ap), 'apercu.jpg manquant')) {
  var b = fs.readFileSync(ap), i = 2, w = 0, h = 0;
  while (i < b.length) { if (b[i] !== 0xff) break; var mk = b[i + 1], len = b.readUInt16BE(i + 2); if (mk >= 0xc0 && mk <= 0xc3) { h = b.readUInt16BE(i + 5); w = b.readUInt16BE(i + 7); break; } i += 2 + len; }
  ok(w === 640 && h === 360, 'apercu.jpg : ' + w + '×' + h + ' au lieu de 640×360');
}

console.log('\n' + faits + ' contrôles, ' + echecs.length + ' échec' + (echecs.length > 1 ? 's' : ''));
process.exit(echecs.length ? 1 : 0);
