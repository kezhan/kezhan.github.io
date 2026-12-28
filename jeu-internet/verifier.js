// node jeu-internet/verifier.js [graines]
// Relit toutes les données et prouve, tirage après tirage, que chaque question a une seule bonne réponse
// (ou exactement le nombre de réponses annoncé dans la consigne). Relit aussi les textes et les dessins.
// La réponse est recalculée ici à partir des situations, sans se fier au moteur du jeu quand c'est possible.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var M = require('./grands.js'), R = M.R, GRAINES = +process.argv[2] || 400, fautes = {}, preuves = {}, nFautes = 0;
function ko(ou, quoi) { var c = ou + ' : ' + quoi; if (!fautes[c]) { fautes[c] = 1; nFautes++; } }
function sur(ok, ou, quoi) { if (!ok) ko(ou, quoi); return ok; }
function prouve(sorte) { preuves[sorte] = (preuves[sorte] || 0) + 1; }
function distincts(l) { return l.every(function (x, i) { return l.indexOf(x) === i; }); }
function norme(s) { return String(s).replace(/\u2060/g, '').replace(/\u00a0/g, ' '); }

/* ── les dessins : dessins.js tourne dans un faux navigateur ── */
var boite = { window: {}, document: { createElement: function () { return { getContext: function () { return null; } }; } }, Math: Math, console: console }; boite.window.document = boite.document;
vm.runInNewContext(fs.readFileSync(path.join(__dirname, 'dessins.js'), 'utf8'), boite); var D = boite.window.Dessins;
function dessin(nom, ou) { if (!nom) { ko(ou, 'dessin absent'); return; } try { var s = D.un(nom); sur(typeof s === 'string' && s.length > 60 && !/undefined|NaN/.test(s), ou, 'dessin « ' + nom + ' » vide ou abîmé'); } catch (e) { ko(ou, 'dessin « ' + nom + ' » introuvable'); } }

/* ── les réseaux : longueur la plus courte et nombre de routes les plus courtes, par un parcours en largeur écrit ici ── */
function routes(g, de) {
  var dist = {}, nb = {}, file = [de], x; dist[de] = 0; nb[de] = 1;
  while (file.length) { x = file.shift(); g.fils.forEach(function (f) {
    if (f.coupe) return; var y = f.a === x ? f.b : f.b === x ? f.a : null; if (!y) return;
    if (dist[y] === undefined) { dist[y] = dist[x] + 1; nb[y] = nb[x]; file.push(y); } else if (dist[y] === dist[x] + 1) nb[y] += nb[x];
  }); }
  return { long: dist.Z, nb: nb.Z || 0 };
}
function croise(p, q, r, s) { function o(a, b, c) { return (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]); } return o(p, q, r) * o(p, q, s) < -1e-9 && o(r, s, p) * o(r, s, q) < -1e-9; }
function distance(p, a, b) { var dx = b[0] - a[0], dy = b[1] - a[1], t = Math.max(0, Math.min(1, ((p[0] - a[0]) * dx + (p[1] - a[1]) * dy) / (dx * dx + dy * dy))); return Math.hypot(p[0] - a[0] - t * dx, p[1] - a[1] - t * dy); }

/* ── une preuve par sorte de manche ── */
var P = {};
function bacDe(quoi, mot) { var l = R[quoi].filter(function (x) { return norme(x.mot) === norme(mot); }); return l.length === 1 ? l[0].bac : null; }
P.tri = function (d, ou) {
  var ids = d.bacs.map(function (b) { return b.id; }); sur(ids.length === 2 && ids[0] !== ids[1], ou, 'il faut deux bacs différents'); sur(d.items.length === d.n, ou, 'il manque des cartes');
  sur(distincts(d.items.map(function (x) { return x.mot; })), ou, 'carte en double');
  d.items.forEach(function (x) { sur(ids.filter(function (b) { return b === x.bac; }).length === 1 && bacDe(d.quoi, x.mot) === x.bac, ou, '« ' + x.mot + ' » n’a pas un seul bac'); sur(x.aide, ou, 'pas d’aide pour « ' + x.mot + ' »'); if (!x.photo) dessin(x.img, ou); });
  ids.forEach(function (b) { sur(d.items.some(function (x) { return x.bac === b; }), ou, 'le bac ' + b + ' ne sert à rien'); }); d.bacs.forEach(function (b) { dessin(b.img, ou); });
};
P.choix = function (d, ou) {
  sur(d.txt, ou, 'pas de consigne'); sur(d.options.filter(function (o) { return o.ok; }).length === 1, ou, 'il faut une seule bonne réponse'); sur(d.options.length >= 3, ou, 'moins de trois réponses');
  sur(distincts(d.options.map(function (o) { return o.nom || o.mot; })), ou, 'deux réponses pareilles'); d.options.forEach(function (o) { sur(o.ok || o.aide, ou, 'pas d’aide pour « ' + (o.mot || o.nom) + ' »'); if (o.img) dessin(o.img, ou); });
  if (d.presents) { var absents = []; for (var i = 1; i <= d.total; i++) if (d.presents.indexOf(i) < 0) absents.push(i); sur(absents.length === 1 && distincts(d.presents), ou, 'il doit manquer un seul paquet'); sur(d.options.filter(function (o) { return d.presents.indexOf(+o.mot) < 0; }).length === 1 && +d.options.filter(function (o) { return o.ok; })[0].mot === absents[0], ou, 'le paquet manquant n’est pas la bonne réponse'); }
  if (d.code) { var bon = norme(d.options.filter(function (o) { return o.ok; })[0].mot); d.options.forEach(function (o) { if (!o.ok) sur(norme(o.mot).length * 2 < bon.length, ou, 'un mauvais mot de passe est trop long'); }); }
  if (d.img) dessin(d.img, ou);
};
P.poser = function (d, ou) {
  var ids = d.cibles.map(function (c) { return c.id; }); sur(distincts(ids), ou, 'deux places pareilles');
  d.items.forEach(function (x) { sur(ids.indexOf(x.cible) >= 0, ou, 'pièce sans place'); sur(x.aide, ou, 'pièce sans aide'); if (x.img) dessin(x.img, ou); }); d.cibles.forEach(function (c) { if (c.img) dessin(c.img, ou); });
  if (d.genre === 'lieux') { sur(ids.every(function (k) { return d.items.some(function (x) { return x.cible === k; }); }), ou, 'une place reste vide'); d.items.forEach(function (x) { sur(R.coucher.filter(function (y) { return y.img === x.img && y.cible === x.cible; }).length === 1, ou, x.mot + ' : place incertaine'); }); return; }
  sur(d.items.length === ids.length && distincts(d.items.map(function (x) { return x.cible; })), ou, 'pièces et places ne vont pas une à une');
  if (d.genre === 'maisons') d.items.forEach(function (x) { sur(d.cibles.filter(function (c) { return c.signe === x.signe && c.teinte === x.teinte; }).length === 1, ou, 'lettre pour plusieurs maisons'); if (d.mode === 'signe') sur(d.cibles.filter(function (c) { return c.signe === x.signe; }).length === 1, ou, 'signe en double'); });
  if (d.genre === 'cases' || d.genre === 'duo') { d.items.forEach(function (x) { sur(d.cibles.filter(function (c) { return c.num === x.num && c.qui === x.qui && c.teinte === x.teinte; }).length === 1, ou, 'paquet pour plusieurs places'); }); sur(d.message && d.items.every(function (x) { return norme(d.message).indexOf(norme(x.mot)) >= 0; }), ou, 'message incomplet'); }
  if (d.genre === 'phrases' || d.genre === 'besoins') sur(distincts(d.cibles.map(function (c) { return c.mot || c.img; })), ou, 'deux places se ressemblent');
};
P.reseau = function (d, ou) {
  var g = d.g, r = routes(g, 'A'); sur(r.nb === 1, ou, r.nb + ' routes les plus courtes au départ');
  if (!d.court) { // à 4 ans : un seul chemin possible, même sans compter
    var n = 0; (function va(x, vu) { if (x === 'Z') { n++; return; } M.voisins(g, x).forEach(function (y) { if (vu.indexOf(y) < 0) va(y, vu.concat(y)); }); })('A', ['A']); sur(n === 1, ou, n + ' chemins possibles');
  }
  if (g.panne) {
    sur(M.plusCourts(g, 'A')[0].indexOf(g.panne.la) > 0, ou, 'la panne n’est pas sur la route'); g.fils.forEach(function (f) { if (f.id === g.panne.coupe) { sur(!f.coupe, ou, 'câble déjà coupé'); f.coupe = true; } if (f.id === g.panne.repare) { sur(f.coupe, ou, 'câble pas coupé'); f.coupe = false; } });
    r = routes(g, g.panne.la); sur(r.nb === 1, ou, r.nb + ' routes les plus courtes après la panne');
  }
  if (r.nb) M.plusCourts(g, 'A').forEach(function (c) { sur(c.length - 1 === routes(g, 'A').long, ou, 'le jeu et la preuve ne comptent pas pareil'); });
  var K = Object.keys(g.places); g.fils.forEach(function (f, i) {
    sur(g.places[f.a] && g.places[f.b], ou, 'fil ' + f.id + ' vers nulle part'); K.forEach(function (k) { if (k !== f.a && k !== f.b) sur(distance(g.places[k], g.places[f.a], g.places[f.b]) > 0.1, ou, 'le fil ' + f.id + ' passe sur ' + k); });
    g.fils.slice(i + 1).forEach(function (h) { sur(!croise(g.places[f.a], g.places[f.b], g.places[h.a], g.places[h.b]), ou, 'les fils ' + f.id + ' et ' + h.id + ' se croisent'); });
  });
};
P.fenetre = function (d, ou) { sur(d.fen.length === d.n && distincts(d.fen), ou, 'fenêtres en double'); sur(d.etoiles > d.n, ou, 'pas assez d’étoiles'); d.fen.forEach(function (f) { sur(f.dire && f.aide && f.mot, ou, 'fenêtre incomplète'); dessin(f.img, ou); }); };
P.maison = function (d, ou) { var G = R.grands.map(function (x) { return x.img; }); sur(d.qui.length === d.n && distincts(d.qui.map(function (x) { return x.img; })), ou, 'habitants en double'); sur(d.qui.filter(function (x) { return G.indexOf(x.img) >= 0; }).length === 1, ou, 'il faut un seul grand'); d.qui.forEach(function (x) { sur(!!x.ok === (G.indexOf(x.img) >= 0), ou, 'grand mal marqué'); sur(x.ok || x.dit, ou, 'pas d’aide'); dessin(x.img, ou); }); };
P.gestes = function (d, ou) { sur(d.suite.length >= 3 && distincts(d.suite), ou, 'gestes'); };
P.ordre = function (d, ou) { sur(distincts(d.etapes.map(function (e) { return e.mot; })), ou, 'étapes pareilles'); sur(distincts(d.melange) && d.melange.length === d.etapes.length, ou, 'mélange incomplet'); sur(d.melange.some(function (x, i) { return x !== i; }), ou, 'déjà dans l’ordre'); d.etapes.forEach(function (e) { sur(e.indice, ou, 'étape sans indice'); dessin(e.img, ou); }); };
function pieces(d, n, ou) { sur(d.pieces.filter(function (p) { return p.ok; }).length === n && d.n === n, ou, 'il faut ' + n + ' bonnes pièces'); sur(d.pieces.length > n, ou, 'aucune mauvaise pièce'); sur(distincts(d.pieces.map(function (p) { return p.mot; })), ou, 'pièces pareilles'); d.pieces.forEach(function (p) { sur(p.ok || p.aide, ou, 'pièce sans aide'); if (p.img) dessin(p.img, ou); }); }
P.mots = function (d, ou) { pieces(d, 3, ou); sur(/trois/.test(d.txt), ou, 'la consigne n’annonce pas trois mots'); }; P.passe = function (d, ou) { pieces(d, 4, ou); sur(/quatre/.test(d.txt), ou, 'la consigne n’annonce pas quatre pièces'); };
P.enquete = function (d, ou) {
  var q = d.q, f = []; // les indices faibles, reconnus à leurs mots
  if (/marque qui vend|sans nom/.test(norme(q.qui))) f.push('qui'); if (/ans$|dernier$/.test(norme(q.quand))) f.push('quand'); if (/^Non|recopient/.test(q.ailleurs)) f.push('ailleurs');
  sur(f.length <= 1, ou, '« ' + q.info + ' » : plusieurs indices clochent'); sur((f[0] || 'rien') === q.faible, ou, '« ' + q.info + ' » : l’indice marqué n’est pas le bon'); sur(q.dit, ou, 'pas d’explication'); dessin(q.img, ou);
};
var NOMBRES = { une: 1, deux: 2, trois: 3 };
P.photo = function (d, ou) {
  var z = d.p.zones; sur(z.filter(function (x) { return x.ok; }).length === 1, ou, d.p.id + ' : il faut une seule erreur'); sur(D.PHOTOS[d.p.id], ou, 'photo ' + d.p.id + ' absente');
  z.forEach(function (a, i) { sur(a.dit, ou, 'zone sans explication'); sur(a.z[0] >= 0 && a.z[1] >= 0 && a.z[0] + a.z[2] <= 160 && a.z[1] + a.z[3] <= 100, ou, d.p.id + ' : zone ' + i + ' hors de la photo'); sur(a.z[2] >= 20 && a.z[3] >= 20, ou, d.p.id + ' : zone ' + i + ' trop petite'); z.slice(i + 1).forEach(function (b) { sur(a.z[0] + a.z[2] <= b.z[0] + 0.01 || b.z[0] + b.z[2] <= a.z[0] + 0.01 || a.z[1] + a.z[3] <= b.z[1] + 0.01 || b.z[1] + b.z[3] <= a.z[1] + 0.01, ou, d.p.id + ' : deux zones se chevauchent'); }); });
};
P.page = function (d, ou) {
  var pubs = d.blocs.filter(function (b) { return b.pub; }), mot = /^(\S+) publicités/.exec(d.txt); sur(mot && NOMBRES[mot[1].toLowerCase()] === pubs.length, ou, 'la consigne n’annonce pas ' + pubs.length + ' publicités'); sur(d.blocs.length === d.n && distincts(d.blocs), ou, 'blocs en double');
  d.blocs.forEach(function (b) { var dit = /Publicité|Sponsorisé|Annonce|partenariat|payé par|Offert par/.test(b.tag + ' ' + b.txt); sur(dit === !!b.pub, ou, '« ' + b.titre + ' » : l’indice de publicité ne correspond pas'); sur(b.dit, ou, 'bloc sans explication'); dessin(b.img, ou); });
};
P.texte = function (d, ou) { var k = d.phrases.filter(function (p) { return p.ok; }).length, n = d.mode === 'pub' ? 1 : d.mode === 'cacher' ? 2 : 3; sur(k === n, ou, d.titre + ' : ' + k + ' phrases à trouver au lieu de ' + n); sur(n === 1 ? /la phrase/.test(d.txt) : new RegExp(n === 2 ? 'deux' : 'trois').test(d.txt), ou, 'la consigne n’annonce pas le bon nombre'); sur(distincts(d.phrases.map(function (p) { return p.mot; })), ou, 'phrases pareilles'); d.phrases.forEach(function (p) { sur(p.dit, ou, 'phrase sans explication'); }); dessin(d.qui, ou); };
var VRAI = { pieuvre: false, araignee: true, pommes: false, baleine: false, manchot: false, soleil: true, calendrier: false, papillon: true, planete: true, velo: false, livre: false, carnet: true, neige: false };      // relu à la main
P.robot = function (d, ou) { sur(d.q.vrai === VRAI[d.q.img], ou, d.q.dit + ' : vrai ou faux ?'); sur(d.q.preuve && d.q.pourquoi, ou, 'pas de preuve'); dessin(d.q.img, ou); };

/* ── la série difficile : chaque tirage calculé est refait autrement ── */
function compte(n, l) { var t = 0; for (var i = 0; i < n; i++) t += l; return t; }
var REFAIT = {
  binaire: function (c) { var v = 0; c.b.split('').forEach(function (x) { v = v + v + (x === '1' ? 1 : 0); }); return v; }, debit: function (c) { var s = 0, r = 0; while (r < c.t) { r += c.v; s++; } return r === c.t ? s : -1; },
  photos: function (c) { var r = compte(1000, c.g), n = 0; while (r >= c.p) { r -= c.p; n++; } return r ? -1 : n; }, paquets: function (c) { var n = 0, r = c.t; while (r > 0) { r -= c.c; n++; } return n; },
  codes: function (c) { var t = 1; for (var i = 0; i < c.n; i++) t = compte(c.c, t); return t; }, robotcodes: function (c) { return +('1' + '00000'.slice(0, c.n)) / c.v; }
};
function calculs(d, ou) {
  var c = d.calc; if (!c) return; var bon = d.options.filter(function (o) { return o.ok; })[0];
  if (c.k === 'points') { var p = c.l.map(function (x) { return [compte(x[1], 3) + compte(x[2], 5), x[0]]; }).sort(function (a, b) { return b[0] - a[0]; }); sur(p[0][0] > p[1][0] && norme(bon.mot).indexOf(p[0][1] + ' :') === 0, ou, 'points : ' + JSON.stringify(c)); c.l.forEach(function (x) { sur(d.options.some(function (o) { return norme(o.mot).indexOf(x[0] + ' : ' + x[1] + (x[1] > 1 ? ' vues, ' : ' vue, ') + (x[2] || 'aucun') + ' cœur') === 0; }), ou, 'les vues et les cœurs ne sont pas écrits'); }); return; }
  sur(REFAIT[c.k](c) === bon.val && +norme(bon.mot).replace(/ /g, '') === bon.val, ou, c.k + ' : ' + bon.mot + ' au lieu de ' + REFAIT[c.k](c) + ' ' + JSON.stringify(c)); sur(d.options.length === 4 && distincts(d.options.map(function (o) { return o.val; })), ou, 'il faut quatre nombres différents');
}
P.lampes = function (d, ou) { var n = 0; for (var k = 0; k < Math.pow(2, d.n); k++) { var s = 0; d.valeurs.forEach(function (v, i) { if (k & (1 << i)) s += v; }); if (s === d.but) n++; } sur(n === 1 && d.valeurs.length === d.n, ou, n + ' façons de faire ' + d.but); };
P.cesar = function (d, ou) { var A = 'ZABCDEFGHIJKLMNOPQRSTUVWXYZ'; var m = d.lettres.map(function (x) { for (var i = 0; i < d.cle9; i++) x = x === 'A' ? 'Z' : A[A.indexOf(x, 1) - 1]; return x; }).join(''); sur(m === d.mot9 && d.cle9 > 0 && d.cle9 < 26 && /^[A-Z]+$/.test(m) && d.mot9.length === d.n && norme(d.txt).indexOf('avancé de ' + d.cle9 + ' ') > 0, ou, 'mot mal chiffré : ' + d.mot9); };
var choixSimple = P.choix; P.choix = function (d, ou) {
  choixSimple(d, ou); calculs(d, ou); if (!d.adresse) return;
  d.options.forEach(function (o) { var hote = o.mot.split('/')[0].split('.').slice(-2).join('.'); sur((hote === d.adresse + '.example') === !!o.ok, ou, 'adresse mal jugée : ' + o.mot); sur(/\.(example|test)$/.test(hote), ou, 'adresse qui pourrait exister : ' + o.mot); });
};

/* ── les textes : tout ce que l'enfant ou le parent peut lire ── */
var textes = 0, LIBRES = /^(k|mot9|adresse|genre|id|img|ico|teinte|t|quoi|mode|bac|cible|photo|bulle|faible|qui|c|f|o|but|ant|la|coupe|repare)$/;
function lire(o, ou, vu) {
  if (!o || typeof o !== 'object' || vu.indexOf(o) >= 0) return; vu.push(o);
  Object.keys(o).forEach(function (k) {
    if (typeof o[k] !== 'string') { lire(o[k], ou + '.' + k, vu); return; } if (LIBRES.test(k) && !(k === 'qui' && /infos/.test(ou))) return; var s = o[k]; textes++;
    sur(s.indexOf("'") < 0, ou, 'apostrophe droite : ' + s); sur(!/ [?!:;»]/.test(s) && !/« /.test(s), ou, 'espace ordinaire devant un signe : ' + s); sur(!/ {2}|^ | $/.test(s), ou, 'espace en trop : ' + s);
    sur(!/[\u{1F000}-\u{1FAFF}\u2600-\u27BF]/u.test(s), ou, 'emoji : ' + s); sur((s.match(/«/g) || []).length === (s.match(/»/g) || []).length, ou, 'guillemets : ' + s); sur(!/[^.]\.\.(?!\.)|\?\?|,,/.test(s), ou, 'ponctuation : ' + s);
    if (/^(aide|dit|savoir|pourquoi|retenir|preuve|veut|question|indice)$/.test(k) && s) { sur(/^[«A-ZÀÉÊÇŒÔ0-9]/.test(s), ou, 'sans majuscule : ' + s); sur(/[.?!»)…]$/.test(s), ou, 'sans point final : ' + s); }
    if (k === 'txt' && !/blocs/.test(ou)) sur(s.length <= 112, ou, 'consigne trop longue (' + s.length + ') : ' + s); if (/^(aide|savoir|indice)$/.test(k)) sur(s.length <= 120, ou, 'aide trop longue (' + s.length + ') : ' + s);
  });
}
lire({ R: R, M4: M.MISSIONS[4], M7: M.MISSIONS[7], M9: M.MISSIONS[9], ordres: M.ORDRES }, '', []);

/* ── tous les tirages ── */
[4, 7, 9].forEach(function (age) {
  var L = M.MISSIONS[age]; sur(L.length >= 8, age + ' ans', 'moins de huit missions'); sur(distincts(L.map(function (m) { return m.id; })), age + ' ans', 'deux missions de même nom');
  L.forEach(function (m) {
    var ou0 = age + ' ans, ' + m.id; sur(m.retenir && m.parents && m.parents.mot && m.parents.question, ou0, 'il manque le savoir ou le mot aux parents'); dessin(m.ico, ou0);
    var varie = m.manches.map(function () { return {}; });
    for (var g = 1; g <= GRAINES; g++) { var rnd = M.alea(g * 1000 + age), vus = {}; m.manches.forEach(function (x, i) {
      var ou = ou0 + ', manche ' + (i + 1), d; try { d = M.concret(x, rnd, vus); } catch (e) { ko(ou, 'tirage impossible : ' + e.message); return; }
      varie[i][JSON.stringify([d.items, d.options, d.pieces, d.q, d.p, d.blocs, d.phrases, d.qui, d.fen, d.g, d.melange, d.txt])] = 1; sur(d.txt, ou, 'pas de consigne'); sur(d.savoir || d.t === 'enquete' || d.t === 'robot', ou, 'pas de savoir'); P[d.t](d, ou); prouve(d.t + (d.calc ? ' ' + d.calc.k : '')); if (age === 9 && g <= 60) lire(d, ou, []);
    }); }
    m.manches.forEach(function (x, i) { if (x.t !== 'gestes') sur(Object.keys(varie[i]).length >= 3, ou0 + ', manche ' + (i + 1), 'toujours le même tirage'); });
  });
});
// chaque situation de chaque réserve sert au moins une fois dans la réserve elle-même : aucune paire de textes identiques
Object.keys(R).forEach(function (k) { sur(distincts(R[k].map(function (x) { return JSON.stringify(x); })), 'réserve ' + k, 'situation en double'); });

/* ── les fichiers : rien d'extérieur, sauf la police ── */
['index.html', 'jeu.js', 'dessins.js', 'donnees.js', 'grands.js', 'style.css'].forEach(function (f) {
  var s = fs.readFileSync(path.join(__dirname, f), 'utf8'); (s.match(/https?:\/\/[^\s"')]+/g) || []).forEach(function (u) { sur(/^https:\/\/fonts\.(googleapis|gstatic)\.com|^http:\/\/www\.w3\.org/.test(u), f, 'adresse extérieure ' + u); });
  sur(!/<input|<textarea|contenteditable|prompt\(|fetch\(|XMLHttpRequest|sendBeacon/i.test(s), f, 'champ de saisie ou envoi');
});

/* ── la deuxième page, « L’œil qui enquête » ── */
var oeil = require('./image/verifier.js')(); oeil.fautes.forEach(function (f) { ko('image.html', f); });

console.log('Preuves par sorte de manche (' + GRAINES + ' tirages par manche) :'); Object.keys(preuves).sort().forEach(function (k) { console.log('  ' + k + ' : ' + preuves[k]); });
console.log('L’œil qui enquête : ' + oeil.cartes + ' cartes, ' + oeil.textes + ' textes, ' + oeil.images + ' vraie(s) image(s).'); console.log(textes + ' textes relus, ' + (M.MISSIONS[4].length + M.MISSIONS[7].length + M.MISSIONS[9].length) + ' missions.');
if (nFautes) { console.log('\n' + nFautes + ' problème(s) :'); Object.keys(fautes).forEach(function (f) { console.log('  - ' + f); }); process.exit(1); }
console.log('Tout est bon : chaque question a une seule bonne réponse.');
