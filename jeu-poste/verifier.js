#!/usr/bin/env node
/* La poste des petits facteurs : contrôle des données.
   node verifier.js
   Chaque activité, chaque manche : textes, dessins, et surtout une solution juste pour chaque défi
   (et une seule), des codes postaux et des départements vrais, des sommes de timbres possibles,
   des tournées dont la plus courte est bien la plus courte. Code de sortie 1 au moindre défaut. */
'use strict';
var P = require('./grands.js'), D = require('./dessins.js');

var nb = 0, rates = [], vus = {};
function ok(c, msg) { nb++; if (!c && !vus[msg]) { vus[msg] = 1; rates.push(msg); } return !!c; }
function texte(s, max, ou) {
  if (!ok(typeof s === 'string' && s.trim().length > 1, ou + ' : texte manquant')) return;
  ok(s.length <= max, ou + ' : texte trop long (' + s.length + ' > ' + max + ') « ' + s + ' »');
  ok(!/'/.test(s), ou + ' : apostrophe droite « ' + s + ' »');
  ok(!/ [!?:;»]/.test(s) && !/« /.test(s), ou + ' : espace sécable près de la ponctuation « ' + s + ' »');
  ok(!/[^\u00a0\s(«“][!?;»]/.test(s.replace(/-vous\u00a0\?|…$/g, '')) || /\u00a0[!?;]/.test(s) || !/[!?;]/.test(s), ou + ' : espace manquante avant la ponctuation « ' + s + ' »');
  ok(!/[a-zéèà]\u00a0?:\S/.test(s), ou + ' : deux-points collés « ' + s + ' »');
  ok(!/undefined|NaN|\[object|null/.test(s), ou + ' : texte cassé « ' + s + ' »');
  ok(!/ {2}/.test(s) && s === s.trim(), ou + ' : espace en trop « ' + s + ' »');
  ok(!/\.\.\./.test(s), ou + ' : trois points au lieu de « … » « ' + s + ' »');
  ok(!/\boe|\bOe|coeur|soeur/.test(s), ou + ' : « œ » manquant « ' + s + ' »');
}
function phrase(s, max, ou) { texte(s, max, ou); if (typeof s === 'string') { ok(/^[A-ZÀÉÈÊÇÔ«0-9]/.test(s), ou + ' : pas de majuscule au début « ' + s + ' »'); ok(/[.!?…](\u00a0»)?$/.test(s), ou + ' : pas de ponctuation à la fin « ' + s + ' »'); } }
function dessin(id, ou) { ok(typeof id === 'string' && typeof D.G[id] === 'function', ou + ' : dessin inconnu « ' + id + ' »'); }
function uniques(t, ou) { var v = {}; t.forEach(function (x) { ok(!v[x], ou + ' : en double « ' + x + ' »'); v[x] = 1; }); }

/* ───────── les dessins ───────── */
Object.keys(D.G).forEach(function (id) {
  var s; try { s = D.un(id); } catch (e) { s = ''; ok(false, 'dessin ' + id + ' : ' + e.message); }
  ok(/^<svg[^>]*viewBox/.test(s) && /<\/svg>$/.test(s) && s.length > 150, 'dessin ' + id + ' : pas un SVG complet');
  ok(!/NaN|undefined|Infinity/.test(s), 'dessin ' + id + ' : valeur cassée');
  ok(!/<image|href=|url\(http|<script|<foreignObject/i.test(s), 'dessin ' + id + ' : ressource externe');
  ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, 'dessin ' + id + ' : groupes mal fermés');
});
['', 'joie', 'oups'].forEach(function (h) { [D.plume(h), D.tete(h)].forEach(function (s) { ok(/^<svg/.test(s) && s.length > 400 && !/NaN|undefined/.test(s), 'Plume ' + h); }); });
P.TIMBRES.forEach(function (v) { ok(D.timbre(v).indexOf(v >= 100 ? v / 100 + ' €' : v + ' c') > 0, 'timbre de ' + v + ' : valeur écrite dessus'); });
Object.keys(D.OBJ).forEach(function (o) { texte(D.OBJ[o].nom, 24, 'objet ' + o); });

/* ───────── les tables de référence, recopiées ici une seconde fois : une faute de frappe d'un côté se voit ───────── */
var DEPARTEMENTS_VRAIS = { '06': 'Alpes-Maritimes', '13': 'Bouches-du-Rhône', '29': 'Finistère', '31': 'Haute-Garonne', '33': 'Gironde', '35': 'Ille-et-Vilaine', '40': 'Landes', '44': 'Loire-Atlantique', '47': 'Lot-et-Garonne', '59': 'Nord', '67': 'Bas-Rhin', '69': 'Rhône', '74': 'Haute-Savoie' };
var VILLES_VRAIES = [['Brest', '29200'], ['Quimper', '29000'], ['Rennes', '35000'], ['Saint-Malo', '35400'], ['Nantes', '44000'], ['Saint-Nazaire', '44600'], ['Marseille', '13001'], ['Aix-en-Provence', '13100'], ['Lyon', '69001'], ['Villeurbanne', '69100'],
  ['Toulouse', '31000'], ['Blagnac', '31700'], ['Lille', '59000'], ['Roubaix', '59100'], ['Strasbourg', '67000'], ['Haguenau', '67500'], ['Bordeaux', '33000'], ['Arcachon', '33120'], ['Nice', '06000'], ['Cannes', '06400'], ['Annecy', '74000']];
ok(Object.keys(P.DEPARTEMENTS).length === Object.keys(DEPARTEMENTS_VRAIS).length, 'départements : pas le même nombre que la référence');
Object.keys(P.DEPARTEMENTS).forEach(function (n) { ok(/^\d\d$/.test(n) && DEPARTEMENTS_VRAIS[n] === P.DEPARTEMENTS[n], 'département ' + n + ' : « ' + P.DEPARTEMENTS[n] + ' » n’est pas dans la référence'); });
ok(Object.keys(P.VILLES).length === VILLES_VRAIES.length, 'villes : pas le même nombre que la référence');
VILLES_VRAIES.forEach(function (v) { ok(P.VILLES[v[1]] === v[0], 'ville : ' + v[1] + ' devrait être ' + v[0]); ok(!!P.DEPARTEMENTS[v[1].slice(0, 2)], 'ville ' + v[0] + ' : département ' + v[1].slice(0, 2) + ' absent'); });
Object.keys(P.VILLES).forEach(function (cp) { ok(/^\d{5}$/.test(cp), 'code postal ' + cp + ' : il faut cinq chiffres'); });
ok(P.JOURS.join() === 'lundi,mardi,mercredi,jeudi,vendredi,samedi,dimanche', 'les jours de la semaine');
ok(P.jourApres('samedi', 2) === 'lundi' && P.jourApres('lundi', 7) === 'lundi' && P.jourApres('vendredi', -2) === 'mercredi', 'jourApres');
P.TARIFS.forEach(function (t, i) { ok(i === 0 || (t.max > P.TARIFS[i - 1].max && t.prix > P.TARIFS[i - 1].prix), 'tarifs : ils doivent monter avec le poids'); ok(t.prix % 10 === 0, 'tarif ' + t.prix + ' : pas un multiple de 10 centimes'); });
ok(P.prix(60) === '60\u00a0c' && P.prix(140) === '1\u00a0€\u00a040' && P.prix(200) === '2\u00a0€' && P.prix(105) === '1\u00a0€\u00a005', 'écriture des prix');
ok(P.prixDit(60) === '60 centimes' && P.prixDit(140) === '1 euro 40' && P.prixDit(200) === '2 euros', 'lecture des prix');
ok(P.tarifPour(20) === 0 && P.tarifPour(21) === 1 && P.tarifPour(100) === 1 && P.tarifPour(101) === 2 && P.tarifPour(500) === 3 && P.tarifPour(501) === -1, 'tarifPour : les bornes');
// le moins de timbres possible pour chaque somme (calcul indépendant de P.monnaie)
function moinsDeTimbres(somme) { var m = [0], s, i; for (s = 10; s <= somme; s += 10) { m[s] = Infinity; for (i = 0; i < P.TIMBRES.length; i++) if (s >= P.TIMBRES[i] && m[s - P.TIMBRES[i]] + 1 < m[s]) m[s] = m[s - P.TIMBRES[i]] + 1; } return m[somme]; }
P.TARIFS.forEach(function (t) {
  var r = P.monnaie(t.prix);
  ok(r && r.reduce(function (a, b) { return a + b; }, 0) === t.prix, 'tarif ' + t.prix + ' : pas de somme de timbres');
  ok(r && r.length <= P.MAX_TIMBRES && moinsDeTimbres(t.prix) <= P.MAX_TIMBRES, 'tarif ' + t.prix + ' : il faut plus de ' + P.MAX_TIMBRES + ' timbres');
  ok(t.prix !== 20, 'tarif ' + t.prix + ' : l’erreur d’essai (10 + 10) serait juste');
});
[4, 7, 9].forEach(function (a) { var g = P.GRADES[a]; ok(g[0][0] === 0 && g[g.length - 1][0] === P.ACTIVITES[a].length, 'grades ' + a + ' ans : du début à la dernière activité'); g.forEach(function (x, i) { texte(x[1], 22, 'grade'); ok(i === 0 || x[0] > g[i - 1][0], 'grades ' + a + ' : seuils croissants'); }); });
P.RUES.forEach(function (r) { texte(r, 18, 'rue'); });
ok(P.COTES.impair.every(function (n) { return n % 2 === 1; }) && P.COTES.pair.every(function (n) { return n % 2 === 0; }), 'côtés pair et impair');
// les dates des invitations : un samedi 14 juin et un vendredi 27 juin existent la même année (2025)
ok(new Date(2025, 5, 14).getDay() === 6 && new Date(2025, 5, 27).getDay() === 5 && new Date(2025, 5, 7).getDay() === 6, 'les dates des invitations ne tombent pas les bons jours');

/* ───────── chaque sorte de manche ───────── */
var VUES_CHOIX = ['maisons', 'rue', 'plan', 'image', 'titre', 'texte', 'semaine'], VUES_INFO = ['histoire', 'code', 'tarifs'], VUES_PLACE = ['timbre', 'ordre', 'envNum', 'envVide'];
function options(m, ou) {
  ok(Array.isArray(m.options) && m.options.length >= 2 && m.options.length <= 4, ou + ' : entre 2 et 4 réponses');
  ok(Number.isInteger(m.bon) && m.bon >= 0 && m.bon < m.options.length, ou + ' : la bonne réponse n’est pas dans la liste');
  uniques(m.options.map(function (o) { return o.txt || o.img || JSON.stringify(o.env); }), ou + ' réponses');
  m.options.forEach(function (o, i) {
    if (o.img) dessin(o.img, ou + ' réponse ' + i);
    if (o.txt) texte(o.txt, 80, ou + ' réponse ' + i);
    if (o.dit) phrase(o.dit, 60, ou + ' réponse ' + i + ' (dit)');
    ok(!!(o.img || o.txt || o.env), ou + ' réponse ' + i + ' : vide');
    if (o.env) { o.env.l.forEach(function (l) { texte(l, 24, ou + ' enveloppe'); }); }
  });
}
var controle = {
  choix: function (m, ou, age) {
    ok(VUES_CHOIX.indexOf(m.vue) >= 0, ou + ' : vue inconnue ' + m.vue);
    phrase(m.aide, 150, ou + ' (aide)'); if (m.apres) phrase(m.apres, 130, ou + ' (après)');
    if (m.vue === 'maisons') {
      uniques(m.noms, ou + ' prénoms'); ok(m.noms.length >= 3 && m.noms.length <= 4 && m.bon >= 0 && m.bon < m.noms.length, ou + ' : maisons');
      m.noms.forEach(function (n) { ok(/^[A-ZÉÈÎÏ]{3,5}$/.test(n), ou + ' : prénom en capitales « ' + n + ' »'); });
      var p = m.noms[m.bon], P1 = p.charAt(0) + p.slice(1).toLowerCase();
      ok(m.dit.indexOf(P1) >= 0 && m.aide.indexOf(P1) >= 0 || m.aide.indexOf(p.split('').join(', ')) >= 0, ou + ' : la consigne ne nomme pas ' + P1);
      // tant que les initiales diffèrent, l'initiale suffit ; sinon la consigne doit épeler
      var memes = m.noms.filter(function (n) { return n.charAt(0) === p.charAt(0); }).length > 1;
      ok(!memes || m.dit.indexOf(p.split('').join(', ')) >= 0, ou + ' : même initiale, il faut épeler ' + p);
      ok(memes || m.dit.indexOf('la lettre ' + p.charAt(0)) >= 0, ou + ' : la consigne ne dit pas l’initiale');
    } else if (m.vue === 'rue') {
      ok(m.nums.indexOf(m.bon) >= 0 && m.nums.every(function (n, i) { return n === i + 1; }) && m.nums.length <= 10, ou + ' : numéros');
      ok(m.dit.indexOf('numéro ' + m.bon + '.') >= 0, ou + ' : la consigne ne dit pas le numéro ' + m.bon);
    } else if (m.vue === 'plan') {
      var a = m.adr; ok(P.RUES[a.r] === a.rue && P.COTES.impair.concat(P.COTES.pair).indexOf(a.num) >= 0, ou + ' : adresse hors du plan');
      ok(P.VILLES[a.cp] === a.ville, ou + ' : ville et code postal'); texte(a.qui, 20, ou + ' destinataire');
      ok(m.aide.indexOf(a.rue.replace(/^rue /, '')) >= 0 && m.aide.indexOf('numéro ' + a.num) >= 0, ou + ' : l’aide ne donne pas la bonne adresse');
    } else {
      options(m, ou);
      if (m.img) dessin(m.img, ou);
      if (age === 4) m.options.forEach(function (o, i) { ok(!!o.img && !!o.dit, ou + ' réponse ' + i + ' : à 4 ans, une image et sa phrase dite'); });
      if (m.vue === 'semaine') {
        ok(P.jourApres(m.depart, m.jours) === m.arrivee, ou + ' : ' + m.depart + ' + ' + m.jours + ' jours ≠ ' + m.arrivee);
        ok(m.options[m.bon].txt === (m.inverse ? m.depart : m.arrivee), ou + ' : la bonne réponse n’est pas le bon jour');
        m.options.forEach(function (o) { ok(P.JOURS.indexOf(o.txt) >= 0, ou + ' : « ' + o.txt + ' » n’est pas un jour'); });
        ok(m.dit.indexOf(m.jours + ' jours') >= 0 && m.dit.indexOf(m.inverse ? m.arrivee : m.depart) >= 0, ou + ' : la consigne ne donne pas le jour et la durée');
      }
      if (m.vue === 'texte') { texte(m.carton.titre, 24, ou + ' carton'); m.carton.lignes.forEach(function (l) { texte(l, 110, ou + ' carton'); }); }
      if (m.pli) { var cp = m.pli[2].slice(0, 5); ok(P.VILLES[cp] === m.pli[2].slice(6) && /^\d+ (rue|allée|place) /.test(m.pli[1]), ou + ' : ville du pli'); ok(m.options[m.bon].txt === cp.slice(0, 2) + ' – ' + P.DEPARTEMENTS[cp.slice(0, 2)], ou + ' : le département du pli n’est pas la bonne réponse'); m.options.forEach(function (o) { var d = o.txt.split(' – '); ok(P.DEPARTEMENTS[d[0]] === d[1], ou + ' : département faux « ' + o.txt + ' »'); }); }
    }
  },
  info: function (m, ou) { ok(VUES_INFO.indexOf(m.vue) >= 0, ou + ' : vue inconnue'); texte(m.bouton, 16, ou + ' bouton'); (m.images || []).forEach(function (x) { dessin(x, ou); }); },
  tri: function (m, ou, age) {
    var ids = m.bacs.map(function (b) { return b.id; }); uniques(ids, ou + ' bacs');
    ok(m.bacs.length >= 2 && m.bacs.length <= 4 && m.objets.length >= 4 && m.objets.length <= 8, ou + ' : nombre de bacs ou d’objets');
    m.bacs.forEach(function (b) { texte(b.nom, 20, ou + ' bac'); if (b.img) dessin(b.img, ou + ' bac'); else ok(!!b.gros, ou + ' bac sans image ni numéro'); });
    ids.forEach(function (id) { ok(m.objets.some(function (o) { return o.bac === id; }), ou + ' : rien ne va dans le bac ' + id); });
    m.objets.forEach(function (o, i) {
      var qui = ou + ' objet ' + i;
      ok(ids.indexOf(o.bac) >= 0, qui + ' : bac inconnu ' + o.bac);
      if (o.img) dessin(o.img, qui);
      if (age === 4) phrase(o.dit, 40, qui + ' (dit)');
      if (o.taille) ok({ p: 'petit', g: 'grand' }[o.taille] === o.bac, qui + ' : taille et bac ne vont pas ensemble');
      if (/^(env|pas)(Rouge|Bleu|Vert|Jaune)$/.test(o.img || '')) ok(o.img.slice(3).toLowerCase() === o.bac && new RegExp(o.bac === 'bleu' ? 'bleue' : o.bac === 'vert' ? 'verte' : o.bac).test(o.dit), qui + ' : couleur et bac ne vont pas ensemble');
      if (o.num) { ok((o.num % 2 ? 'impair' : 'pair') === o.bac, qui + ' : ' + o.num + ' n’est pas du côté ' + o.bac); ok(m.bacs.filter(function (b) { return b.id === o.bac; })[0].gros.split(' ').indexOf(String(o.num)) >= 0, qui + ' : le numéro n’est pas écrit sur le bon côté'); }
      if (o.pli) {
        var cp = o.pli[2].slice(0, 5);
        ok(o.pli.length === 3 && /^\d+ (rue|allée|place) /.test(o.pli[1]), qui + ' : il manque le numéro et la rue');
        if (age === 9) { ok(LOIN.some(function (v) { return v[1] === cp && v[0] === o.pli[2].slice(6) && v[2] === o.bac; }), qui + ' : ville, code et sac'); return; }
        ok(P.VILLES[cp] === o.pli[2].slice(6), qui + ' : « ' + o.pli[2] + ' » : la ville ne va pas avec le code');
        ok(o.bac === cp.slice(0, 2), qui + ' : le sac n’est pas celui des deux premiers chiffres');
        var bac = m.bacs.filter(function (b) { return b.id === o.bac; })[0]; ok(bac && bac.gros === o.bac && bac.nom === P.DEPARTEMENTS[o.bac], qui + ' : sac mal nommé');
        texte(o.pli[0], 22, qui); texte(o.pli[1], 24, qui);
      }
      if (o.mot) phrase(o.mot, 70, qui);
    });
    if (m.aide) ids.forEach(function (id) { phrase(m.aide[id], 90, ou + ' aide ' + id); }); else ok(m.aideCode, ou + ' : pas d’aide');
    // le ton : la phrase doit porter un indice sûr de son destinataire
    if (ids.indexOf('maitresse') >= 0) m.objets.forEach(function (o) { ok(o.bac === 'maitresse' ? /Madame/.test(o.mot) && /vous/.test(o.mot) : o.bac === 'mamie' ? /Mamie/.test(o.mot) && !/vous/.test(o.mot) : /Tom/.test(o.mot) && !/vous|Madame/.test(o.mot), ou + ' : indice de ton manquant « ' + o.mot + ' »'); });
  },
  place: function (m, ou, age) {
    ok(VUES_PLACE.indexOf(m.vue) >= 0, ou + ' : vue inconnue'); phrase(m.aide, 150, ou + ' (aide)');
    uniques(m.jetons.map(function (j) { return String(j.trou); }), ou + ' emplacements');
    m.jetons.forEach(function (j, i) { if (j.img) dessin(j.img, ou + ' étiquette ' + i); if (j.txt) texte(j.txt, 80, ou + ' étiquette ' + i); if (age === 4 && m.vue === 'ordre') phrase(j.dit, 50, ou + ' étiquette ' + i); ok(!!(j.img || j.txt), ou + ' étiquette vide'); });
    if (m.vue === 'timbre') ok(m.jetons.length === 1 && m.jetons[0].trou === 'hd' && /en haut, à droite/i.test(m.aide), ou + ' : le timbre va en haut à droite');
    if (m.vue === 'ordre') { ok(m.jetons.every(function (j, i) { return j.trou === i; }), ou + ' : les étiquettes doivent être données dans le bon ordre'); if (m.colonne) ok(m.noms.length === m.jetons.length, ou + ' : un nom par ligne'); }
    if (m.vue === 'envNum') { ok(m.jetons.length === 6 && m.noms.length === 6 && m.jetons.every(function (j, i) { return j.trou === i; }), ou + ' : six parties'); ok(P.VILLES[m.adr.cp] === m.adr.ville && P.VILLES[m.exp.cp] === m.exp.ville, ou + ' : villes et codes'); }
    if (m.vue === 'envVide') { ok(m.jetons.length === 4 && m.jetons[3].trou === 't', ou + ' : trois lignes et un timbre'); var l = m.jetons[2].txt; ok(P.VILLES[l.slice(0, 5)] === l.slice(6), ou + ' : ville et code'); ok(/^\d+ (rue|allée|place) /.test(m.jetons[1].txt) && /^(M\.|Mme) /.test(m.jetons[0].txt), ou + ' : ordre des lignes'); }
  },
  chemin: function (m, ou) {
    phrase(m.aide, 100, ou + ' (aide)');
    var pts = [m.depart].concat(m.maisons);
    ok(m.maisons.length >= 3 && m.maisons.length <= 6, ou + ' : nombre de maisons');
    pts.forEach(function (p, i) {
      ok(p[0] >= 8 && p[0] <= 92 && p[1] >= 10 && p[1] <= 50, ou + ' : point ' + i + ' hors du terrain');
      pts.forEach(function (q, j) { if (j > i) ok(Math.hypot(p[0] - q[0], p[1] - q[1]) >= 16, ou + ' : les points ' + i + ' et ' + j + ' se touchent'); });
    });
  },
  tournee: function (m, ou) {
    var pts = [m.depart].concat(m.maisons); uniques(pts.map(String), ou + ' points');
    pts.forEach(function (p) { ok(Number.isInteger(p[0]) && Number.isInteger(p[1]) && p[0] >= 0 && p[0] <= 6 && p[1] >= 0 && p[1] <= 4, ou + ' : point hors du quartier'); });
    pts.forEach(function (p, i) { pts.forEach(function (q, j) { if (j > i) ok(Math.abs(p[0] - q[0]) + Math.abs(p[1] - q[1]) >= 2, ou + ' : deux points collés'); }); });
    ok(m.maisons.length >= 3 && m.maisons.length <= 5, ou + ' : nombre de maisons');
    // toutes les tournées, recalculées ici sans se servir de donnees.js
    var mini = Infinity, maxi = 0, nbMini = 0, total = 0;
    (function va(fait, reste, d, ici) {
      if (!reste.length) { d += Math.abs(ici[0] - m.depart[0]) + Math.abs(ici[1] - m.depart[1]); total++; if (d < mini) { mini = d; nbMini = 1; } else if (d === mini) nbMini++; if (d > maxi) maxi = d; return; }
      reste.forEach(function (p, i) { va(fait.concat([p]), reste.slice(0, i).concat(reste.slice(i + 1)), d + Math.abs(ici[0] - p[0]) + Math.abs(ici[1] - p[1]), p); });
    })([], m.maisons, 0, m.depart);
    var t = P.tournees(m);
    ok(t.length === total && t[0].d === mini && t[t.length - 1].d === maxi, ou + ' : tournees() ne trouve pas la plus courte (' + t[0].d + ' ≠ ' + mini + ')');
    ok(P.longueur(m.depart, m.maisons, t[0].ordre) === mini, ou + ' : longueur()');
    ok(maxi > mini, ou + ' : toutes les tournées se valent');
    ok(nbMini <= total / 2, ou + ' : trop de tournées gagnantes (' + nbMini + ' sur ' + total + ')');
  },
  timbres: function (m, ou) {
    var i = P.tarifPour(m.poids); ok(i >= 0, ou + ' : ' + m.poids + ' g est hors tarif'); texte(m.objet, 30, ou + ' objet'); dessin(m.img, ou);
    if (m.astuce) phrase(m.astuce, 80, ou + ' astuce');
    ok(P.TARIFS.filter(function (t, k) { return m.poids <= t.max && (k === 0 || m.poids > P.TARIFS[k - 1].max); }).length === 1, ou + ' : pas un seul tarif possible');
  },
  carte: function (m, ou) {
    ok(m.pour.length === 4 && m.images.length === 6 && m.mots.length === 4 && m.dits.length === 4, ou + ' : choix de la carte');
    m.pour.concat(m.images).forEach(function (o) { dessin(o.img, ou); phrase(o.dit, 30, ou); });
    m.pour.forEach(function (o) { texte(o.nom, 12, ou); ok(o.dit === 'Pour ' + o.nom + '.' || o.dit === 'Pour ' + o.nom.charAt(0).toUpperCase() + o.nom.slice(1) + '.', ou + ' : « ' + o.dit + ' »'); });
    m.mots.forEach(function (x) { phrase(x, 26, ou + ' mots'); }); m.dits.forEach(function (x) { phrase(x, 130, ou + ' consigne'); });
    uniques(m.mots, ou + ' mots'); uniques(m.images.map(function (o) { return o.img; }), ou + ' images');
  },
  atelier: function (m, ou) {
    ok(m.appels.length === 3 && m.fins.length >= 3 && m.papiers.length === 4 && m.papiers[0] === 'blanc', ou + ' : atelier');
    m.appels.forEach(function (x) { ok(/^[A-Z][a-zè]+ $/.test(x), ou + ' : formule d’appel « ' + x + ' »'); }); m.fins.forEach(function (x) { phrase(x, 24, ou + ' politesse'); });
  }
};

/* ───────── toutes les activités ───────── */
var total = 0;
/* ───────── la série difficile : les villes recopiées, et chaque calcul refait pas à pas, à partir de ce que l'enfant lit ───────── */
var LOIN = 'Pointe-à-Pitre 97110 971|Basse-Terre 97100 971|Fort-de-France 97200 972|La Trinité 97220 972|Cayenne 97300 973|Kourou 97310 973|Saint-Denis 97400 974|Le Tampon 97430 974|Ajaccio 20000 2A|Porto-Vecchio 20137 2A|Bonifacio 20169 2A|Bastia 20200 2B|Corte 20250 2B|Calvi 20260 2B'.split('|').map(function (l) { return /^(.*) (\d{5}) (\w+)$/.exec(l).slice(1); });
ok(Object.keys(P.LOIN).length === LOIN.length, 'villes lointaines : pas le même nombre');
LOIN.forEach(function (v) { ok(P.LOIN[v[1]] && P.LOIN[v[1]][0] === v[0] && P.LOIN[v[1]][1] === v[2], 'ville lointaine ' + v[0]); });
var UTC = { 'Montréal': -5, 'Fort-de-France': -4, 'Cayenne': -3, 'Dakar': 0, 'La Réunion': 4, 'Tokyo': 9, 'Nouméa': 11 };   // Paris, en hiver : + 1
Object.keys(P.MONDE).forEach(function (v) { ok(P.MONDE[v][0] === UTC[v] - 1, 'décalage de ' + v); });
function fois(n, f) { for (var i = 0; i < n; i++) f(i); }
function payer(n, p) { var s = 0; fois(n, function () { s += p <= 20 ? 60 : p <= 100 ? 90 : p <= 250 ? 140 : p <= 500 ? 230 : NaN; }); return s; }
var REFAIT = {
  lot: function (d) { return payer(d.n, d.p); }, mixte: function (d) { return payer(d.a, d.p) + payer(d.b, d.q); }, rendu: function (d) { return 1000 - payer(d.n, d.p); },
  economie: function (d) { return payer(d.n, d.p) - payer(1, d.n * d.p); }, budget: function (d) { var n = 0; while (payer(n + 1, d.p) <= 1000) n++; return n; },
  volume: function (d) { var v = 0; fois(d.h, function () { v += d.L * d.l; }); return v; }, cubes: function (d) { var v = 0; fois(d.h, function () { fois(d.l, function () { v += d.L; }); }); return v; },
  limite: function (d) { var r = 5000 - d.e; fois(d.n, function () { r -= d.p; }); return r; }, camion: function (d) { var c = 0, r = d.T; while (r > 0) { r -= d.s; c++; } return c; },
  trajet: function (d) { var m = 0; while (d.a + m !== d.b) m++; return m; }, nuit: function (d) { var m = 0; while ((d.a + m) % 1440 !== d.b) m++; return m; },
  route: function (d) { return d.d / (d.v / 60); }, echelle: function (d) { var s = 0; fois(d.c, function () { s += d.m; }); return s; },
  ailleurs: function (d) { return d.h - 1 + UTC[d.v]; }, retourParis: function (d) { return d.h - UTC[d.v] + 1; },
  vol: function (d) { return d.h - 1 + { 'Montréal': 8, 'Fort-de-France': 9, 'Cayenne': 9, 'Dakar': 6, 'La Réunion': 11 }[d.v] + UTC[d.v]; },
  codes: function (d) { var n = 0; for (var i = 0; i < 100000; i++) if (('0000' + i).slice(-5).indexOf(d.deb) === 0) n++; return n; }
};
var ALPHA = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';
function avance(m, n) { return m.split('').map(function (c) { return ALPHA[(ALPHA.indexOf(c) + n) % 26]; }).join(''); }
controle.calcul = function (m, ou) {
  var t = m.d ? m : P.tirer(m.gen), k = t.d.k, b = t.bon; ou += ' ' + k;
  ok(Math.abs(REFAIT[k](t.d) - b) < 1e-6, ou + ' : réponse ' + b + ', recalculée ' + REFAIT[k](t.d) + ' ' + JSON.stringify(t.d));
  ok(Number.isInteger(b) && b > 0 && b < 1000000, ou + ' : réponse impossible à taper ' + b);
  if (t.unite === 'h') ok(b < 24, ou + ' : une heure au-delà de 23');
  ok(t.fait.replace(/\u00a0/g, '').indexOf(String(b)) >= 0, ou + ' : l’explication ne donne pas la réponse « ' + t.fait + ' »');
  phrase(t.dit, 130, ou); phrase(t.aide, 150, ou + ' aide'); phrase(t.fait, 190, ou + ' explication'); Object.keys(t.pieges).forEach(function (p) { ok(+p !== b && +p > 0, ou + ' piège'); phrase(t.pieges[p], 110, ou + ' piège'); });
  ok(t.lignes.length >= 2 && t.lignes.length <= 3, ou + ' : lignes'); t.lignes.forEach(function (l) { dessin(l[0], ou); texte(String(l[1]), 24, ou); ok(!/undefined|NaN/.test(l[2]) && String(l[2]).length > 0, ou + ' : valeur'); });
};
function secret(t, ou) {
  var code = t.d.k === 'encoder', juste = code ? avance(t.d.m, t.d.n) : t.d.m; ou += ' ' + t.d.k;
  ok(t.options[t.bon].txt === juste, ou + ' : bonne réponse'); ok(t.options.filter(function (o) { return o.txt === juste; }).length === 1, ou + ' : deux bonnes réponses');
  ok(t.carton.lignes[0] === (code ? t.d.m : avance(t.d.m, t.d.n)) && t.carton.lignes[1].indexOf('A → ' + ALPHA[t.d.n] + ', B → ' + ALPHA[t.d.n + 1]) > 0, ou + ' : carton ou clé'); ok(t.options.every(function (o) { return o.txt.length === juste.length; }), ou + ' : la longueur trahit la réponse');
}
P.ACTIVITES[9].forEach(function (a) { a.manches.forEach(function (m) { if (!m.gen) return; for (var i = 0; i < 1500; i++) { var t = P.tirer(m.gen); if (m.t === 'calcul') controle.calcul(t, a.id); else { secret(t, a.id); phrase(t.dit, 130, a.id); controle.choix(t, a.id, 9); } } }); });

[4, 7, 9].forEach(function (age) {
  var liste = P.ACTIVITES[age];
  ok(liste.length === ({ 4: 8, 7: 10, 9: 9 })[age], age + ' ans : nombre d’activités');
  uniques(liste.map(function (m) { return m.id; }), age + ' ans : identifiants');
  uniques(liste.map(function (m) { return m.nom; }), age + ' ans : noms');
  liste.forEach(function (a) {
    var ou = age + ' ans · ' + a.id;
    ok(/^[a-z0-9]+$/.test(a.id), ou + ' : identifiant bizarre');
    texte(a.nom, 28, ou + ' nom'); texte(a.quoi, 60, ou + ' quoi'); phrase(a.retenir, 170, ou + ' à retenir'); phrase(a.vrai, 110, ou + ' pour de vrai'); dessin(a.img, ou);
    ok(Array.isArray(a.manches) && a.manches.length >= 1 && a.manches.length <= 9, ou + ' : nombre de manches');
    a.manches.forEach(function (m, i) {
      if (m.gen) { total++; return ok(P.GENRES.indexOf(m.gen) >= 0, ou + ' : tirage inconnu ' + m.gen); }   // déjà contrôlé plus haut, 1500 fois
      var qui = ou + ' manche ' + i; total++;
      if (!ok(typeof controle[m.t] === 'function', qui + ' : sorte inconnue ' + m.t)) return;
      if (m.t === 'carte' || m.t === 'timbres') ok(!m.dit, qui + ' : la consigne est faite par le jeu'); else phrase(m.dit, age === 4 ? 200 : 230, qui + ' (consigne)');
      controle[m.t](m, qui, age);
    });
  });
});
// la progression : à 4 ans, jamais plus de 4 réponses ; l'atelier libre vient en dernier à 7 ans
ok(P.ACTIVITES[7][9].id === 'atelier' && P.ACTIVITES[7][9].manches[0].t === 'atelier', 'l’atelier d’écriture doit clore les 7 ans');
ok(P.ACTIVITES[7].some(function (a) { return a.manches.some(function (m) { return m.vue === 'tarifs' && /inventés/.test(m.dit); }); }), 'les tarifs doivent être annoncés comme inventés');
ok(P.ACTIVITES[7].some(function (a) { return a.manches.some(function (m) { return m.vue === 'semaine' && /inventé/.test(m.dit); }); }), 'les délais doivent être annoncés comme inventés');
// aucune marque postale réelle
var toutLeTexte = JSON.stringify(P.ACTIVITES);
ok(!/La Poste|Colissimo|Chronopost|[Ll]ettre verte|Mondial Relay|\bUPS\b|\bDHL\b|FedEx|Amazon/.test(toutLeTexte), 'une marque réelle s’est glissée dans les textes');

// le moment « comprendre l'autre » (autre.html)
var autre = require('../joueurs/outils/autre-verifier.js')(__dirname); ok(!autre.length, 'le chien qui aboie : ' + autre.join(' ; '));

if (rates.length) { console.log(rates.map(function (r) { return '✗ ' + r; }).join('\n')); console.log('\n' + rates.length + ' défaut(s) sur ' + nb + ' contrôles'); process.exit(1); }
console.log('Tout est bon : ' + nb + ' contrôles, ' + total + ' manches, ' + (P.ACTIVITES[4].length + P.ACTIVITES[7].length + P.ACTIVITES[9].length) + ' activités, ' + Object.keys(D.G).length + ' dessins.');
