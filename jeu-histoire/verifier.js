// node jeu-histoire/verifier.js : toutes les missions des quatre séries (3 ans, 4 ans, 7 ans, 9 à 12 ans). L'intrus vient bien d'un autre temps (et lui seul), les images et
// les inventions se rangent d'une seule façon, chaque question a une bonne réponse et une seule, chaque erreur a son explication,
// chaque dessin existe. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var f = { window: {}, document: {}, console: console };
['dessins.js', 'scenes.js', 'donnees.js', 'petits.js', 'grands.js'].forEach(function (n) { vm.runInNewContext(fs.readFileSync(path.join(__dirname, n), 'utf8'), f); });
var H = f.window.Histoire, D = f.window.Dessins, SC = f.window.Scenes, OB = H.OBJETS, EP = {};
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function texte(t, ou) {
  if (typeof t !== 'string' || !t.trim()) { verif(false, ou + ' : texte vide'); return; }
  var nu = t.replace(/<sup>(er|e)<\/sup>/g, '$1').replace(/J\.-C\./g, 'JC');
  verif(nu === nu.trim() && !/ {2}|\b(?:undefined|null|NaN)\b|\[object|�|[<>{}\\]|'|\.\.\.| [,.]/.test(nu), ou + ' : signe étrange dans « ' + t + ' »');
  verif(!/[^\s\u00a0!?…][!?;:»]|«\S/.test(nu.replace(/«\u00a0/g, '« ')), ou + ' : espace oubliée dans « ' + t + ' »');
}
function phrase(t, ou) { texte(t, ou); verif(/[.!?…]$/.test(t || ''), ou + ' : pas de point final dans « ' + t + ' »'); }
function dessin(id, ou) { verif(D.a(id), ou + ' : dessin manquant ' + id); }

/* L'âge de chaque chose, en années, écrit ici à part : c'est lui qui donne l'ordre. */
var AGE = { avant: 66e6, p: 20000, e: 4500, g: 2000, m: 800, d: 500, t: 100, x: 20, apres: 5500 };
var INVENTE = { feu: 400000, roue: 5500, ecriture: 5300, imprimerie: 570, vapeur: 250, ampoule: 145 };
function ans(quand) { var m = /il y a environ ([\d\s\u00a0]+) ?ans/.exec(quand); if (m) return +m[1].replace(/\D/g, ''); m = /vers (\d{4})/.exec(quand); return m ? 2025 - m[1] : NaN; }
function range(ages, ou) { verif(ages.every(function (a, i) { return !i || a < ages[i - 1]; }), ou + ' : pas rangé du plus ancien au plus récent (' + ages.join(', ') + ')'); }

verif(H.EPOQUES.length === 6, 'six époques');
H.EPOQUES.forEach(function (e) {
  EP[e.id] = e; var ou = 'époque ' + e.nom;
  verif(e.ans === AGE[e.id] && ans(e.quand) === e.ans, ou + ' : la date écrite et la date comptée ne vont pas ensemble');
  ['nom', 'court', 'au', 'sous'].forEach(function (k) { texte(e[k], ou); }); phrase(e.repere, ou);
  verif(e.objets.length >= 6 && uniques(e.objets), ou + ' : six objets différents');
  e.objets.forEach(function (id) { var o = OB[id]; verif(!!o && o.ep === e.id, ou + ' : ' + id + ' n’est pas de cette époque'); if (o) { phrase(o.dit, id); phrase(o.fait, id); } });
  verif(!!SC.CACHES[e.id], ou + ' : rien pour cacher les objets'); verif(SC.scene(e.id).length > 500, ou + ' : scène vide');
});
range(H.EPOQUES.map(function (e) { return e.ans; }), 'les époques');
Object.keys(OB).forEach(function (id) { var o = OB[id]; dessin(id, 'objet'); verif(o.ep in AGE, id + ' : époque inconnue ' + o.ep); texte(o.un, id); texte(o.le, id);
  verif(/^une? /.test(o.un) && (/^un /.test(o.un) ? /^(le |l’)/ : /^(la |l’)/).test(o.le), id + ' : « ' + o.un + ' » et « ' + o.le + ' » ne s’accordent pas'); });
Object.keys(H.INVENTIONS).forEach(function (id) { var v = H.INVENTIONS[id]; dessin(v.ic, 'invention ' + id); texte(v.nom, id); phrase(v.repere, id); verif(Math.abs(ans(v.quand) - INVENTE[id]) <= 10, id + ' : date « ' + v.quand + ' » inattendue'); });

function reponses(l, ou, oui, n) {
  verif(n ? l.length >= n && l.length <= 4 : l.length === 3, ou + ' : ' + l.length + ' réponses au lieu de trois');
  verif(l.filter(function (r) { return r.ok; }).length === 1, ou + ' : il faut une bonne réponse, et une seule');
  verif(uniques(l.map(function (r) { return r.t; })), ou + ' : deux fois la même réponse');
  l.forEach(function (r) { texte(r.t, ou); if (r.ic) dessin(r.ic, ou); if (r.ok) { if (oui) phrase(r.plus, ou); verif(!r.non, ou + ' : la bonne réponse est aussi refusée'); } else phrase(r.non, ou); });
}
var JEUX = {
  intrus: function (m, ou, age) {
    var ep = EP[m.ep];
    m.manches.forEach(function (z, i) {
      var la = ou + ', manche ' + (i + 1), o = OB[z.intrus]; dessin(z.intrus, la); if (!o) return;
      verif(o.ep === 'avant' || AGE[o.ep] < ep.ans, la + ' : ' + z.intrus + ' existait déjà à cette époque');
      verif(ep.objets.indexOf(z.intrus) < 0, la + ' : l’intrus est un objet de l’époque');
      verif(z.n >= 3 && z.n <= ep.objets.length && z.n + 1 <= SC.PLACES.length, la + ' : pas assez d’objets ou de places');
      if (age === 4) verif(o.ep === 'x', la + ' : la voix dit « cherche un objet d’aujourd’hui », et ' + z.intrus + ' n’en est pas un');
      else { phrase(z.q, la); phrase(z.bravo, la); verif(z.q.indexOf(o.le.replace(/ (ancien|électrique|spatiale)$/, '')) >= 0, la + ' : la question ne parle pas de l’intrus'); reponses(z.raisons, la); }
    });
    verif(uniques(m.manches.map(function (z) { return z.intrus; })), ou + ' : deux fois le même intrus');
  },
  cache: function (m, ou) {
    var ep = EP[m.ep], lot = m.chercher.concat(m.leurres || [], m.reserve || []);
    verif(uniques(lot), ou + ' : un objet en double'); lot.forEach(function (id) { verif(ep.objets.indexOf(id) >= 0, ou + ' : ' + id + ' n’est pas de l’époque'); });
    verif(m.consigne.indexOf('les ' + m.chercher.length + ' objets') >= 0 || m.consigne.indexOf('les ' + m.chercher.length + '\u00a0objets') >= 0, ou + ' : la consigne n’annonce pas ' + m.chercher.length + ' objets');
    verif(m.dit.indexOf([, 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'][m.chercher.length] + ' objets') >= 0, ou + ' : la voix n’annonce pas le bon nombre');
    (m.garde || []).forEach(function (id) { verif(m.chercher.indexOf(id) >= 0, ou + ' : ' + id + ' toujours cherché mais pas dans la liste'); });
    verif(m.chercher.length + (m.leurres || []).length <= SC.PLACES.length, ou + ' : pas assez de places dans le paysage');
  },
  habille: function (m, ou) {
    texte(m.qui, ou); verif(uniques(m.etapes.map(function (e) { return e.partie; })), ou + ' : deux fois la même partie du corps');
    m.etapes.forEach(function (e) {
      var la = ou + ', ' + e.partie; phrase(e.q, la); phrase(e.oui, la);
      verif(e.choix.length === 3 && uniques(e.choix) && e.choix.indexOf(e.bon) >= 0, la + ' : la bonne pièce doit être proposée une fois');
      var faux = e.choix.filter(function (id) { return id !== e.bon; });
      verif(faux.slice().sort().join() === Object.keys(e.non).sort().join(), la + ' : une explication par erreur, et pas plus'); faux.forEach(function (id) { phrase(e.non[id], la); });
      var vus = e.choix.map(function (id) { return D.piece(e.partie, id); }), vide = e.partie === 'main' ? '' : D.piece(e.partie, 'rien-du-tout');
      verif(uniques(vus) && vus.indexOf(vide) < 0, la + ' : une pièce n’est pas dessinée'); if (e.partie === 'main') e.choix.forEach(function (id) { dessin(id, la); });
    });
  },
  ordre: function (m, ou) { m.manches.forEach(function (z, i) { var la = ou + ', manche ' + (i + 1); verif(z.cartes.length >= 2, la + ' : trop peu d’images'); phrase(z.aide, la); z.cartes.forEach(function (id) { dessin(id, la); }); range(z.cartes.map(function (id) { return id === 'feu' ? INVENTE.feu : AGE[(OB[id] || {}).ep]; }), la); }); },
  vie: function (m, ou) { verif(m.questions.length === 4, ou + ' : quatre questions'); m.questions.forEach(function (q) { var la = ou + ', ' + q.cat; phrase(q.q, la); dessin(q.ic, la); reponses(q.choix, la, true);
    q.choix.forEach(function (c) { var o = OB[c.ic]; if (c.ok && o) verif(o.ep === 'x' ? false : AGE[o.ep] >= EP[m.ep].ans, la + ' : le dessin ' + c.ic + ' n’existait pas encore'); }); }); },
  frise: function (m, ou) { verif(m.cartes.every(function (c) { return EP[c]; }), ou + ' : époque inconnue'); range(m.cartes.map(function (c) { return AGE[c]; }), ou); },
  inventions: function (m, ou) {
    range(m.cartes.map(function (c) { return INVENTE[c]; }), ou);
    for (var i = 1; i < m.cartes.length; i++) { var a = m.cartes[i - 1], b = m.cartes[i], proches = INVENTE[a] / INVENTE[b] < 1.2;
      verif(proches === (m.egaux || []).some(function (g) { return g.indexOf(a) >= 0 && g.indexOf(b) >= 0; }), ou + ' : ' + a + ' et ' + b + (proches ? ' ont presque le même âge, il faut accepter les deux ordres' : ' n’ont pas le même âge')); }
  }
};
/* ---------- 3 ans : deux images qui ne se ressemblent pas ---------- */
JEUX.deux = function (m, ou) {
  verif(m.questions.length > m.n && m.n === 3, ou + ' : trois questions tirées de quatre'); verif(uniques(m.questions.map(function (q) { return q.q; })), ou + ' : question en double');
  m.questions.forEach(function (q) { phrase(q.q, ou); phrase(q.oui, ou); phrase(q.non, ou); dessin(q.bon, ou); dessin(q.faux, ou); verif(!!OB[q.bon] && !!OB[q.faux] && q.bon !== q.faux, ou + ' : deux images différentes'); verif((q.q + q.oui + q.non).length < 190, ou + ' : trop long pour un petit'); });
};
/* ---------- 9 à 12 ans. Les dates, écrites ici une deuxième fois (année ou intervalle), et les calculs refaits autrement : en avançant année par année. ---------- */
var DATES = { jo: -776, qadesh: -1274, marathon: -490, alesia: -52, vesuve: 79, finrome: 476, charlemagne: 800, notredame: 1163, colomb: 1492, marignan: 1515, bastille: 1789, metro: 1900, lune: 1969 };
var MOTS_DATES = { 'Jeux olympiques ont lieu': -776, Qadesh: -1274, 'bataille de Marathon': -490, 'vaincu à Alésia': -52, Pompéi: 79, 'dernier empereur romain': 476, 'Charlemagne est couronné': 800, 'Notre-Dame': 1163, 'traverse l’Atlantique': 1492, Marignan: 1515, Bastille: 1789, 'métro de Paris': 1900, 'sur la Lune': 1969 };
function suivante(a) { return a === -1 ? 1 : a + 1; }      // pas d'année zéro
function compter(a, b) { var n = 0; while (a !== b) { a = suivante(a); n++; } return n; }
function siecleDe(an) { var s = an < 0 ? -1 : 1, n = 1, fin = 100; while (Math.abs(an) > fin) { n++; fin += 100; } return s * n; }
function romain(t) { var V = { I: 1, V: 5, X: 10 }, n = 0; t.split('').forEach(function (c, i) { n += V[c] < V[t[i + 1]] ? -V[c] : V[c]; }); return n; }
function litSiecle(t) { var m = /^le ([IVX]+)<sup>(er|e)<\/sup> siècle(.*)$/.exec(t); return m ? romain(m[1]) * (/avant/.test(m[3]) ? -1 : 1) : NaN; }
function nombre(t) { return +t.replace(/<[^>]+>/g, '').replace(/\D/g, ''); }
JEUX.enquete = function (m, ou) {
  verif(m.n >= 4 && m.questions.length >= m.n, ou + ' : ' + m.questions.length + ' questions pour ' + m.n + ' demandées'); verif(uniques(m.questions.map(function (q) { return q.q; })), ou + ' : question en double');
  if (m.doc) { texte(m.doc.titre, ou); texte(m.doc.source, ou); verif(/écrit pour le jeu/.test(m.doc.source), ou + ' : le document doit dire qu’il est écrit pour le jeu'); m.doc.html.split(/<[^>]+>/).forEach(function (t) { if (t.trim()) texte(t.trim(), ou + ', document'); }); }
  m.questions.forEach(function (q) {
    var la = ou + ', « ' + q.q.slice(0, 40) + ' »', bon = q.choix.filter(function (c) { return c.ok; })[0]; q = JSON.parse(JSON.stringify(q)); phrase(q.q.replace(/<\/?b>/g, ''), la);
    q.choix.forEach(function (c) { ['plus', 'non', 't'].forEach(function (k) { if (c[k]) c[k] = c[k].replace(/<\/?b>/g, ''); }); }); reponses(q.choix, la, true, 3);
    verif(!q.choix.some(function (c) { return /^(Oui, )?(les deux|toutes)/i.test(c.t); }), la + ' : réponse fourre-tout');
    if (q.calc === 'siecle') {
      var cle = Object.keys(MOTS_DATES).filter(function (k) { return q.q.indexOf(k) >= 0; }); verif(cle.length === 1 && MOTS_DATES[cle[0]] === q.dates[0], la + ' : date inattendue ' + q.dates[0]);
      verif(nombre(q.q.replace(/I<sup>er<\/sup>/, '').replace(/J\.-C\./, '')) === Math.abs(q.dates[0]) && /avant/.test(q.q) === q.dates[0] < 0, la + ' : la date écrite n’est pas la bonne');
      q.choix.forEach(function (c) { verif((litSiecle(c.t) === siecleDe(q.dates[0])) === !!c.ok, la + ' : ' + c.t + ' est mal jugé'); });
    }
    if (q.calc === 'duree') { var n = compter(q.dates[0], q.dates[1]); q.dates.forEach(function (d) { verif(q.q.indexOf(String(Math.abs(d))) >= 0, la + ' : ' + d + ' n’est pas dans la question'); }); q.choix.forEach(function (c) { verif((nombre(c.t) === n) === !!c.ok, la + ' : ' + c.t + ' au lieu de ' + n); }); }
  });
};
var REPERES = { outils: -3300000, feu: -400000, lascaux: -18000, villages: -8000, ecrit: -3300, kheops: -2600, jeux: -776, alesia: -52, charles: 800, colomb: 1492, edison: 1879 };
JEUX.reperes = function (m, ou) {
  range(m.cartes.map(function (c) { return -REPERES[c]; }), ou);
  m.cartes.forEach(function (c) { var v = H.REPERES[c], ly = /il y a ([\d\u00a0 ]+)ans/.exec(v.quand), s = /^([IVX]+)<sup>/.exec(v.quand); texte(v.nom, ou); phrase(v.repere, ou); dessin(v.ic, ou); verif(v.an === REPERES[c], ou + ' : date de ' + c);
    if (ly) verif(Math.abs(nombre(ly[1]) - (2000 - v.an)) <= 0.02 * nombre(ly[1]), ou + ' : « ' + v.quand + ' »'); else if (s) verif(romain(s[1]) * (/avant/.test(v.quand) ? -1 : 1) === siecleDe(v.an), ou + ' : siècle de ' + c); else verif(nombre(v.quand.replace(/J\.-C\./, '')) === Math.abs(v.an) && /avant/.test(v.quand) === v.an < 0, ou + ' : « ' + v.quand + ' »'); });
};
// les calculs écrits à la main dans les questions
[[2026 >= 2019], [1923 - 1910 === 13 && 1923 < 1936], [1930 + 13 === 1943], [1950 + 14 === 1964], [(6 - 3) + (16 - 13) === 6], [2019 - 1882 === 137], [830 - 814 === 16], [1964 - 814 === 1150], [1876 - 1520 === 356], [1492 - 1450 === 42], [2600 - 30 === 2570], [compter(-30, 1969) > 1950 && compter(-30, 1969) < 2050],
  [Date.UTC(1522, 8, 6) - Date.UTC(1519, 8, 20) < 3 * 365 * 864e5 && Date.UTC(1522, 8, 6) - Date.UTC(1519, 8, 20) > 2.9 * 365 * 864e5]].forEach(function (x, i) { verif(x[0], 'calcul écrit n° ' + (i + 1)); });
[3, 4, 7, 9].forEach(function (a) { var l = H.AGES[a]; verif(l.length === H.MISSIONS[a].length && l.every(function (x, i) { return !i || x >= l[i - 1]; }), a + ' ans : un niveau par mission, de plus en plus haut'); });
verif(H.MISSIONS[9].length >= 8, 'au moins huit grandes missions');
// jamais « 4 ans » ni « 7 ans » dans un texte (outils-jeux/ages.js le cherche aussi à l'écran)
[3, 4, 7, 9].forEach(function (a) { verif(!/(^|\D)[47][ \u00a0]ans/.test(JSON.stringify(H.MISSIONS[a])), a + ' ans : un âge d’étiquette est écrit'); });
var total = 0;
[3, 4, 7, 9].forEach(function (age) {
  var M = H.MISSIONS[age], ids = M.map(function (m) { return m.id; });
  verif(uniques(ids), age + ' ans : deux missions ont le même nom de code'); verif(uniques(M.map(function (m) { return m.titre; })), age + ' ans : deux missions ont le même titre');
  Object.keys(EP).forEach(function (e) { verif(M.some(function (m) { return m.ep === e; }), age + ' ans : aucune mission à l’époque ' + e); });
  M.forEach(function (m) {
    var ou = age + ' ans, « ' + m.titre + ' »'; total++;
    texte(m.titre, ou); phrase(m.consigne, ou); phrase(m.note, ou); dessin(m.souvenir, ou); if (age <= 4) phrase(m.dit, ou);
    if (!EP[m.ep] || !JEUX[m.type]) { verif(false, ou + ' : époque ou jeu inconnu'); return; }
    if (m.manches) verif(m.manches.length >= 2, ou + ' : trop courte'); JEUX[m.type](m, ou, age);
  });
});
soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + total + ' missions.');
process.exit(soucis.length ? 1 : 0);
