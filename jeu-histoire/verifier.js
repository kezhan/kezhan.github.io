// node jeu-histoire/verifier.js : toutes les missions des deux âges. L'intrus vient bien d'un autre temps (et lui seul), les images et
// les inventions se rangent d'une seule façon, chaque question a une bonne réponse et une seule, chaque erreur a son explication,
// chaque dessin existe. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var f = { window: {}, document: {}, console: console };
['dessins.js', 'scenes.js', 'donnees.js'].forEach(function (n) { vm.runInNewContext(fs.readFileSync(path.join(__dirname, n), 'utf8'), f); });
var H = f.window.Histoire, D = f.window.Dessins, SC = f.window.Scenes, OB = H.OBJETS, EP = {};
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function texte(t, ou) {
  if (typeof t !== 'string' || !t.trim()) { verif(false, ou + ' : texte vide'); return; }
  var nu = t.replace(/<sup>e<\/sup>/g, 'e').replace(/J\.-C\./g, 'JC');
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

function reponses(l, ou, oui) {
  verif(l.length === 3, ou + ' : ' + l.length + ' réponses au lieu de trois');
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
var total = 0;
[4, 7].forEach(function (age) {
  var M = H.MISSIONS[age], ids = M.map(function (m) { return m.id; });
  verif(uniques(ids), age + ' ans : deux missions ont le même nom de code'); verif(uniques(M.map(function (m) { return m.titre; })), age + ' ans : deux missions ont le même titre');
  Object.keys(EP).forEach(function (e) { verif(M.some(function (m) { return m.ep === e; }), age + ' ans : aucune mission à l’époque ' + e); });
  M.forEach(function (m) {
    var ou = age + ' ans, « ' + m.titre + ' »'; total++;
    texte(m.titre, ou); phrase(m.consigne, ou); phrase(m.note, ou); dessin(m.souvenir, ou); if (age === 4) phrase(m.dit, ou);
    if (!EP[m.ep] || !JEUX[m.type]) { verif(false, ou + ' : époque ou jeu inconnu'); return; }
    if (m.manches) verif(m.manches.length >= 2, ou + ' : trop courte'); JEUX[m.type](m, ou, age);
  });
});
soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + total + ' missions.');
process.exit(soucis.length ? 1 : 0);
