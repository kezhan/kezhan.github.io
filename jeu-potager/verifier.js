// node verifier.js : contrôle les données du potager avant de les donner aux enfants.
// Chaque mission doit être faisable avec les gestes offerts (on explore les états atteignables pour les expériences et la
// pollinisation), chaque dessin et chaque nom doivent exister, les dates du calendrier doivent tomber juste, et les textes
// doivent être écrits proprement (apostrophes courbes, espace avant « ? ! : ; », pas de trou).
'use strict';
var P = require('./donnees.js'), D = require('./dessins.js');
var erreurs = [], lignes = [];
function non(ou, quoi) { erreurs.push(ou + ' : ' + quoi); }
function dessin(ou, id) { if (!D.a(id)) non(ou, 'dessin manquant : ' + id); }
function nom(ou, id) { if (!P.NOMS[id]) non(ou, 'nom manquant : ' + id); }

/* ───────── les textes ───────── */
function textes(x, ou, vus) {
  if (typeof x === 'string') {
    if (/[a-zà-ÿ]/i.test(x) && / /.test(x)) {
      if (/'/.test(x)) non(ou, 'apostrophe droite : ' + x);
      if (/[^ «…]([?!;]|:(?!\/))/.test(x.replace(/\{[A-Za-z]+\}/g, 'x')) && !/^[a-z]+:[mf]$/.test(x)) non(ou, 'espace manquante avant la ponctuation : ' + x);
      if (/  |undefined|NaN| ,| \./.test(x)) non(ou, 'texte troué : ' + x);
      if (/\.\.\./.test(x)) non(ou, 'trois points au lieu de « … » : ' + x);
    }
  } else if (x && typeof x === 'object') Object.keys(x).forEach(function (k) { textes(x[k], ou + '.' + k); });
}
['SAISONS', 'NOMS', 'RECOLTES', 'BACS', 'PARTIES', 'FACTEURS', 'EXPERIENCES', 'ESPECES', 'MISSIONS'].forEach(function (k) { textes(P[k], k); });

/* ───────── les dessins : tous présents, et la plante se dessine à tout âge sans trou ───────── */
Object.keys(D.I).forEach(function (id) { if (typeof D.I[id] !== 'string' || D.I[id].length < 40 || /NaN|undefined/.test(D.I[id])) non('dessins', id + ' est vide ou troué'); });
Object.keys(D.ESPECES).forEach(function (e) {
  for (var t = 0; t <= 1.0001; t += .05) [{}, { pot: 1, soif: t }, { pot: 1, pale: t }, { neige: 1, trou: 100 }, { vide: 1 }].forEach(function (o) {
    var s = D.plante(e, t, o); if (/NaN|undefined|Infinity/.test(s)) non('dessins', 'plante ' + e + ' trouée à t = ' + t.toFixed(2));
  });
});
['hiver', 'printemps', 'ete', 'automne'].forEach(function (s) { if (/NaN|undefined/.test(D.pommier(s))) non('dessins', 'pommier ' + s); });
Object.keys(P.NOMS).forEach(function (id) { dessin('NOMS', id); });
Object.keys(P.BACS).forEach(function (k) { P.BACS[k].forEach(function (b) { dessin('BACS.' + k, b.id); }); });
P.PARTIES.forEach(function (p) { dessin('PARTIES', p.id); if (p.x < 10 || p.x > 190 || p.y < 10 || p.y > 250) non('PARTIES', p.id + ' hors du dessin'); });
P.PARTIES.forEach(function (p, i) { P.PARTIES.forEach(function (q, j) { if (j > i && Math.hypot(p.x - q.x, p.y - q.y) < 40) non('PARTIES', p.id + ' et ' + q.id + ' sont trop près pour un doigt'); }); });

/* ───────── chaque sorte de mission ───────── */
function tri(ou, m) {
  var bacs = P.BACS[m.bacs], ids = {}, servis = {};
  if (!bacs) return non(ou, 'paniers inconnus : ' + m.bacs);
  m.objets.forEach(function (o) {
    dessin(ou, o.id); nom(ou, o.id);
    if (ids[o.id]) non(ou, 'objet en double : ' + o.id); ids[o.id] = 1;
    if (!bacs.some(function (b) { return b.id === o.bac; })) non(ou, o.id + ' va dans un panier qui n’existe pas : ' + o.bac);
    if (!o.dit) non(ou, o.id + ' n’a pas d’explication');
    servis[o.bac] = 1;
  });
  bacs.forEach(function (b) { if (!servis[b.id]) non(ou, 'le panier « ' + b.nom + ' » ne reçoit rien'); });
  if (!/\{[Ll]e\}/.test(m.question)) non(ou, 'la question ne nomme pas l’objet');
  return m.objets.length + ' objets, ' + bacs.length + ' paniers';
}
function amis(ou, m) {
  m.manches.forEach(function (q, i) {
    dessin(ou, q.scene); [q.bon].concat(q.autres).forEach(function (a) { dessin(ou, a); nom(ou, a); });
    if (q.autres.length !== 2 || q.autres.indexOf(q.bon) >= 0 || q.autres[0] === q.autres[1]) non(ou, 'manche ' + (i + 1) + ' : il faut une bonne réponse et deux autres');
    if (!q.q || !q.bravo) non(ou, 'manche ' + (i + 1) + ' sans texte');
  });
  return m.manches.length + ' manches';
}
function ordre(ou, m) {
  var avant = -1;
  if (m.cartes.length < 3 || m.cartes.length > 5) non(ou, m.cartes.length + ' images : trop ou trop peu');
  m.cartes.forEach(function (c) {
    if (c.img[0] === 'plante') { if (!D.ESPECES[c.img[1]]) non(ou, 'plante inconnue : ' + c.img[1]); if (c.img[2] <= avant) non(ou, 'les âges de la plante ne croissent pas'); avant = c.img[2]; }
    else if (c.img[0] === 'pommier') { if (!/^(hiver|printemps|ete|automne)$/.test(c.img[1])) non(ou, 'saison inconnue : ' + c.img[1]); }
    else dessin(ou, c.img[1]);
    if (!c.nom) non(ou, 'image sans nom');
  });
  if (m.aides && m.aides.length !== m.cartes.length) non(ou, 'il faut une aide par image');
  if (!m.consigne) non(ou, 'pas de consigne');
  return m.cartes.length + ' images';
}
function pousse(ou, m) {
  var t = 0;
  if (!D.ESPECES[m.plante]) non(ou, 'plante inconnue : ' + m.plante);
  dessin(ou, m.semence);
  if (m.etapes[0].geste !== 'eau') non(ou, 'une graine a d’abord besoin d’eau');
  m.etapes.forEach(function (e, i) {
    if (['eau', 'soleil', 'dodo'].indexOf(e.geste) < 0) non(ou, 'geste inconnu : ' + e.geste);
    if (e.t <= t) non(ou, 'la plante ne grandit pas à l’étape ' + (i + 1)); t = e.t;
    if (i && e.geste === m.etapes[i - 1].geste) non(ou, 'deux fois le même geste de suite');
    if (!e.dit) non(ou, 'étape ' + (i + 1) + ' sans phrase');
  });
  if (t !== 1) non(ou, 'la plante n’arrive pas à maturité');
  var fin = m.etapes[m.etapes.length - 1].saison || m.saison;
  if (fin !== m.saison && m.plante !== 'tulipe') non(ou, 'la récolte ne tombe pas dans la saison de la mission');
  return m.etapes.length + ' soins : ' + m.etapes.map(function (e) { return e.geste; }).join(', ');
}
function experience(ou, m) {
  var x = P.EXPERIENCES[m.exp], bons = 0, n = 0, F = Object.keys(P.FACTEURS);
  if (!x) return non(ou, 'expérience inconnue : ' + m.exp);
  // les huit réglages possibles du pot B : un seul doit être accepté, celui qui ne change que le facteur étudié
  for (var k = 0; k < 8; k++) {
    var etat = {}; F.forEach(function (f, i) { etat[f] = (k >> i) & 1; });
    var j = P.jugeExperience(x, etat), attendu = F.every(function (f) { return f === x.facteur ? !etat[f] : etat[f]; });
    n++; if (j.ok) bons++;
    if (j.ok !== attendu) non(ou, 'réglage mal jugé : ' + JSON.stringify(etat));
    if (!j.ok && !P.aideExperience(x, j)) non(ou, 'pas d’aide pour ' + JSON.stringify(etat));
    if (!j.ok) textes(P.aideExperience(x, j), ou + '.aide');
  }
  if (bons !== 1) non(ou, bons + ' réglages acceptés au lieu d’un seul');
  if (x.obs.length !== 3 || !x.obs.some(function (o) { return o.id === x.bon; })) non(ou, 'observations : il en faut trois, dont la bonne');
  if (new Set(x.obs.map(function (o) { return o.id; })).size !== 3) non(ou, 'deux observations pareilles');
  return n + ' réglages possibles, 1 seul juste (' + P.FACTEURS[x.facteur].sans + ')';
}
function calendrier(ou, m) {
  return m.questions.map(function (q, i) {
    var c = P.CULTURES[q.plante], cible = P.moisCible(q), semis = P.moisDepart(q), recolte = (semis + c.duree) % 12, t = P.texteCalendrier(q);
    if (!c) { non(ou, 'culture inconnue : ' + q.plante); return ''; }
    dessin(ou, q.plante); nom(ou, q.plante);
    if (c.semis.indexOf(semis) < 0) non(ou, 'question ' + (i + 1) + ' : on ne sème pas ' + c.les + ' en ' + P.MOIS[semis]);
    if (q.sens === 'semis' ? recolte !== q.mois : semis !== q.mois) non(ou, 'question ' + (i + 1) + ' : le compte ne tombe pas juste');
    if (cible === q.mois || c.duree < 1 || c.duree > 11) non(ou, 'question ' + (i + 1) + ' : durée impossible');
    textes(t, ou + '.question'); textes(P.aideCalendrier(q, 1), ou + '.aide'); textes(P.aideCalendrier(q, 2), ou + '.aide');
    lignes.push('        « ' + t + ' » → ' + P.MOIS[cible]);
    return P.MOIS[semis] + ' + ' + c.duree + ' = ' + P.MOIS[recolte];
  }).join(' ; ');
}
var etats = 0;
function butinage(ou, m) {
  // parcours en largeur : existe-t-il une suite de fleurs qui les pollinise toutes ?
  var d = P.jardin(m.jardin), vus = {}, file = [[d, 0]], tete = 0, effets = {};
  vus[JSON.stringify(d)] = 1;
  // et d'abord : quoi que fasse l'enfant, peut-il toujours finir ? (aucun cul-de-sac)
  (function () {
    var tous = {}, f2 = [d], t = 0, k0 = JSON.stringify(d), bon = {}, change = true; tous[k0] = { e: d, vers: [] };
    while (t < f2.length) { var y = f2[t++], ky = JSON.stringify(y); for (var i = 0; i < y.fleurs.length; i++) { var z = P.butiner(y, i).etat, kz = JSON.stringify(z); if (!tous[kz]) { tous[kz] = { e: z, vers: [] }; f2.push(z); } tous[ky].vers.push(kz); } }
    Object.keys(tous).forEach(function (k) { if (P.jardinFini(tous[k].e)) bon[k] = 1; });
    while (change) { change = false; Object.keys(tous).forEach(function (k) { if (!bon[k] && tous[k].vers.some(function (v) { return bon[v]; })) { bon[k] = 1; change = true; } }); }
    var coinces = Object.keys(tous).filter(function (k) { return !bon[k]; }).length;
    if (coinces) non(ou, coinces + ' états sur ' + f2.length + ' sont des culs-de-sac');
    etats = f2.length;
  })();
  while (tete < file.length) {
    var x = file[tete++];
    if (P.jardinFini(x[0])) {
      d.fleurs.forEach(function (f) { if (!P.ESPECES[f.esp]) non(ou, 'espèce inconnue : ' + f.esp); });
      ['pris', 'pollinise', 'mauvais'].forEach(function (e) { if (!effets[e]) non(ou, 'on ne rencontre jamais le cas « ' + e + ' »'); });
      return d.fleurs.length + ' fleurs, ' + x[1] + ' vols au plus court, ' + etats + ' états sans cul-de-sac';
    }
    for (var i = 0; i < x[0].fleurs.length; i++) { var r = P.butiner(x[0], i), c = JSON.stringify(r.etat); effets[r.effet] = 1; if (!vus[c]) { vus[c] = 1; file.push([r.etat, x[1] + 1]); } }
    if (tete > 200000) break;
  }
  non(ou, 'IMPOSSIBLE : aucune suite de vols ne pollinise toutes les fleurs');
  return '✗';
}

['4', '7'].forEach(function (age) {
  var M = P.MISSIONS[age], ids = {}, recoltes = {};
  lignes.push('', age + ' ans');
  if (M.length !== 12) non(age + ' ans', M.length + ' missions au lieu de 12');
  P.SAISONS.forEach(function (s) { var n = M.filter(function (m) { return m.saison === s.id; }).length; if (n !== 3) non(age + ' ans', n + ' missions pour ' + s.le + ' au lieu de 3'); });
  M.forEach(function (m, i) {
    var ou = age + ' ans / ' + m.id, detail = [];
    if (ids[m.id]) non(ou, 'identifiant en double'); ids[m.id] = 1;
    if (recoltes[m.recolte]) non(ou, 'récolte déjà donnée par une autre mission : ' + m.recolte); recoltes[m.recolte] = 1;
    var r = P.RECOLTES[m.recolte];
    if (!r || r.faits.length !== 2) non(ou, 'récolte sans fiche complète : ' + m.recolte); dessin(ou, m.recolte);
    if (!m.titre || !m.bravo) non(ou, 'titre ou bravo manquant');
    if (m.type === 'pousse') detail.push(pousse(ou, m));
    else if (m.type === 'experience') detail.push(experience(ou, m));
    else if (m.type === 'calendrier') detail.push(calendrier(ou, m));
    else if (m.type === 'butinage') detail.push(butinage(ou, m));
    else {
      if (m.objets) detail.push(tri(ou, m));
      if (m.manches) detail.push(amis(ou, m));
      if (m.cartes) detail.push(ordre(ou, m));
      if (!detail.length) non(ou, 'mission vide');
    }
    lignes.splice(lignes.length - (m.type === 'calendrier' ? m.questions.length : 0), 0, '  ' + String(i + 1).padStart(2) + '. ' + m.saison.padEnd(10) + m.titre.padEnd(30) + (m.planche ? 'planche, ' : '') + detail.join(' ; '));
  });
});

console.log(lignes.join('\n'));
if (erreurs.length) { console.log('\n' + erreurs.length + ' problème(s) :\n - ' + erreurs.join('\n - ')); process.exit(1); }
console.log('\nTout le potager est en ordre.');
