// node verifier.js : contrôle les données du potager avant de les donner aux enfants.
// Chaque mission doit être faisable avec les gestes offerts (on explore les états atteignables pour les expériences et la
// pollinisation), chaque dessin et chaque nom doivent exister, les dates du calendrier doivent tomber juste, et les textes
// doivent être écrits proprement (apostrophes courbes, espace avant « ? ! : ; », pas de trou).
'use strict';
var P = require('./annees.js'), D = require('./dessins-grands.js');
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
['SAISONS', 'NOMS', 'RECOLTES', 'BACS', 'AIDES_BACS', 'AIDES_BETES', 'PARTIES', 'FACTEURS', 'EXPERIENCES', 'ESPECES', 'MISSIONS', 'ETAPES'].forEach(function (k) { textes(P[k], k); });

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
    // toute erreur est expliquée, sans nommer le bon panier
    bacs.forEach(function (b) {
      if (b.id === o.bac) return; var a = o.aide || P.AIDES_BACS[b.id], juste = bacs.filter(function (z) { return z.id === o.bac; })[0].nom.toLowerCase();
      if (!a) non(ou, 'pas d’aide quand on met ' + o.id + ' dans ' + b.nom); else if (m.bacs !== 'parties' && a.toLowerCase().indexOf(juste) >= 0) non(ou, 'l’aide donne la réponse : ' + a);
    });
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
    q.autres.forEach(function (a) { var t = P.AIDES_BETES[a]; if (!t) non(ou, 'pas d’aide pour ' + a); else if (t.toLowerCase().indexOf(P.NOMS[q.bon][0].toLowerCase()) >= 0) non(ou, 'l’aide nomme la bonne réponse : ' + t); });
    if (!q.q || !q.bravo) non(ou, 'manche ' + (i + 1) + ' sans texte');
  });
  return m.manches.length + ' manches';
}
function ordre(ou, m) {
  var avant = -1;
  if (m.cartes.length < 3 || m.cartes.length > 6) non(ou, m.cartes.length + ' images : trop ou trop peu');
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
  x.obs.forEach(function (o) { if (!o.txt || !o.prevu) non(ou, 'observation « ' + o.id + ' » : il faut ce qu’on prévoit et ce qu’on observe'); else if (!/ va /.test(o.prevu)) non(ou, 'une prévision se dit au futur : ' + o.prevu); });
  // ce qu'on verra dans le pot B doit être ce que dit la bonne observation
  var vu = x.depart === 'graine' ? (x.facteur === 'lumiere' ? 'pale' : 'graine') : x.facteur === 'eau' ? 'fane' : x.facteur === 'lumiere' ? 'pale' : 'sain';
  if (vu !== x.bon) non(ou, 'le dessin montrera « ' + vu + ' », la bonne réponse dit « ' + x.bon + ' »');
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
function trouve(ou, m) {
  var cibles = {};
  m.tours.forEach(function (t) {
    if (cibles[t.cible]) non(ou, 'deux fois la même cible : ' + t.cible); cibles[t.cible] = 1;
    [t.cible].concat(t.intrus).forEach(function (id) { dessin(ou, id); nom(ou, id); });
    if (t.intrus.length < 2 || t.intrus.indexOf(t.cible) >= 0 || new Set(t.intrus).size !== t.intrus.length) non(ou, t.cible + ' : il faut au moins deux intrus différents');
    if (!t.indice || !t.bravo) non(ou, t.cible + ' : indice ou bravo manquant');
    if (!/^(il|elle|ils|elles) /.test(t.indice)) non(ou, t.cible + ' : l’indice suit « Cherche … : » et commence par il ou elle');
  });
  return m.tours.length + ' images à reconnaître';
}
function cueillette(ou, m) {
  if (['tomate', 'carotte'].indexOf(m.quoi) < 0) return non(ou, 'on ne sait pas cueillir : ' + m.quoi);
  var d = D.aCueillir(m.quoi, true), v = D.aCueillir(m.quoi, false);
  if (!d.fruit || !v.fruit || /NaN|undefined/.test(d.derriere + d.fruit + d.devant + v.fruit)) non(ou, 'dessin à cueillir troué');
  if (m.n < 3 || m.n > 8) non(ou, m.n + ' à cueillir : trop ou trop peu');
  if (m.vertes) { if (m.vertes >= m.n) non(ou, 'il ne reste rien de mûr'); if (d.fruit === v.fruit) non(ou, 'le fruit vert ressemble au fruit mûr'); ['pasMur', 'murit', 'ensuite'].forEach(function (k) { if (!m[k]) non(ou, 'phrase manquante : ' + k); }); }
  if (m.compter && (m.n > 8 || m.vertes)) non(ou, 'on ne compte que jusqu’à huit, et sans fruits verts');
  if (!m.consigne || !m.fini) non(ou, 'consigne ou phrase de fin manquante');
  return m.n + ' à cueillir' + (m.vertes ? ', dont ' + m.vertes + ' pas encore mûrs' : '') + (m.compter ? ', en comptant' : '');
}
function quiz(ou, m) {
  var q = m.quiz;
  if (!q.tire || q.tire > q.questions.length) non(ou, 'on tire plus de questions qu’il n’y en a');
  q.questions.forEach(function (Q, i) {
    var bons = Q.choix.filter(function (c) { return c.bon; });
    if (Q.choix.length !== 3 || bons.length !== 1) non(ou, 'question ' + (i + 1) + ' : il faut trois réponses, dont une seule bonne');
    Q.choix.forEach(function (c) { if (!c.t || (!c.bon && !c.aide)) non(ou, 'question ' + (i + 1) + ' : une mauvaise réponse sans aide'); });
    if (new Set(Q.choix.map(function (c) { return c.t; })).size !== 3) non(ou, 'question ' + (i + 1) + ' : deux réponses pareilles');
    if (!Q.q || !Q.expl) non(ou, 'question ' + (i + 1) + ' sans explication'); if (Q.dessin) dessin(ou, Q.dessin);
  });
  return q.tire + ' questions tirées parmi ' + q.questions.length;
}
function coches(ou, m) {
  return m.coches.map(function (c, i) {
    var bons = c.options.filter(function (o) { return o.bon; }).length, ids = {}, dit = (c.q.match(/les (\d) bonnes réponses/) || [])[1];
    if (!bons || bons === c.options.length) non(ou, 'conclusion ' + (i + 1) + ' : il faut du vrai et du faux');
    if (+dit !== bons) non(ou, 'conclusion ' + (i + 1) + ' : la consigne annonce ' + dit + ' bonnes réponses, il y en a ' + bons);
    c.options.forEach(function (o) { dessin(ou, o.dessin); if (ids[o.id]) non(ou, 'option en double : ' + o.id); ids[o.id] = 1; if (!o.nom || !o.aide) non(ou, 'option sans nom ou sans aide : ' + o.id); });
    if (!c.fin) non(ou, 'conclusion ' + (i + 1) + ' sans phrase de fin');
    return bons + ' vrais sur ' + c.options.length;
  }).join(' ; ') + ' à cocher';
}
function visite(ou, m) {                   // 4 ans : l'abeille butine chaque fleur une fois
  var d = P.jardin(m.jardin);
  if (d.fleurs.some(function (f) { return f.esp !== d.fleurs[0].esp || f.sexe; }) || !P.ESPECES[d.fleurs[0].esp]) non(ou, 'pour les petits, toutes les fleurs sont de la même espèce');
  if (d.fleurs.length < 4 || d.fleurs.length > 6) non(ou, d.fleurs.length + ' fleurs : trop ou trop peu');
  if (!m.consigne || !m.fruits) non(ou, 'consigne ou phrase des fruits manquante');
  return d.fleurs.length + ' fleurs à butiner';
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

/* ───────── la série difficile ───────── */
function calcule(s) {                       // rejoue les égalités écrites dans les explications : « 4 × 5 = 20 »
  s = s.replace(/\u00a0(cm|°C|%)/g, '').replace(/−/g, '-');
  var re = /((?:-?\d+)(?: (?:[×÷+-]) \d+)+) = (\d+)/g, x, n = 0;
  while ((x = re.exec(s))) { var v = Function('return ' + x[1].replace(/×/g, '*').replace(/÷/g, '/'))(); n++; if (v !== +x[2]) return { faux: x[0] }; }
  return { n: n };
}
function figure(ou, f) {
  var s = D.figure(f); if (/NaN|undefined|Infinity|null/.test(s)) non(ou, 'figure trouée : ' + JSON.stringify(f));
  if (f[0] === 'courbes') f[1].a.concat(f[1].b).forEach(function (h) { if (h < 0 || h > f[1].max || h % 10) non(ou, 'courbe illisible'); });
  if (f[0] === 'thermos') [f[1].a, f[1].b].forEach(function (v) { if (v !== undefined && (v < -15 || v > 20)) non(ou, 'température hors du thermomètre : ' + v); });
}
var REJOUE = {                               // un deuxième calcul, indépendant, à partir de la question et de la figure
  levee: function (x, n) { return n[0] * n[1] / 100; }, taux: function (x) { return x.fig[1].germes.length / x.fig[1].n * 100; }, besoin: function (x, n) { return n[0] / n[1] * 100; },
  colonie: function (x, n) { return n[0] * Math.pow(2, n[2] / n[1]); }, chasse: function (x, n) { return n[0] / n[1] / n[2]; }, equilibre: function (x, n) { return n[0] / (n[2] - n[1]); },
  pluie: function (x, n) { return x.fig[1].L * x.fig[1].l * n[2]; }, arrosoirs: function (x, n) { return Math.ceil(x.fig[1].L * x.fig[1].l * n[0] / n[1]); }, citerne: function (x, n) { return n[0] / (n[1] + n[2]); },
  lecture: function (x, n) { var v = / plante A /.test(x.q) ? x.fig[1].a : x.fig[1].b; return v[n[1] / 5] - v[n[0] / 5]; },
  depasse: function (x) { return 5 * x.fig[1].b.findIndex(function (h, i) { return h > x.fig[1].a[i]; }); },
  vitesse: function (x, n) { var v = / plante A /.test(x.q) ? x.fig[1].a : x.fig[1].b; return (v[n[1] / 5] - v[n[0] / 5]) / (n[1] - n[0]); },
  rang: function (x, n) { return n[1] / n[0] + 1; }, longueur: function (x, n) { return (n[0] - 1) * n[1]; }, recolte: function (x, n) { return n[0] * n[1] - n[2]; },
  seaux: function (x, n) { return n[2] / 3 * (/matière brune \?/.test(x.q) ? 2 : 1); }, tasse: function (x, n) { return n[0] * ({ 'trois quarts': 1 / 4, 'deux tiers': 1 / 3, 'quatre cinquièmes': 1 / 5 })[x.q.match(/les (.+) de son/)[1]]; },
  ecart: function (x) { return x.fig[1].b - x.fig[1].a; }, descente: function (x, n) { return (x.fig[1].a - x.fig[1].b) / n[1]; }, gel: function (x, n) { return (n[0] + n[1] / n[2]) % 24; },
  date: function (x, n) { return jour(x.fig[1].m1, n[0] + n[1]); }, rebours: function (x, n) { return jour(x.fig[1].m2, n[0] - n[1]); },
  echelonner: function (x, n) { return jour(x.fig[1].m1, n[1] + n[2] + n[0] * (/deuxième/.test(x.q) ? 1 : 2)); }
};
function jour(mois, j) { return new Date(2027, P.MOIS.indexOf(mois), j).getDate(); }
function problemes(ou, m) {
  return m.problemes.map(function (nomP) {
    var min = 1e9, max = 0, vus = {}, k;
    for (k = 0; k < 600; k++) {
      var x = P.probleme(nomP), n = (x.q.match(/\d+/g) || []).map(Number), o = ou + '.' + nomP, bon = REJOUE[nomP](x, n);
      if (Math.abs(bon - x.rep) > 1e-9 || x.rep !== Math.round(x.rep) || x.rep < 1 || x.rep > 99999) { non(o, 'réponse ' + x.rep + ', le deuxième calcul donne ' + bon + ' : ' + x.q); break; }
      if (x.aides.length !== 2 || !x.expl) non(o, 'il faut deux aides et une explication');
      if (x.expl.indexOf(String(x.rep)) < 0 && !(x.rep === 1 && /1er/.test(x.expl))) non(o, 'l’explication ne donne pas la réponse : ' + x.expl);
      var c = calcule(x.expl); if (c.faux) { non(o, 'égalité fausse : ' + c.faux); break; } c = calcule(x.aides[1]); if (c.faux) { non(o, 'égalité fausse : ' + c.faux); break; }
      if (x.q.length > 215) non(o, 'question trop longue (' + x.q.length + ')');
      figure(o, x.fig); textes([x.q, x.aides, x.expl], o); min = Math.min(min, x.rep); max = Math.max(max, x.rep); vus[x.q + JSON.stringify(x.fig)] = 1;
    }
    if (Object.keys(vus).length < 15) non(ou + '.' + nomP, 'trop peu de tirages différents : ' + Object.keys(vus).length);
    return nomP + ' ' + min + '–' + max;
  }).join(', ');
}
function comparer(ou, m) {
  m.tests.forEach(function (f) {
    if (!P.TESTS[f]) return non(ou, 'facteur inconnu : ' + f); dessin(ou, P.TESTS[f].dessin);
    for (var k = 0; k < 300; k++) {
      var pots = P.tirerPots(f), n = 0;
      pots.forEach(function (a, i) { pots.forEach(function (b, j) { if (j <= i) return; var d = P.differences(a, b); if (!d.length) non(ou, 'deux pots pareils'); if (d.length === 1 && d[0] === f) n++; else textes(P.aideComparer(f, a, b), ou + '.aide'); }); });
      if (n !== 1) { non(ou, n + ' bonnes paires pour ' + f); break; }
    }
  });
  return m.tests.length + ' comparaisons';
}
function rotation(ou) {
  for (var k = 0; k < 300; k++) {
    var R = P.rotation();
    for (var i = 0; i < 4; i++) {
      if (new Set(R.grille[i]).size !== 4 || new Set(R.grille.map(function (l) { return l[i]; })).size !== 4) non(ou, 'la grille répète une famille');
      if (i && R.grille[i].some(function (v, c) { return v !== (R.grille[i - 1][c] + 1) % 4; })) non(ou, 'l’ordre des familles n’est pas suivi');
    }
    if (new Set(R.donnees).size !== 4) non(ou, 'il faut une case donnée par carré et par année');
  }
  P.FAMILLES.forEach(function (f) { dessin(ou, f.id); });
  return 'rotation de 4 ans';
}
function plans(ou, m) {
  return m.plans.map(function (nomP) {
    var X = P.PLANS[nomP], n = 0, place = {}, utiles = {};
    X.legumes.forEach(function (l) { dessin(ou, l); nom(ou, l); }); textes(X, ou + '.' + nomP);
    (function pose(i, libres) {
      if (i === 6) { var faux = X.regles.map(function (r, j) { return P.respecte(r, place) ? -1 : j; }).filter(function (j) { return j >= 0; }); if (!faux.length) n++; if (faux.length === 1) utiles[faux[0]] = 1; return; }
      libres.forEach(function (c) { place[X.legumes[i]] = c; pose(i + 1, libres.filter(function (z) { return z !== c; })); });
    })(0, [0, 1, 2, 3, 4, 5]);
    if (n < 1 || n > 12) non(ou, nomP + ' : ' + n + ' plans possibles');
    return nomP + ' : ' + n + ' solutions sur 720';
  }).join(', ');
}
function volsMini(nomJardin) {
  var d = P.jardin(nomJardin), file = [[d, 0]], vus = {}, t = 0; vus[JSON.stringify(d)] = 1;
  while (t < file.length) { var x = file[t++]; if (P.jardinFini(x[0])) return x[1]; x[0].fleurs.forEach(function (f, i) { var r = P.butiner(x[0], i).etat, k = JSON.stringify(r); if (!vus[k]) { vus[k] = 1; file.push([r, x[1] + 1]); } }); }
}

/* ───────── les quatre gestes des étapes ───────── */
function semis(ou, m) {
  m.rangs.forEach(function (r, i) {
    dessin(ou, r.dessin); if (r.trous < 4 || r.trous > 5 || r.par < 1 || r.par > 3) non(ou, 'rang ' + (i + 1) + ' : trop de trous ou de graines');
    if (r.consigne.indexOf('mets ' + r.par + ' graine') < 0) non(ou, 'rang ' + (i + 1) + ' : la consigne ne dit pas ' + r.par); if (r.fini.indexOf(r.trous * r.par + ' graines') < 0) non(ou, 'rang ' + (i + 1) + ' : il faut ' + r.trous * r.par + ' graines en tout');
  });
  return m.rangs.length + ' rangs';
}
function arrosage(ou, m) {
  var dose = {}; m.jours.forEach(function (j, i) {
    if (j.plantes.length !== 3) non(ou, 'il faut trois plantes'); if (!j.plantes.some(function (p) { return p[1] > j.pluie; })) non(ou, 'rien à arroser au jour ' + (i + 1));
    j.plantes.forEach(function (p) { dessin(ou, p[0]); nom(ou, p[0]); if (p[1] < 1 || p[1] > 5 || p[1] < j.pluie) non(ou, p[0] + ' : dose impossible'); if (dose[p[0]] && dose[p[0]] !== p[1]) non(ou, p[0] + ' change de dose'); dose[p[0]] = p[1]; });
    if (j.pluie && j.consigne.indexOf(j.pluie + ' goutte') < 0) non(ou, 'la consigne ne dit pas la pluie');
  });
  return m.jours.length + ' jours';
}
function cordeau(ou, m) {
  m.rangs.forEach(function (r) { if (r.dessin !== 'plant') dessin(ou, r.dessin); dessin(ou, r.fleur); var l = []; for (var x = r.pas; x <= r.long; x += r.pas) l.push(x);
    if (r.long % r.pas || r.pas % 5) non(ou, 'le rang ne tombe pas juste'); if (r.consigne.indexOf('tous les ' + r.pas + ' cm') < 0) non(ou, 'la consigne ne dit pas ' + r.pas + ' cm'); if (r.fini.indexOf(l.join(', ')) !== 0) non(ou, 'la suite dite n’est pas ' + l.join(', ')); });
  return m.rangs.length + ' rangs';
}
function mesure(ou, m) {
  m.releves.forEach(function (r) { var e = r.hauteurs.map(function (h, i) { return i ? h - r.hauteurs[i - 1] : 0; }), g = Math.max.apply(null, e), k = e.indexOf(g); dessin(ou, r.plante);
    if (r.hauteurs.length !== 5 || r.hauteurs.some(function (h, i) { return h % r.pas || h > r.max || h < 1 || (i && e[i] <= 0); })) non(ou, r.plante + ' : hauteurs illisibles'); if (e.filter(function (v) { return v === g; }).length > 1) non(ou, r.plante + ' : deux plus grandes poussées');
    if (r.fini.indexOf(g + ' cm') < 0 || (k < 4 && r.fini.indexOf('semaine ' + k + ' et la semaine ' + (k + 1)) < 0) || (k === 4 && !/dernière semaine/.test(r.fini))) non(ou, r.plante + ' : la conclusion ne dit pas la plus grande poussée'); });
  return m.releves.length + ' relevés';
}
textes(P.TESTS, 'TESTS'); textes(P.FAMILLES, 'FAMILLES');

['4', '7', '9'].forEach(function (age) {
  var M = P.MISSIONS[age], ids = {};
  lignes.push('', age + ' ans');
    // la sauvegarde de la première version du jeu : chaque ancienne mission ouvre des missions qui existent
  Object.keys(P.ANCIENNES[age]).forEach(function (v) { P.ANCIENNES[age][v].forEach(function (id) { if (!M.some(function (m) { return m.id === id; })) non(age + ' ans', 'l’ancienne mission « ' + v + ' » mène à une mission inconnue : ' + id); }); if (/-/.test(v)) non(age + ' ans', 'ancien identifiant douteux : ' + v); });
  if (age !== '9' && Object.keys(P.ANCIENNES[age]).length !== 8) non(age + ' ans', 'la première version avait 8 missions par âge');
  M.forEach(function (m, i) {
    var ou = age + ' ans / ' + m.id, detail = [];
    if (ids[m.id]) non(ou, 'identifiant en double'); ids[m.id] = 1;
    var r = P.RECOLTES[m.recolte];
    if (!r || r.faits.length !== 2) non(ou, 'récolte sans fiche complète : ' + m.recolte); dessin(ou, m.recolte);
    if (!m.titre || !m.bravo) non(ou, 'titre ou bravo manquant');
    if (m.titre.length > 32) non(ou, 'titre trop long pour un carré du jardin : ' + m.titre);
    if (!/^[peah][479]-[a-z]+$/.test(m.id) || m.id[0] !== { printemps: 'p', ete: 'e', automne: 'a', hiver: 'h' }[m.saison] || m.id[1] !== age) non(ou, 'identifiant mal formé');
    if (m.type === 'pousse') detail.push(pousse(ou, m));
    else if (m.type === 'experience') detail.push(experience(ou, m));
    else if (m.type === 'calendrier') detail.push(calendrier(ou, m));
    else if (m.type === 'butinage') { detail.push(m.simple ? visite(ou, m) : m.vols ? 'au plus ' + m.vols + ' vols' : butinage(ou, m)); if (m.vols) { var mini = volsMini(m.jardin); if (m.vols !== mini + 1) non(ou, 'il faut ' + mini + ' vols au plus court, et la mission en offre ' + m.vols); if (m.consigne.indexOf(m.vols + ' vols') < 0) non(ou, 'la consigne ne dit pas le nombre de vols'); } }
    else if (m.type === 'trouve') detail.push(trouve(ou, m));
    else if (m.type === 'cueillette') detail.push(cueillette(ou, m));
    else if ({ semis: 1, arrosage: 1, cordeau: 1, mesure: 1 }[m.type]) detail.push({ semis: semis, arrosage: arrosage, cordeau: cordeau, mesure: mesure }[m.type](ou, m));
    else {
      if (m.objets) detail.push(tri(ou, m));
      if (m.problemes) detail.push(problemes(ou, m));
      if (m.tests) detail.push(comparer(ou, m));
      if (m.rotation) detail.push(rotation(ou));
      if (m.plans) detail.push(plans(ou, m));
      if (m.manches) detail.push(amis(ou, m));
      if (m.cartes) detail.push(ordre(ou, m));
      if (m.quiz) detail.push(quiz(ou, m));
      if (m.coches) detail.push(coches(ou, m));
      if (!detail.length && !m.planche) non(ou, 'mission vide');
    }
    lignes.splice(lignes.length - (m.type === 'calendrier' ? m.questions.length : 0), 0, '  ' + String(i + 1).padStart(2) + '. ' + m.saison.padEnd(10) + m.titre.padEnd(30) + (m.planche ? 'planche, ' : '') + detail.join(' ; '));
  });
});

/* ───────── les six étapes : chaque mission dans une seule étape, les quatre saisons partout, des récoltes différentes ───────── */
(function () {
  var vu = {}; if (P.ETAPES.length !== 6) non('ETAPES', 'il en faut six');
  P.ETAPES.forEach(function (e, i) {
    var r = {}; if (e.l.length < 8 || e.l.length > 12) non('étape ' + i, e.l.length + ' missions'); if (!e.fin) non('étape ' + i, 'pas de phrase de fin');
    e.l.forEach(function (id) { var m = P.parId[id]; if (!m) return non('étape ' + i, 'mission inconnue : ' + id); if (vu[id]) non('étape ' + i, 'mission déjà prise : ' + id); vu[id] = 1; if (r[m.recolte]) non('étape ' + i, 'récolte en double : ' + m.recolte); r[m.recolte] = 1; });
    P.SAISONS.forEach(function (s) { var n = e.l.filter(function (id) { return P.parId[id].saison === s.id; }).length; if (n < 2 || n > 3) non('étape ' + i, n + ' missions pour ' + s.le); });
    lignes.push('  étape ' + (i || '★') + ' : ' + e.nom + ', ' + e.l.length + ' missions');
    // l'étape 4 reste dans les nombres entiers : ni pourcentage, ni température sous zéro, ni partage en fractions
    if (i === 4) e.l.forEach(function (id) { (P.parId[id].problemes || []).forEach(function (p) { for (var k = 0; k < 200; k++) { var x = P.probleme(p), t = [x.q, x.expl].concat(x.aides).join(' '); if (/%|−\d|quart|tiers|cinquième|,\d/.test(t) || x.rep > 10000) { non('étape 4', p + ' dépasse l’étape : ' + t.slice(0, 120)); break; } } }); });
  });
  Object.keys(P.parId).forEach(function (id) { if (!vu[id]) non('ETAPES', 'mission dans aucune étape : ' + id); });
})();

Object.keys(P.RECOLTES).forEach(function (r) { if (!['4', '7', '9'].some(function (a) { return P.MISSIONS[a].some(function (m) { return m.recolte === r; }); })) non('RECOLTES', 'fiche que personne ne gagne : ' + r); });
console.log(lignes.join('\n'));
if (erreurs.length) { console.log('\n' + erreurs.length + ' problème(s) :\n - ' + erreurs.join('\n - ')); process.exit(1); }
console.log('\nTout le potager est en ordre.');
