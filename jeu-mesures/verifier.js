// node verifier.js : prouve que chaque défi de l'atelier a une solution atteignable avec les instruments fournis.
// Pour chaque établi, on tire 400 séries de défis (toutes les graines de 0 à 399) et, pour chaque défi :
//   - Mesures.resoudre construit un état gagnant avec les seuls gestes offerts à l'enfant, et Mesures.juge doit l'accepter ;
//   - on refait les comptes à part, sans se fier au jeu : sommes de masses, plus court chemin des transvasements,
//     conversions, réponses des problèmes (relues dans le texte même de l'énoncé), graduations, longueurs qui tiennent sur la règle ;
//   - une mauvaise réponse voisine doit être refusée, et recevoir une aide.
// On relit aussi les textes : espaces insécables devant « ? ! : » et entre un nombre et son unité, apostrophes, unités écrites juste.
// (Le jeu lui-même se rejoue dans un navigateur avec node outils/jouer.js.)
'use strict';
var M = require('./donnees.js'), D = require('./dessins.js');
var erreurs = [], compte = {}, NB = '\u00a0', GRAINES = 400;
var dites = {};
function non(ou, quoi) { if (dites[quoi]) return; dites[quoi] = 1; if (erreurs.length < 80) erreurs.push(ou + ' : ' + quoi); }      // chaque défaut une seule fois, avec le premier défi où il apparaît
function somme(t) { return t.reduce(function (s, x) { return s + x; }, 0); }

/* ───────── les textes ───────── */
var UNITES = Object.keys(M.UNITES);
function texte(ou, t) {
  if (typeof t !== 'string' || !t) { non(ou, 'texte vide'); return; }
  if (/ [?!:;]/.test(t)) non(ou, 'espace ordinaire devant une ponctuation haute : « ' + t + ' »');
  if (/[^\u00a0][?!;]/.test(t.replace(/…/g, '')) && /[^\s\u00a0(][?!;]/.test(t)) non(ou, 'pas d’espace insécable devant ? ! ; : « ' + t + ' »');
  if (/[A-Za-zéèàêç»)]:/.test(t)) non(ou, 'pas d’espace insécable devant « : » : « ' + t + ' »');
  if (/'/.test(t)) non(ou, 'apostrophe droite : « ' + t + ' »');
  if (/\d (mm|cm|km|kg|dL|cL|min|m|g|L|h|s)(?![A-Za-zÀ-ÿ])/.test(t)) non(ou, 'espace ordinaire entre un nombre et son unité : « ' + t + ' »');
  if (/\d(mm|cm|km|kg|dL|cL|ml|dl|cl|Kg|KG|gr)\b/.test(t)) non(ou, 'unité collée ou mal écrite : « ' + t + ' »');
  if (/(?<![A-Za-zÀ-ÿ])(dl|cl|ml|Kg|kgs|grs|cms|mms|Cm|Mm)(?![A-Za-zÀ-ÿ])/.test(t)) non(ou, 'abréviation fautive : « ' + t + ' »');
  if (/\s\s/.test(t) || /^\s|\s$/.test(t)) non(ou, 'espaces en trop : « ' + t + ' »');
  if (/\.\./.test(t) || /[?!]\./.test(t)) non(ou, 'ponctuation doublée : « ' + t + ' »');
  if (!/[.?!…]$/.test(t) && !/^(environ|\d)/.test(t)) non(ou, 'phrase sans point final : « ' + t + ' »');
}
// les nombres suivis d'une unité, lus dans un texte : [{ n, u }]
function mesures(t) {
  var r = [], re = /(\d[\d\u202f]*)\u00a0(mm|cm|km|kg|dL|cL|min|m|g|L|h|s)(?![A-Za-zÀ-ÿ])/g, x;
  while ((x = re.exec(t))) r.push({ n: +x[1].replace(/\u202f/g, ''), u: x[2] });
  return r;
}

/* ───────── les comptes refaits à part ───────── */
function sousSommes(masses) {                    // toutes les sommes que l'on peut poser sur le plateau
  var s = { 0: 1 };
  masses.forEach(function (m) { Object.keys(s).forEach(function (k) { s[+k + m] = 1; }); });
  return s;
}
function plusCourt(pots, cible) {                // transvasements : parcours en largeur écrit ici, sans Mesures.coup
  var file = [[0, 0, 0]], vus = { '0,0': 1 }, t = 0, a, b, k, v, suiv;
  while (t < file.length) {
    a = file[t][0]; b = file[t][1]; k = file[t][2]; t++;
    if (a === cible || b === cible) return k;
    v = Math.min(a, pots[1] - b); var w = Math.min(b, pots[0] - a);
    suiv = [[pots[0], b], [a, pots[1]], [0, b], [a, 0], [a - v, b + v], [a + w, b - w]];
    suiv.forEach(function (e) { var c = e.join(','); if (!vus[c]) { vus[c] = 1; file.push([e[0], e[1], k + 1]); } });
  }
  return -1;
}
function rejoue(d, coups) { var e = [0, 0]; coups.forEach(function (c) { e = M.coup(d, e, c); }); return e; }
function champsVers(d, total, grand, facteur) {  // la réponse saisie, ramenée à la petite unité
  return d.champs.length === 2 ? d.champs[0].v * facteur + d.champs[1].v : d.champs[0].v;
}
var PROBLEMES = [                                  // chaque énoncé, relu : les nombres du texte donnent-ils bien la réponse ?
  [/scie un morceau de/, function (m) { return m[0].n * 100 - m[1].n; }],
  [/sac de clous/, function (m, t) { return m[0].n * +/pèsent (\d+) sacs/.exec(t)[1]; }],
  [/seau contient/, function (m) { return m[0].n - m[1].n - m[2].n; }],
  [/sèche en/, function (m, t) { return m[0].n + +/sèche en (\d+) heures/.exec(t)[1]; }],
  [/bout à bout/, function (m) { return m[0].n + m[1].n; }],
  [/2 morceaux de même longueur/, function (m) { return (m.length > 1 ? m[0].n * 100 + m[1].n : m[0].u === 'm' ? m[0].n * 100 : m[0].n) / 2; }],
  [/de plus/, function (m) { return m[0].n - m[1].n; }],
  [/petits pots de/, function (m) { return m[0].n * 10 / m[1].n; }]
];
var vusProblemes = {};

/* ───────── les aides expliquent, sans mentir et sans donner la réponse ───────── */
var LONGUEUR = { regle: 1, ruban: 1 };
function aides(ou, d) {
  var a, k, dit;
  if (d.type === 'touche' || d.type === 'bocaux' || d.type === 'vie') {
    a = M.juge(d, { choix: -1 }).aide; if (!a || /essaie encore/.test(a)) non(ou, 'l’aide n’explique rien : ' + a);
  }
  if (d.type === 'ranger') {
    a = M.juge(d, { places: d.objets.map(function () { return -1; }) }).aide;
    if (/\b(la|le) plus (petite?|grande?)/.exec(a)[1] !== (/ (la|le) plus /.exec(d.dit) || / de (la) /.exec(d.dit) || [0, 'le'])[1]) non(ou, 'accord de l’aide : ' + a);
  }
  if (d.type === 'conv' || d.type === 'probleme') {
    a = d.methode || d.indice; if (!a) { non(ou, 'pas d’aide qui explique'); return; }
    d.champs.forEach(function (c) {
      dit = a.replace(/\u202f/g, '').match(/\d+/g) || [];
      if (d.texte.replace(/\u202f/g, '').match(/\d+/g).indexOf(String(c.v)) < 0 && dit.indexOf(String(c.v)) >= 0) non(ou, 'l’aide donne la réponse : ' + a);
    });
  }
  if (d.type === 'outil') {
    Object.keys(M.INSTRUMENTS).forEach(function (i) {
      if (i === d.instrument) return;
      a = M.juge(d, { instrument: i, unite: null }).aide; texte(ou + ' (aide)', a);
      if (LONGUEUR[i] && LONGUEUR[d.instrument] && !/mesure bien une longueur/.test(a)) non(ou, 'la règle et le mètre ruban mesurent tous deux des longueurs : ' + a);
    });
    d.unites.forEach(function (u) { if (u !== d.unite) texte(ou + ' (aide)', M.juge(d, { instrument: d.instrument, unite: u }).aide); });
  }
  for (k in d) if (typeof d[k] === 'string' && /undefined|NaN/.test(d[k])) non(ou, k + ' : ' + d[k]);
}

/* ───────── un défi ───────── */
function controler(ou, d) {
  var sol = M.resoudre(d), j, faux, t, i, s;
  compte[d.type] = (compte[d.type] || 0) + 1;
  texte(ou + ' (consigne)', d.dit); if (d.dit2) texte(ou + ' (suite)', d.dit2);
  if (d.voix) texte(ou + ' (voix)', d.voix); if (d.methode) texte(ou + ' (méthode)', d.methode); if (d.indice) texte(ou + ' (indice)', d.indice);
  aides(ou, d);
  if (!sol) { non(ou, 'pas de solution trouvée'); return; }
  j = M.juge(d, sol);
  if (!j.ok) { non(ou, 'la solution construite est refusée par le juge'); return; }
  function refuse(e, quoi) { var r = M.juge(d, e); if (r.ok) non(ou, quoi + ' devrait être refusé'); else if (!r.aide && d.type !== 'billes' && d.type !== 'transvaser' && d.type !== 'montage') non(ou, quoi + ' : refusé sans aide'); else if (r.aide) texte(ou + ' (aide)', r.aide); }
  switch (d.type) {
    case 'touche':
      t = d.objets.map(function (o) { return o.t; });
      if (new Set(t).size !== t.length) non(ou, 'deux objets de même taille');
      t.slice().sort(function (a, b) { return a - b; }).forEach(function (x, k, tri) { if (k && x - tri[k - 1] < 10) non(ou, 'tailles trop proches pour l’œil : ' + tri[k - 1] + ' et ' + x); });
      if (t[d.rep] !== (d.q === 'long' || d.q === 'grand' ? Math.max.apply(null, t) : Math.min.apply(null, t))) non(ou, 'la réponse n’est pas le bon objet');
      d.objets.forEach(function (o) { if (o.dec < 0 || o.dec + o.t > 100) non(ou, 'un objet sort du cadre'); });
      if (!M.SORTES[d.sorte]) non(ou, 'sorte inconnue');
      refuse({ choix: (d.rep + 1) % t.length }, 'un autre objet');
      break;
    case 'ranger':
      t = d.objets.map(function (o) { return o.t; });
      if (new Set(t).size !== t.length) non(ou, 'deux objets de même taille');
      if (M.juge(d, { places: t.map(function (x, k) { return k; }) }).ok) non(ou, 'les objets sont déjà rangés au départ');
      if (new Set(sol.places).size !== t.length) non(ou, 'la solution n’utilise pas chaque objet une fois');
      refuse({ places: sol.places.slice().reverse() }, 'l’ordre inverse');
      refuse({ places: sol.places.map(function (x, k) { return k ? x : -1; }) }, 'un rangement incomplet');
      break;
    case 'cubes':
      if (d.n < 1 || d.n > d.max) non(ou, d.n + ' cubes ne tiennent pas sur le rail de ' + d.max);
      if (sol.poses !== d.n) non(ou, 'on ne peut pas poser ' + d.n + ' cubes');
      refuse({ choix: d.n + 1 }, 'un cube de trop'); refuse({ choix: d.n - 1 }, 'un cube de moins');
      break;
    case 'circuit':
      if (d.planches.filter(function (p) { return p === d.trou; }).length !== 1) non(ou, 'il faut exactement une planche de la bonne longueur');
      d.planches.forEach(function (p, k) { if (k !== d.rep && Math.abs(p - d.trou) < 10) non(ou, 'une mauvaise planche est trop proche de la bonne'); if (k !== d.rep) refuse({ choix: k }, 'la planche ' + k); });
      break;
    case 'lourd':
      t = d.objets.map(function (o) { return M.CHOSES[o].m; });
      if (t[0] === t[1]) non(ou, 'deux objets de même masse');
      if ((t[d.rep] > t[1 - d.rep]) !== (d.q === 'lourd')) non(ou, 'la réponse n’est pas le bon objet');
      d.objets.forEach(function (o) { if (!D.CHOSES[o]) non(ou, 'pas de dessin pour ' + o); });
      refuse({ choix: 1 - d.rep }, 'l’autre objet');
      break;
    case 'billes':
      if (d.n !== M.CHOSES[d.objet].m || d.n < 1 || d.n > d.max) non(ou, 'nombre de billes impossible : ' + d.n);
      refuse({ n: d.n + 1 }, 'une bille de trop'); refuse({ n: d.n - 1 }, 'une bille de moins');
      break;
    case 'remplir':
      if (d.cible < 0 || d.cible > 1) non(ou, 'niveau impossible');
      if (Math.abs(d.depart - d.cible) <= d.tol) non(ou, 'le bocal est déjà au bon niveau au départ');
      if (d.tol < 0.04) non(ou, 'tolérance trop sévère pour un doigt de 4 ans');
      if (d.cible > 0 && d.cible < 1 && d.tol >= 0.2) non(ou, 'tolérance trop large');
      if (d.cible + d.tol + 0.02 <= 1) refuse({ niv: d.cible + d.tol + 0.02 }, 'un peu trop d’eau');
      if (d.cible - d.tol - 0.02 >= 0) refuse({ niv: d.cible - d.tol - 0.02 }, 'pas assez d’eau');
      break;
    case 'bocaux':
      if (d.niveaux[d.rep] !== { plein: 1, vide: 0, moitie: 0.5 }[d.q]) non(ou, 'la réponse n’est pas le bon bocal');
      if (new Set(d.niveaux).size !== d.niveaux.length) non(ou, 'deux bocaux pareils');
      refuse({ choix: (d.rep + 1) % 3 }, 'un autre bocal');
      break;
    case 'sabliers':
      if (new Set(d.durees).size !== d.durees.length) non(ou, 'deux sabliers de même durée');
      if (d.durees[d.rep] !== (d.q === 'long' ? Math.max.apply(null, d.durees) : Math.min.apply(null, d.durees))) non(ou, 'la réponse n’est pas le bon sablier');
      d.durees.forEach(function (x) { if (x < 1 || x > 6) non(ou, 'durée hors du sablier : ' + x); });
      refuse({ choix: (d.rep + 1) % d.durees.length }, 'un autre sablier');
      break;
    case 'vie':
      var court = M.COURTS.indexOf(d.choses[0]) >= 0 ? 0 : 1;
      if (M.COURTS.indexOf(d.choses[court]) < 0 || M.LONGS.indexOf(d.choses[1 - court]) < 0) non(ou, 'il faut une chose brève et une chose longue');
      if (d.rep !== (d.q === 'long' ? 1 - court : court)) non(ou, 'la réponse n’est pas la bonne image');
      d.choses.forEach(function (c) { if (!D.picto[c.nom]) non(ou, 'pas d’image pour ' + c.nom); });
      refuse({ choix: 1 - d.rep }, 'l’autre image');
      break;
    case 'regle':
      i = d.regle.debut || 0;
      if (d.mm <= 0 || d.mm > (d.regle.cm - i) * 10) non(ou, 'l’objet (' + d.mm + ' mm) dépasse la règle');
      if (champsVers(d, 0, 0, 10) * (d.champs.length === 1 && d.champs[0].u === 'cm' ? 10 : 1) !== d.mm) non(ou, 'la réponse attendue ne vaut pas ' + d.mm + ' mm');
      if (d.champs[0].u === 'cm' && d.champs.length === 1 && d.mm % 10) non(ou, 'longueur non entière en centimètres');
      if (d.champs.length === 2 && (d.champs[1].v < 1 || d.champs[1].v > 9)) non(ou, 'millimètres en plus hors de 1 à 9');
      if (!M.PETITS[d.objet]) non(ou, 'objet inconnu');
      // lue depuis la graduation « debut », la lecture brute serait fausse : le piège doit être refusé
      if (i) refuse({ rep: [d.mm / 10 + i] }, 'la lecture directe sur la règle cassée');
      refuse({ rep: d.champs.map(function (c, k) { return c.v + (k ? 0 : 1); }) }, 'un de trop');
      break;
    case 'tracer': case 'couper':
      if (d.mm <= 0 || d.mm > d.regle.cm * 10) non(ou, 'la longueur ' + d.mm + ' mm ne tient pas sur la règle de ' + d.regle.cm + ' cm');
      if (d.mm !== Math.round(d.mm)) non(ou, 'longueur hors des graduations');
      refuse({ mm: d.mm + 1 }, 'un millimètre de trop'); refuse({ mm: d.mm - 1 }, 'un millimètre de moins');
      break;
    case 'metre':
      if (d.cm < 30 || d.cm > 250) non(ou, 'longueur hors du ruban : ' + d.cm);
      if (champsVers(d, 0, 0, 100) !== d.cm) non(ou, 'la réponse attendue ne vaut pas ' + d.cm + ' cm');
      if (d.champs.length === 2 && d.champs[1].v > 99) non(ou, 'plus de 99 cm après les mètres');
      if (d.choix.length !== 3 || new Set(d.choix).size !== 3) non(ou, 'il faut trois estimations différentes');
      d.choix.forEach(function (c) { texte(ou + ' (estimation)', c + '.'); });
      t = mesures(d.choix[d.estime]); s = t.length === 2 ? t[0].n * 100 + t[1].n : t[0].u === 'm' ? t[0].n * 100 : t[0].n;
      if (Math.abs(s - d.cm) > 5) non(ou, 'la bonne estimation (' + s + ' cm) est loin de la mesure (' + d.cm + ' cm)');
      d.choix.forEach(function (c, k) { if (k === d.estime) return; var m = mesures(c), v = m[0].u === 'm' ? m[0].n * 100 : m[0].n; if (v > d.cm / 5 && v < d.cm * 5) non(ou, 'une mauvaise estimation est trop plausible : ' + c); });
      refuse({ rep: d.champs.map(function (c, k) { return c.v + (k === d.champs.length - 1 ? 1 : 0); }) }, 'un centimètre de trop');
      break;
    case 'peser':
      if (!sousSommes(d.masses)[d.g]) non(ou, 'aucune combinaison de masses ne fait ' + d.g + ' g');
      if (somme(sol.droite.map(function (k) { return d.masses[k]; })) !== d.g || new Set(sol.droite).size !== sol.droite.length) non(ou, 'les masses choisies ne font pas ' + d.g + ' g');
      if (champsVers(d, 0, 0, 1000) !== d.g) non(ou, 'la réponse attendue ne vaut pas ' + d.g + ' g');
      t = M.CHOSES[d.objet].g; if (!t || d.g < t[0] - 60 || d.g > t[1] + 60) non(ou, 'masse peu vraisemblable pour ' + d.objet + ' : ' + d.g + ' g');
      d.masses.forEach(function (m) { if (!D.TAILLE_MASSE[m]) non(ou, 'pas de dessin pour la masse de ' + m + ' g'); });
      refuse({ droite: sol.droite, rep: d.champs.map(function (c) { return c.v + 10; }) }, 'un mauvais total');
      refuse({ droite: sol.droite.slice(1), rep: sol.rep }, 'la bonne réponse sans équilibre');
      break;
    case 'doser':
      if (!sousSommes(d.masses)[d.g]) non(ou, 'aucune combinaison de masses ne fait ' + d.g + ' g');
      if (d.g % d.pas || d.g > d.max) non(ou, d.g + ' g de clous est inatteignable par pas de ' + d.pas);
      if (somme(sol.droite.map(function (k) { return d.masses[k]; })) !== d.g) non(ou, 'les masses choisies ne font pas ' + d.g + ' g');
      refuse({ droite: sol.droite, g: d.g + d.pas }, 'trop de clous'); refuse({ droite: sol.droite.slice(1), g: d.g }, 'de mauvaises masses');
      break;
    case 'verser':
      if (d.cible <= 0 || d.cible > d.cap) non(ou, 'quantité hors du verre');
      if (Math.abs(d.cible / (d.pas / 4) - Math.round(d.cible / (d.pas / 4))) > 1e-9) non(ou, 'la quantité ne tombe pas sur une dose du robinet');
      if (d.cible % d.pas) non(ou, d.cible + ' ne tombe pas sur un trait du verre');
      if (d.cap % d.chiffres || d.chiffres % d.pas) non(ou, 'graduations incohérentes');
      refuse({ niv: d.cible + d.pas / 4 }, 'une dose de trop'); refuse({ niv: d.cible - d.pas / 4 }, 'une dose de moins');
      break;
    case 'transvaser':
      i = plusCourt(d.pots, d.cible);
      if (i < 0) non(ou, 'impossible d’obtenir ' + d.cible + ' avec des pots de ' + d.pots.join(' et '));
      if (i !== sol.coups.length) non(ou, 'le chemin trouvé (' + sol.coups.length + ' gestes) n’est pas le plus court (' + i + ')');
      if (i !== d.coups) non(ou, 'difficulté annoncée ' + d.coups + ' gestes, plus court chemin ' + i);
      if (rejoue(d, sol.coups).indexOf(d.cible) < 0) non(ou, 'rejouer les gestes ne donne pas ' + d.cible);
      if (d.cible === d.pots[0] || d.cible === d.pots[1] || d.cible <= 0) non(ou, 'défi sans intérêt : la quantité est celle d’un pot');
      if (M.juge(d, { pots: [0, 0] }).ok) non(ou, 'gagné sans rien faire');
      break;
    case 'outil':
      if (!M.INSTRUMENTS[d.instrument] || !D.picto[d.instrument]) non(ou, 'instrument inconnu ou sans image');
      if (!D.picto[d.picto]) non(ou, 'pas d’image pour ' + d.picto);
      if (d.unites.indexOf(d.unite) < 0 || new Set(d.unites).size !== 3) non(ou, 'la bonne unité doit être proposée, parmi trois différentes');
      d.unites.forEach(function (u) { if (!M.UNITES[u]) non(ou, 'unité inconnue : ' + u); });
      t = { regle: ['mm', 'cm'], ruban: ['m', 'cm'], balance: ['g', 'kg'], verre: ['L', 'dL', 'cL'], chrono: ['s', 'min', 'h'] }[d.instrument];
      if (t.indexOf(d.unite) < 0) non(ou, 'l’unité ' + d.unite + ' ne va pas avec ' + d.instrument);
      Object.keys(M.INSTRUMENTS).forEach(function (k) { if (k !== d.instrument) refuse({ instrument: k, unite: null }, 'l’instrument ' + k); });
      d.unites.forEach(function (u) { if (u !== d.unite) refuse({ instrument: d.instrument, unite: u }, 'l’unité ' + u); });
      break;
    case 'conv':
      t = mesures(d.texte.split(' = ')[0]); s = { 'm>cm': 100, 'kg>g': 1000, 'L>dL': 10, 'L>cL': 100 }[t[0].u + '>' + d.champs[0].u];
      if (!s) non(ou, 'conversion inconnue : ' + d.texte);
      else if (t[0].n * s + (t[1] ? t[1].n : 0) !== d.champs[0].v) non(ou, 'conversion fausse : ' + d.texte + ' → ' + d.champs[0].v);
      if (t[1] && t[1].u !== d.champs[0].u) non(ou, 'la seconde unité devrait être celle de la réponse');
      texte(ou + ' (ardoise)', d.texte + '.'); texte(ou + ' (rappel)', d.memo + '.');
      t = mesures(d.memo); if (t.length !== 2 || t[0].n !== 1 || t[1].n !== s) non(ou, 'rappel faux : ' + d.memo);
      refuse({ rep: [d.champs[0].v / 10] }, 'dix fois moins');
      break;
    case 'compare':
      [d.a, d.b].forEach(function (x) {
        var m = mesures(x.t), v = m.map(function (y) { return y.n * ({ m: 100, kg: 1000, L: 10 }[y.u] || 1); }).reduce(function (p, q) { return p + q; }, 0);
        if (v !== x.v) non(ou, 'étiquette « ' + x.t + ' » : vaut ' + v + ', annoncé ' + x.v);
        m.forEach(function (y) { if ({ cm: ['m', 'cm'], g: ['kg', 'g'], dL: ['L', 'dL'] }[d.pareil].indexOf(y.u) < 0) non(ou, 'unité étrangère dans ' + x.t); });
        if (x.v <= 0) non(ou, 'mesure nulle ou négative');
      });
      if (d.rep !== (d.a.v < d.b.v ? '<' : d.a.v > d.b.v ? '>' : '=')) non(ou, 'signe faux');
      ['<', '=', '>'].forEach(function (sg) { if (sg !== d.rep) refuse({ choix: sg }, 'le signe ' + sg); });
      break;
    case 'probleme':
      texte(ou + ' (calcul)', d.calcul + '.');
      t = PROBLEMES.findIndex(function (p) { return p[0].test(d.texte); });
      if (t < 0) { non(ou, 'énoncé non reconnu : ' + d.texte); break; }
      vusProblemes[t] = 1;
      s = PROBLEMES[t][1](mesures(d.texte), d.texte);
      if (s !== d.champs[0].v) non(ou, 'réponse ' + d.champs[0].v + ', mais l’énoncé donne ' + s + ' : ' + d.texte);
      if (d.champs[0].v <= 0 || d.champs[0].v > 9999 || d.champs[0].v !== Math.round(d.champs[0].v)) non(ou, 'réponse impossible à saisir : ' + d.champs[0].v);
      if (!new RegExp('= ' + M.nombre(d.champs[0].v) + '(,|$)|= 10$|= ' + M.nombre(d.champs[0].v * 2) + '$').test(d.calcul)) non(ou, 'le calcul montré ne mène pas à la réponse : ' + d.calcul);
      if (!D.picto[d.picto]) non(ou, 'pas d’image');
      refuse({ rep: [d.champs[0].v + 1] }, 'un de trop');
      break;
    case 'montage': if (!D.PLANS[d.objet]) non(ou, 'pas de dessin pour ' + d.objet); break;
    default: non(ou, 'sorte de défi inconnue : ' + d.type);
  }
  if (d.champs) d.champs.forEach(function (c) { if (c.v !== Math.round(c.v) || c.v < 0 || String(c.v).length > 4) non(ou, 'réponse impossible à taper : ' + c.v); });
  if (d.plan) {
    if (!D.PLANS[d.plan.objet]) non(ou, 'plan inconnu');
    Object.keys(d.plan.cotes).forEach(function (k) { texte(ou + ' (cote)', d.plan.cotes[k] + '.'); });
    // la consigne ne doit pas donner la mesure : il faut la lire sur le plan
    if (mesures(d.dit).length) non(ou, 'la consigne d’une étape du plan donne une mesure : ' + d.dit);
    t = { couper: function () { var m = mesures(d.plan.cotes[d.plan.vise]); return (m.length === 2 ? m[0].n * 10 + m[1].n : m[0].u === 'cm' ? m[0].n * 10 : m[0].n) === d.mm; },
      doser: function () { return mesures(d.plan.cotes.clous)[0].n === d.g; }, verser: function () { return mesures(d.plan.cotes.peinture)[0].n === d.cible; }, montage: function () { return true; } }[d.type];
    if (!t()) non(ou, 'la cote du plan ne correspond pas à l’étape');
  }
}

/* ───────── tous les établis, toutes les graines ───────── */
var total = 0;
[4, 7].forEach(function (age) {
  M.ACT[age].forEach(function (a) {
    texte(age + ' ans ' + a.id + ' (nom)', a.nom.replace(/[^?!.]$/, '$&.'));
    if (!D.etabli[a.id]) non(a.id, 'pas d’image pour le mur de l’atelier');
    var series = {};
    for (var g = 0; g < GRAINES; g++) {
      var defis = M.defis(age, a.id, g), bis = M.defis(age, a.id, g);
      if (JSON.stringify(defis) !== JSON.stringify(bis)) non(a.id, 'la graine ' + g + ' ne redonne pas les mêmes défis');
      if (defis.length !== 5) non(a.id, defis.length + ' défis au lieu de 5');
      series[JSON.stringify(defis)] = 1;
      defis.forEach(function (d, k) { total++; controler(age + ' ans, ' + a.id + ', défi ' + (k + 1) + ', graine ' + g, d); });
      // la montée : ce que chaque défi a le droit de demander, dans l'ordre
      defis.forEach(function (d, k) {
        var u = (d.champs || []).map(function (c) { return c.u; }).join(), v = (d.champs || []).map(function (c) { return c.v; });
        if (a.id === 'cubes' && d.n > [3, 5, 6, 8, 9][k]) non(a.id, 'défi ' + (k + 1) + ' : ' + d.n + ' cubes, c’est trop tôt');
        if (a.id === 'tailles' && d.objets.length > 4) non(a.id, 'plus de quatre objets à 4 ans');
        if (a.id === 'circuit' && d.planches.length !== [2, 3, 3, 4, 4][k]) non(a.id, 'défi ' + (k + 1) + ' : ' + d.planches.length + ' planches');
        if (age === 7 && k < 3 && (/mm|cL/.test(u) || (d.type === 'tracer' && d.mm % 10))) non(a.id, 'défi ' + (k + 1) + ' : des millimètres avant les défis de la fin');
        if (age === 7 && k < 4 && d.type !== 'probleme' && v.some(function (x) { return x > 1000; })) non(a.id, 'défi ' + (k + 1) + ' : un nombre plus grand que mille');
        if (a.id === 'convertir' && k < 4 && (d.a ? d.a.t + d.b.t : d.texte).indexOf('L') >= 0) non(a.id, 'défi ' + (k + 1) + ' : une contenance avant le défi de la fin');
      });
      if (a.id === 'problemes') defis.map(function (d) { return M.RANG[PROBLEMES.findIndex(function (p) { return p[0].test(d.texte); })]; }).forEach(function (x, k, t) { if (k && x < t[k - 1]) non(a.id, 'un problème plus facile arrive après un plus difficile'); });
      // dans une même série, pas deux fois la même question
      if (a.id === 'outils' && new Set(defis.map(function (d) { return d.instrument; })).size !== 5) non(a.id, 'graine ' + g + ' : les cinq instruments ne sont pas tous demandés');
      if (a.id === 'problemes' && new Set(defis.map(function (d) { return d.texte; })).size !== 5) non(a.id, 'graine ' + g + ' : deux fois le même problème');
    }
    if (Object.keys(series).length < 12) non(a.id, 'trop peu de variété : ' + Object.keys(series).length + ' séries différentes sur ' + GRAINES);
  });
});
if (Object.keys(vusProblemes).length !== M.NB_PROBLEMES) non('problèmes', 'certains énoncés ne sortent jamais ou ne sont pas relus');
M.QUESTIONS.forEach(function (x) { texte('question', 'Pour mesurer ' + x.quoi + '.'); });
Object.keys(M.PLANS).forEach(function (k) { texte('plan ' + k, M.PLANS[k].fin); });
// les écritures de mesures
[[M.mcm(135), '1' + NB + 'm' + NB + '35' + NB + 'cm'], [M.mcm(200), '2' + NB + 'm'], [M.mcm(85), '85' + NB + 'cm'], [M.cmmm(47), '4' + NB + 'cm' + NB + '7' + NB + 'mm'], [M.cmmm(60), '6' + NB + 'cm'],
  [M.kgg(1250), '1' + NB + 'kg' + NB + '250' + NB + 'g'], [M.q(1000, 'g'), '1\u202f000' + NB + 'g'], [M.kgg(750), '750' + NB + 'g']].forEach(function (x) { if (x[0] !== x[1]) non('écriture', '« ' + x[0] + ' » au lieu de « ' + x[1] + ' »'); });

console.log(total + ' défis contrôlés (' + GRAINES + ' tirages par établi) : ' + Object.keys(compte).sort().map(function (k) { return k + ' ' + compte[k]; }).join(', ') + '.');
if (erreurs.length) { console.log(erreurs.length + ' erreur(s) :'); erreurs.forEach(function (e) { console.log('  - ' + e); }); process.exit(1); }
console.log('Tout est faisable avec les instruments fournis, et les comptes sont justes.');
