// node verifier.js : prouve que chaque défi de l'atelier a une solution atteignable avec les instruments fournis.
// Pour chaque établi, on tire 400 séries de défis (toutes les graines de 0 à 399) et, pour chaque défi :
//   - Mesures.resoudre construit un état gagnant avec les seuls gestes offerts à l'enfant, et Mesures.juge doit l'accepter ;
//   - on refait les comptes à part, sans se fier au jeu : sommes de masses, plus court chemin des transvasements,
//     conversions, réponses des problèmes (relues dans le texte même de l'énoncé), graduations, longueurs qui tiennent sur la règle ;
//   - une mauvaise réponse voisine doit être refusée, et recevoir une aide.
// On relit aussi les textes : espaces insécables devant « ? ! : » et entre un nombre et son unité, apostrophes, unités écrites juste.
// (Le jeu lui-même se rejoue dans un navigateur avec node outils/jouer.js.)
'use strict';
var M = require('./donnees.js'); require('./annees.js'); var D = require('./dessins.js'); require('./images.js');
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
  if (/\d (m²|mm|cm|km|kg|dL|cL|min|m|g|L|h|s|t)(?![A-Za-zÀ-ÿ²])/.test(t)) non(ou, 'espace ordinaire entre un nombre et son unité : « ' + t + ' »');
  if (/\d(mm|cm|km|kg|dL|cL|ml|dl|cl|Kg|KG|gr)\b/.test(t)) non(ou, 'unité collée ou mal écrite : « ' + t + ' »');
  if (/(?<![A-Za-zÀ-ÿ])(dl|cl|ml|Kg|kgs|grs|cms|mms|Cm|Mm)(?![A-Za-zÀ-ÿ])/.test(t)) non(ou, 'abréviation fautive : « ' + t + ' »');
  if (/\s\s/.test(t) || /^\s|\s$/.test(t)) non(ou, 'espaces en trop : « ' + t + ' »');
  if (/\.\./.test(t) || /[?!]\./.test(t)) non(ou, 'ponctuation doublée : « ' + t + ' »');
  if (!/[.?!…]$/.test(t) && !/^(environ|\d)/.test(t)) non(ou, 'phrase sans point final : « ' + t + ' »');
}
// les nombres suivis d'une unité, lus dans un texte : [{ n, u }]
function mesures(t) {
  var r = [], re = /(\d[\d\u202f]*(?:,\d+)?)\u00a0(m²|mm|cm|km|kg|dL|cL|min|m|g|L|h|s|t)(?![A-Za-zÀ-ÿ²])/g, x;
  t = t.replace(/(\d\u00a0h\u00a0\d\d)(?!\d|\u00a0min)/g, '$1\u00a0min');      // « 9 h 05 », l'heure qu'il est
  while ((x = re.exec(t))) r.push({ n: +x[1].replace(/\u202f/g, '').replace(',', '.'), u: x[2] });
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
var vusProblemes = {}, vusGrands = {};

/* ───────── les grands établis : la réponse refaite avec l'énoncé et les cotes du dessin seulement ───────── */
function minutes(m, i) { var h = m[i], r = m[i + 1]; if (h.u === 'min') return [h.n, i + 1]; return r && r.u === 'min' ? [h.n * 60 + r.n, i + 2] : [h.n * 60, i + 1]; }
function heures(m) { var i = 0, t = [], x; while (i < m.length) { x = minutes(m, i); t.push(x[0]); i = x[1]; } return t; }
function nombres(t) { return (t.replace(/\u202f/g, '').match(/\d+/g) || []).map(Number); }
var GRANDS = [
  [/^Bricole commence à scier/, function (m) { var h = /à (\d+)\u00a0h(?:\u00a0(\d\d))?\. Il scie pendant (\d+)/.exec(m.texte); return +h[1] * 60 + +(h[2] || 0) + +h[3]; }],
  [/^Un film sur/, function (m) { return m[0].n; }],
  [/^L’atelier ouvre/, function (m) { var h = /à (.*?) et ferme à (.*?)\. /.exec(m.texte); return heures(mesures(h[2]))[0] - heures(mesures(h[1]))[0]; }],
  [/^Bricole passe/, function (m) { var x = nombres(m.texte); return x[0] * x[1]; }],
  [/^Le gâteau sort/, function (m) { var h = /à (.*?)\. Il a cuit pendant (.*?)\. /.exec(m.texte); return heures(mesures(h[1]))[0] - heures(mesures(h[2]))[0]; }],
  [/^Quel est le périmètre de cette planche/, function (m, f) { return 2 * f.a + 2 * f.b; }],
  [/^Ce carreau est un carré/, function (m, f) { return f.a === f.b && f.carre ? 4 * f.a : NaN; }],
  [/^Le périmètre de cette planche/, function (m, f) { return f.cache === 'b' ? m[0].n / 2 - f.a : NaN; }],
  [/^Quel est le périmètre de cette pièce/, function (m, f) { return f.L + f.H + f.c + f.d + (f.L - f.c) + (f.H - f.d); }],
  [/^Bricole pose une barrière/, function (m, f) { return 2 * f.a + 2 * f.b - m[0].n; }],
  [/^Quelle est l’aire de ce panneau/, function (m, f) { return f.carreaux ? f.a * f.b : NaN; }],
  [/^Ce panneau est un carré/, function (m, f) { return f.carre && f.a === f.b ? f.a * f.a : NaN; }],
  [/^L’aire de ce panneau/, function (m, f) { return f.cache === 'b' ? m[0].n / f.a : NaN; }],
  [/^Quelle est l’aire de ce plancher/, function (m, f) { return (f.L - f.c) * f.H + f.c * (f.H - f.d); }],
  [/^Bricole couvre ce sol/, function (m, f) { return (f.a * 100 / m[0].n) * (f.b * 100 / m[0].n); }],
  [/^Avec 1.L de peinture/, function (m) { return m[2].n / m[1].n; }],
  [/boîtes de vis pèsent/, function (m) { var x = nombres(m.texte); return x[1] / x[0] * x[2]; }],
  [/^Le robinet donne/, function (m) { return m[1].n / m[0].n; }],
  [/^Pour la colle/, function (m) { var x = nombres(m.texte); return x[2] * x[0] / (x[0] + x[1]); }],
  [/la scie coupe/, function (m) { var x = nombres(m.texte); return x[1] / x[0] * x[2]; }],
  [/^Sur ce plan.*Une barrière/, function (m) { return m[1].n * m[2].n; }],
  [/^Sur ce plan.*Un mur/, function (m) { return m[2].n / m[1].n; }],
  [/^Une allée/, function (m) { return m[0].n / m[1].n; }],
  [/^Ce plan est à l’échelle/, function (m) { var x = nombres(m.texte); return x[1] === x[2] ? x[1] * x[3] : NaN; }],
  [/^Sur la carte/, function (m) { return m[2].n / m[0].n; }],
  [/^Combien de petits cubes/, function (m, f) { return f.vide ? NaN : f.l * f.p * f.h; }],
  [/^Cette caisse/, function (m, f) { var x = nombres(m.texte); return x[0] === f.l && x[1] === f.p && x[2] === f.vide && x[3] === f.h ? x[0] * x[1] * (x[2] - x[3]) : NaN; }],
  [/^Une cuve mesure/, function (m) { return m[0].n * m[1].n * m[2].n / 1000; }],
  [/^Un bloc contient/, function (m) { var x = nombres(m.texte); return x[0] / (x[1] * x[2]); }],
  [/^Combien de degrés mesure cet angle/, function (m, f) { return f.a < 90 ? f.a : NaN; }],
  [/^Cet angle est plus ouvert/, function (m, f) { return f.a > 90 ? f.a : NaN; }],
  [/^Le trait rouge passe entre/, function (m, f) { return f.a % 10 === 5 ? f.a : NaN; }],
  [/^Un angle droit/, function (m, f) { return 90 - f.a; }],
  [/^Dans un triangle/, function (m, f) { return 180 - f.a - f.b; }],
  [/^Bricole peint un mur/, function (m) { var x = nombres(m.texte); return x[0] * x[1] * x[2] / m[3].n; }],
  [/^Le camion roule/, function (m) { return m[0].n * (m[1].n + m[2].n / 60); }],
  [/^Le camion porte/, function (m) { var x = nombres(m.texte); return 1000 * x[0] - x[1] * x[2]; }],
  [/^Un terrain rectangulaire/, function (m) { return 2 * (m[0].n + m[1].n) / m[2].n; }],
  [/^Dans un bidon/, function (m) { return (m[0].n * 100 - m[3].n) / m[1].n * m[2].n; }]
];
function grand(ou, d) {
  var t = GRANDS.findIndex(function (p) { return p[0].test(d.texte); }), m = mesures(d.texte), s, v, faux = '', x, re = /((?:\d+ [+−×÷] )+\d+) = (\d+)/g, c = d.calcul.replace(/\u202f/g, '');
  if (t < 0) { non(ou, 'énoncé non reconnu : ' + d.texte); return; }
  vusGrands[t] = 1; m.texte = d.texte; s = GRANDS[t][1](m, d.figure || {});
  v = d.champs.length === 2 ? d.champs[0].v * 60 + d.champs[1].v : d.champs[0].v;
  if (Math.abs(s - v) > 1e-9) non(ou, 'réponse ' + v + ', mais l’énoncé et le dessin donnent ' + s + ' : ' + d.texte);
  if (d.champs.length === 2 && (d.champs[1].v > 59 || d.champs[0].v < 1 || d.champs[0].v > 23)) non(ou, 'heure impossible : ' + JSON.stringify(d.champs));
  while ((x = re.exec(c))) if (Math.abs(eval(x[1].replace(/−/g, '-').replace(/×/g, '*').replace(/÷/g, '/')) - x[2]) > 1e-9) faux = x[0];
  if (faux) non(ou, 'égalité fausse dans le calcul montré : ' + faux);
  if (nombres(d.calcul).indexOf(d.champs[0].v) < 0) non(ou, 'le calcul montré ne contient pas la réponse : ' + d.calcul);
  if (d.figure) { s = D.figure(d.figure); if (!/^<svg/.test(s) || /NaN|undefined|Infinity/.test(s)) non(ou, 'dessin abîmé : ' + JSON.stringify(d.figure)); } else if (!D.picto[d.picto]) non(ou, 'pas d’image : ' + d.picto);
  if (d.figure && d.figure.cache && s.indexOf('>' + d.champs[0].v + '\u00a0') >= 0 && d.champs[0].v !== d.figure.a) non(ou, 'le dessin écrit la réponse');
  if (d.figure && /coin|triangle/.test(d.figure.genre) && (d.champs[0].v < 10 || d.champs[0].v > 160)) non(ou, 'angle trop petit ou trop grand : ' + d.champs[0].v);
}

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
    // une durée : la réponse, c'est l'heure et les minutes ensemble (« il y a 20 min » peut être une étape du chemin)
    if (d.champs.length === 2) { if (a.indexOf(M.q(d.champs[0].v, 'h') + NB + M.q(d.champs[1].v, 'min')) >= 0) non(ou, 'l’aide donne la réponse : ' + a); return; }
    d.champs.forEach(function (c) {
      dit = a.replace(/\u202f/g, '').match(/\d+/g) || [];
      if (d.texte.replace(/\u202f/g, '').split(/\D+/).indexOf(String(c.v)) < 0 && dit.indexOf(String(c.v)) >= 0) non(ou, 'l’aide donne la réponse : ' + a);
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
      t = mesures(d.texte.split(' = ')[0]); s = { 'm>cm': 100, 'kg>g': 1000, 'L>dL': 10, 'L>cL': 100, 'cm>mm': 10, 'km>m': 1000, 't>kg': 1000 }[t[0].u + '>' + d.champs[0].u];
      if (!s) non(ou, 'conversion inconnue : ' + d.texte);
      else if (Math.abs(t[0].n * s + (t[1] ? t[1].n : 0) - d.champs[0].v) > 1e-6) non(ou, 'conversion fausse : ' + d.texte + ' → ' + d.champs[0].v);
      if (t[1] && t[1].u !== d.champs[0].u) non(ou, 'la seconde unité devrait être celle de la réponse');
      texte(ou + ' (ardoise)', d.texte + '.'); texte(ou + ' (rappel)', d.memo + '.');
      t = mesures(d.memo); if (t.length !== 2 || t[0].n !== 1 || t[1].n !== s) non(ou, 'rappel faux : ' + d.memo);
      refuse({ rep: [d.champs[0].v / 10] }, 'dix fois moins');
      break;
    case 'compare':
      [d.a, d.b].forEach(function (x) {
        var m = mesures(x.t), v = m.map(function (y) { return y.n * ({ m: 100, kg: 1000, L: 10 }[y.u] || 1); }).reduce(function (p, q) { return p + q; }, 0);
        if (Math.abs(v - x.v) > 1e-6) non(ou, 'étiquette « ' + x.t + ' » : vaut ' + v + ', annoncé ' + x.v);
        m.forEach(function (y) { if ({ cm: ['m', 'cm'], g: ['kg', 'g'], dL: ['L', 'dL'] }[d.pareil].indexOf(y.u) < 0) non(ou, 'unité étrangère dans ' + x.t); });
        if (x.v <= 0) non(ou, 'mesure nulle ou négative');
      });
      if (d.rep !== (d.a.v < d.b.v ? '<' : d.a.v > d.b.v ? '>' : '=')) non(ou, 'signe faux');
      ['<', '=', '>'].forEach(function (sg) { if (sg !== d.rep) refuse({ choix: sg }, 'le signe ' + sg); });
      break;
    case 'probleme':
      texte(ou + ' (calcul)', d.calcul + '.');
      if (d.figure || GRANDS.some(function (p) { return p[0].test(d.texte); })) { grand(ou, d); d.champs.forEach(function (c, i) { var faux = d.champs.map(function (y) { return y.v; }); faux[i]++; refuse({ rep: faux }, 'un de trop'); }); break; }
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

// les grands établis (9 à 12 ans), puis les établis des petits comme on les joue à trois ans
var gros = 0;
M.GRANDS_ACT.forEach(function (a) {
  texte('grand ' + a.id + ' (nom)', a.nom + '.'); if (!D.etabli[a.id]) non(a.id, 'pas d’image pour le mur de l’atelier');
  var series = {};
  for (var g = 0; g < GRAINES; g++) {
    var defis = M.defis(7, a.id, g, 11); if (defis.length !== 5) non(a.id, 'pas cinq défis'); series[JSON.stringify(defis)] = 1;
    defis.forEach(function (d, k) { gros++; controler('grand, ' + a.id + ', défi ' + (k + 1) + ', graine ' + g, d); });
    if (new Set(defis.map(function (d) { return (d.texte || d.a.t + d.b.t) + JSON.stringify(d.figure || ''); })).size !== 5) non(a.id, 'graine ' + g + ' : deux fois la même question');
  }
  if (Object.keys(series).length < 100) non(a.id, 'trop peu de variété : ' + Object.keys(series).length);
});
if (Object.keys(vusGrands).length !== GRANDS.length) non('grands établis', 'certains énoncés ne sortent jamais');
M.ACT[4].forEach(function (a) {
  for (var g = 0; g < GRAINES; g++) {
    var defis = M.defis(4, a.id, g, 3); if (defis.length !== 3) non(a.id, 'à trois ans, ' + defis.length + ' défis au lieu de 3');
    defis.forEach(function (d, k) {
      gros++; controler('3 ans, ' + a.id + ', défi ' + (k + 1) + ', graine ' + g, d);
      var n = d.type === 'cubes' ? (d.n <= 4 ? 2 : 9) : (d.objets || d.planches || d.niveaux || d.choses || d.durees || [1]).length; if (n > 2) non(a.id, 'à trois ans, plus de deux choix : ' + JSON.stringify(d));
    });
  }
});
// the six steps (annees.js), French course and English course: every bench is there once, has its picture, and every challenge can be won with its own hands, while an empty or a wrong answer is refused with an explanation
var six = 0, vides = { ruban: { l: 4 }, trois: { choix: -1 }, serie: { places: [] }, barres: { poses: [] }, trier: { mis: [] }, pichet: { v: 0, choix: 0 }, thermo: { t: -1, rep: [-1] }, tour: { faits: [], rep: [1] }, bonds: { t: 0, faits: [], rep: [1] }, carreler: { faits: [], rep: [1] }, cadre: { a: 1, b: 1 }, ouvrir: { a: 0 } };
[false, true].forEach(function (en) {
  M.EN = en; var ou = en ? 'English' : 'français', E = M.ETAPES(), tous = [];
  if (E.length !== 6) non(ou, 'pas six étapes');
  E.forEach(function (l, m) {
    if (l.length < 6 || l.length > 9) non(ou, 'étape ' + m + ' : ' + l.length + ' établis');
    l.forEach(function (a) {
      if (tous.indexOf(a.id) >= 0) non(ou, a.id + ' est dans deux étapes'); tous.push(a.id);
      if (a.g !== (m ? 7 : 4)) non(ou, a.id + ' : mauvais tiroir'); if (!D.etabli[a.id]) non(ou, a.id + ' : pas d’image'); texte(ou + ' ' + a.id, a.nom.replace(/[^?!.]$/, '$&.'));
      var series = {};
      for (var g = 0; g < Math.min(GRAINES, 200); g++) (m ? [7] : [5, 3]).forEach(function (cran) {
        var defis = M.defis(a.g, a.id, g, cran); if (cran > 3) series[JSON.stringify(defis)] = 1; if (defis.length !== (cran === 3 ? 3 : 5)) non(ou, a.id + ' : ' + defis.length + ' défis');
        defis.forEach(function (d, k) {
          six++; var w = ou + ', ' + a.id + ' ' + (k + 1) + ', graine ' + g, s = M.resoudre(d), v, j; if (!s || !M.juge(d, s).ok) return non(w, 'la solution n’est pas acceptée');
          if (!vides[d.type]) return;
          v = M.juge(d, d.type === 'trier' ? { mis: [d.caisses.find(function (u) { return u !== d.cartes[0].u; })] } : vides[d.type]); if (v.ok || !/\S/.test(v.aide || '')) non(w, 'une mauvaise réponse n’est pas expliquée'); else texte(w + ' (aide)', v.aide);
          texte(w, d.dit);
          if (d.type === 'trier') { d.cartes.forEach(function (c) { if (!D.PICTO_OK(c.p)) non(w, 'pas d’image : ' + c.p); if (d.caisses.indexOf(c.u) < 0) non(w, 'pas de caisse : ' + c.u); }); d.caisses.forEach(function (u) { if (!d.cartes.some(function (c) { return c.u === u; })) non(w, 'caisse toujours vide : ' + u); }); }
          if (d.type === 'serie') { d.cartes.forEach(function (c) { if (c.image && !D.SUITES[c.image]) non(w, 'pas d’image : ' + c.image); }); if (d.ordre.every(function (x, i) { return x === i; })) non(w, 'déjà dans l’ordre'); }
          if (d.type === 'trois') { j = d.objets.map(function (x) { return M.CHOSES[x].m; }).sort(function (x, y) { return x - y; }); for (v = 1; v < j.length; v++) if (j[v] - j[v - 1] < 1) non(w, 'deux objets de poids trop proches'); }
          if (d.type === 'tour' && Math.max.apply(null, d.cotes) * 2 >= d.champs[0].v) non(w, 'un côté plus long que tous les autres');
          if (d.type === 'regle' && d.mm > d.regle.cm * 10) non(w, 'plus long que la règle');
        });
      });
      if (Object.keys(series).length < 8) non(ou, a.id + ' : trop peu de variété (' + Object.keys(series).length + ')');
    });
  });
  (M.ACT[4].concat(M.ACT[7], M.GRANDS_ACT)).forEach(function (a) { if (tous.indexOf(a.id) < 0) non(ou, 'établi perdu : ' + a.id); });
});
M.EN = false;
console.log(six + ' défis contrôlés dans les six étapes, en français et en anglais.');
[[4, 6], [7, 18]].forEach(function (x) { var t = M.DES[x[0]]; if (t.length !== x[1] || t.some(function (y, i) { return i && y <= t[i - 1]; })) non('âges', 'les âges habituels des établis ne montent pas'); });
console.log(gros + ' défis de plus pour les grands établis et les tout-petits.');
console.log(total + ' défis contrôlés (' + GRAINES + ' tirages par établi) : ' + Object.keys(compte).sort().map(function (k) { return k + ' ' + compte[k]; }).join(', ') + '.');
if (erreurs.length) { console.log(erreurs.length + ' erreur(s) :'); erreurs.forEach(function (e) { console.log('  - ' + e); }); process.exit(1); }
console.log('Tout est faisable avec les instruments fournis, et les comptes sont justes.');
