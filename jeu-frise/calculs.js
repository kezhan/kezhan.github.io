/* Les petites simulations de la frise. Rien ici ne dessine. Ce sont des modèles de jeu : simples, vérifiés par verifier.js, et annoncés comme tels dans les fiches.
 * Quand un nombre vient de l'histoire (12 pièces, 48 km/h, 193 pays…), sa source est dans outils-jeux/sources.md. */
(function (R) {
  'use strict';
  var P = {};
  P.alea = function (g) { var a = g >>> 0; return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  P.source = Math.random;
  function hasard(m) { return (P.source() + P.source() + P.source() - 1.5) / 1.5 * m; }      // une cloche entre -m et m

  /* ---------- marcher : quand arrive-t-on où ? En milliers d'années avant nous, au plus tard ; sur la carte 360 × 180 ---------- */
  P.ROUTES = [
    { id: 'asie', nom: 'Asie', ka: 60, l: [[217, 82], [225, 76], [240, 66], [262, 68], [280, 74]] },
    { id: 'oceanie', nom: 'Australie', ka: 50, l: [[280, 74], [287, 90], [302, 97], [312, 106], [318, 116]] },
    { id: 'europe', nom: 'Europe', ka: 45, l: [[225, 76], [216, 52], [204, 44], [190, 42]] },
    { id: 'nord', nom: 'Sibérie', ka: 32, l: [[262, 68], [272, 48], [290, 30], [318, 22], [345, 23]] },
    { id: 'ameriques', nom: 'Amériques', ka: 15, l: [[14, 25], [38, 27], [58, 40], [72, 56], [86, 74], [101, 86], [106, 105], [109, 128]] },
    { id: 'pacifique', nom: 'Îles du Pacifique', ka: 1, l: [[318, 96], [333, 100], [345, 104], [354, 107]] }];
  P.arrives = function (ka) { return P.ROUTES.filter(function (r) { return r.ka >= ka; }); };
  // la part du chemin déjà faite : chaque route met un cinquième de sa date à se remplir
  P.chemin = function (r, ka) { return Math.max(0, Math.min(1, (r.ka * 1.25 - ka) / (r.ka * 0.25))); };
  // plus il y a de glace sur les terres, plus la mer descend : 125 m au plus froid. Le détroit de Béring a une cinquantaine de mètres de fond.
  P.baisse = function (froid) { return 125 * froid / 100; }; P.FOND = 50;
  P.pont = function (froid) { return P.baisse(froid) > P.FOND; };

  /* ---------- semer : les enfants ressemblent aux parents, avec un peu de hasard ---------- */
  P.EPIS = 8; P.depart = function () { var l = [], i; for (i = 0; i < P.EPIS; i++) l.push(Math.max(2, 4 + hasard(1.6))); return l; };
  P.moyenne = function (l) { return l.reduce(function (a, b) { return a + b; }, 0) / l.length; };
  P.semer = function (parents) { var m = P.moyenne(parents), l = [], i; for (i = 0; i < P.EPIS; i++) l.push(Math.max(2, Math.min(20, m + hasard(m * 0.8)))); return l; };

  /* ---------- compter : un rond vaut dix, une encoche vaut un ---------- */
  P.signes = function (n) { return { dix: Math.floor(n / 10), un: n % 10 }; };
  P.vaut = function (s) { return s.dix * 10 + s.un; };

  /* ---------- voter à Athènes : vingt personnes pour toute la ville (ordre de grandeur : 10 à 20 % de citoyens) ---------- */
  P.VILLE = []; [['citoyen', 3], ['femme', 3], ['enfant', 6], ['esclave', 6], ['etranger', 2]].forEach(function (q) { for (var i = 0; i < q[1]; i++) P.VILLE.push(q[0]); });
  P.REGLES = { adulte: ['enfant'], homme: ['femme'], libre: ['esclave'], ici: ['etranger'] };
  P.votants = function (regles) { return P.VILLE.filter(function (q) { return !Object.keys(P.REGLES).some(function (r) { return regles[r] && P.REGLES[r].indexOf(q) >= 0; }); }); };

  /* ---------- naviguer : la pirogue avance vers son étoile, le courant la pousse de côté ---------- */
  P.DEPART = [60, 236]; P.ILE = [272, 92]; P.COURANT = [-9, 0]; P.PAS = 26; P.OISEAUX = 46; P.PLAGE = 13;
  P.voyage = function (cap, oiseaux) {
    var x = P.DEPART[0], y = P.DEPART[1], a = cap * Math.PI / 180, l = [[x, y]], i, d, vu = oiseaux ? P.OISEAUX : P.PLAGE, m = 1e9;
    for (i = 0; i < 200; i++) { x += (P.PAS * Math.sin(a) + P.COURANT[0]) / 8; y += (-P.PAS * Math.cos(a) + P.COURANT[1]) / 8; l.push([x, y]); d = Math.hypot(x - P.ILE[0], y - P.ILE[1]); m = Math.min(m, d); if (d < vu) return { l: l.concat([P.ILE.slice()]), arrive: true, oiseaux: oiseaux && d > P.PLAGE }; if (x < -20 || x > 380 || y < 40) break; }
    return { l: l, arrive: false, pres: m };
  };

  /* ---------- l'or : plus il y en a au marché, moins une pièce vaut. 25 pièces d'argent avant, 22 après (al-Umari) ---------- */
  P.prix = function (q) { return 34 - 0.18 * q; };      // q de 0 (or très rare) à 100 (or partout) ; 50 : comme avant la visite

  /* ---------- copier ou imprimer : des pages après h heures ---------- */
  P.COPIE = 1; P.COMPOSE = 6; P.PRESSE = 20;      // une page à l'heure à la main ; six heures pour ranger les lettres, puis vingt pages à l'heure
  P.pages = function (h) { return { main: Math.floor(h * P.COPIE), presse: Math.floor(Math.max(0, h - P.COMPOSE) * P.PRESSE) }; };

  /* ---------- après 1492 : environ 60 millions d'habitants aux Amériques, environ 90 % de moins un siècle plus tard (Koch, 2019 ; estimations discutées) ---------- */
  P.peuple = function (an) { var a = Math.max(0, Math.min(1, (an - 1492) / 108)); return 60 * Math.pow(0.1, a); };

  /* ---------- voter par ordre ou par tête, 1789 (les nombres varient un peu selon les sources) ---------- */
  P.DEPUTES = { clerge: 291, noblesse: 285, tiers: 578 };
  P.vote = function (mode, amis) { var D = P.DEPUTES, tot = D.clerge + D.noblesse + D.tiers, oui; if (mode === 'ordre') return { oui: 1, non: 2, passe: false }; oui = D.tiers + amis; return { oui: oui, non: tot - oui, passe: oui > tot / 2 }; };

  /* ---------- la fin de l'esclavage, pays par pays ---------- */
  P.LIBRES = [{ id: 'haiti', nom: 'Haïti', an: 1793, x: 107, y: 71 }, { id: 'angleterre', nom: 'colonies britanniques', an: 1834, x: 118, y: 77 }, { id: 'france', nom: 'colonies françaises', an: 1848, x: 126, y: 86 }, { id: 'usa', nom: 'États-Unis', an: 1865, x: 92, y: 56 }, { id: 'bresil', nom: 'Brésil', an: 1888, x: 132, y: 103 }];
  P.libres = function (an) { return P.LIBRES.filter(function (q) { return q.an <= an; }); };

  /* ---------- la vapeur : le feu chauffe l'eau, la vapeur pousse le piston, le piston tourne la roue. La Fusée : 48 km/h en pointe ---------- */
  P.vitesse = function (feu) { return feu < 20 ? 0 : 48 * (feu - 20) / 80; };
  P.TRAJET = 50; P.MOYENS = [{ id: 'pied', nom: 'À pied', v: 5 }, { id: 'cheval', nom: 'Diligence', v: 11 }, { id: 'train', nom: 'Train', v: 28 }];      // Liverpool-Manchester, environ 50 km ; diligence 4 à 5 h, train un peu moins de 2 h

  /* ---------- une ligne sur la carte : quatre peuples inventés, chacun avec ses villages ---------- */
  P.PEUPLES = [[[52, 92], [104, 120], [150, 88]], [[92, 176], [150, 198], [206, 170]], [[196, 108], [252, 96], [300, 124]], [[236, 212], [288, 190], [322, 226]]];
  P.coupes = function (X, pente) { return P.PEUPLES.filter(function (l) { var c = l.map(function (q) { return q[0] - (X + (q[1] - 150) * pente) > 0; }); return c.some(function (v) { return v !== c[0]; }); }).length; };

  /* ---------- 1914 : qui entraîne qui (simplifié) ---------- */
  P.PAYS = [{ id: 'autriche', nom: 'Autriche-Hongrie', x: 236, y: 178 }, { id: 'serbie', nom: 'Serbie', x: 262, y: 236 }, { id: 'russie', nom: 'Russie', x: 312, y: 118 }, { id: 'allemagne', nom: 'Allemagne', x: 184, y: 120 }, { id: 'france', nom: 'France', x: 98, y: 190 }, { id: 'angleterre', nom: 'Royaume-Uni', x: 72, y: 96 }];
  P.LIENS = [{ id: 'a', de: 'autriche', a: 'serbie', jour: '28 juillet' }, { id: 'b', de: 'serbie', a: 'russie', jour: '30 juillet' }, { id: 'c', de: 'russie', a: 'allemagne', jour: '1er août' }, { id: 'd', de: 'allemagne', a: 'france', jour: '3 août' }, { id: 'e', de: 'france', a: 'angleterre', jour: '4 août' }];
  P.entraine = function (coupes) { var pris = ['autriche'], encore = true; while (encore) { encore = false; P.LIENS.forEach(function (l) { if (!coupes[l.id] && pris.indexOf(l.de) >= 0 && pris.indexOf(l.a) < 0) { pris.push(l.a); encore = true; } }); } return pris; };

  /* ---------- la marche du sel : 390 km en 24 jours, 78 compagnons au départ ---------- */
  P.JOURS = 24; P.KM = 390; P.fait = function (j) { return P.KM * Math.min(j, P.JOURS) / P.JOURS; };
  P.foule = function (j) { return Math.round(6 + 54 * j / P.JOURS); };      // des silhouettes, pas un compte : on sait seulement que des milliers de gens ont rejoint la marche

  /* ---------- les Nations unies ---------- */
  P.ONU = [[1945, 51], [1955, 76], [1960, 99], [1961, 104], [1975, 144], [2011, 193], [2025, 193]];
  P.onu = function (an) { var l = P.ONU, i; for (i = 1; i < l.length; i++) if (an <= l[i][0]) return Math.round(l[i - 1][1] + (l[i][1] - l[i - 1][1]) * (an - l[i - 1][0]) / (l[i][0] - l[i - 1][0])); return 193; };
  // une maladie qui passe les frontières : tant qu'un pays ne se protège pas, elle revient partout où l'on relâche
  P.malades = function (pays) { return pays >= 10 ? 0 : Math.round(100 * Math.pow(1 - pays / 10, 0.7)); };

  if (typeof module !== 'undefined' && module.exports) module.exports = P; else R.Calculs = P;
})(typeof window !== 'undefined' ? window : this);
