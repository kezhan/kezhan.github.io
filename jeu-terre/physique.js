/* Les calculs du labo de la Terre : plaques, failles, ondes, immeubles, eau, temps qu'il fait, énergie, carbone, glace, roches et atomes. Aucun dessin.
 * Chaque simulation avance pas à pas ; verifier.js la compare à une formule, ou à un autre chemin. Les nombres viennent des sources notées dans outils-jeux/sources.md ; ceux qui sont nos choix le disent. */
(function (R) {
  'use strict';
  var P = {}, AN = P.AN = 365.25 * 86400;
  P.alea = function (g) { var a = g >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  P.source = Math.random;

  /* ---------- la règle du temps : l'Atlantique s'ouvre de 2,5 cm par an (USGS) ---------- */
  P.OUVRE = 0.025;                                                                // mètres par an
  P.DUREES = [['une seconde', 1 / AN], ['une minute', 60 / AN], ['une heure', 3600 / AN], ['un jour', 86400 / AN], ['un mois', 1 / 12], ['un an', 1], ['dix ans', 10], ['cent ans', 100], ['mille ans', 1e3], ['dix mille ans', 1e4], ['cent mille ans', 1e5], ['un million d’années', 1e6], ['dix millions d’années', 1e7], ['cent millions d’années', 1e8], ['un milliard d’années', 1e9]];
  P.ecart = function (ans) { return P.OUVRE * ans; };

  /* ---------- la Terre coupée (USGS) : de la surface au centre, en kilomètres ---------- */
  P.RAYON = 6371;
  P.COUCHES = [{ id: 'croute', nom: 'La croûte', bas: 30, etat: 'solide' }, { id: 'manteau', nom: 'Le manteau', bas: 2900, etat: 'solide' }, { id: 'externe', nom: 'Le noyau externe', bas: 5120, etat: 'liquide' }, { id: 'interne', nom: 'Le noyau interne', bas: 6371, etat: 'solide' }];
  P.couche = function (km) { for (var i = 0; i < 4; i++) if (km <= P.COUCHES[i].bas) return P.COUCHES[i]; return P.COUCHES[3]; };
  // l'onde S secoue de côté : elle traverse ce qui est solide, et s'arrête au premier liquide
  P.fondS = function () { for (var i = 0, haut = 0; i < 4; i++) { if (P.COUCHES[i].etat === 'liquide') return haut; haut = P.COUCHES[i].bas; } return haut; };

  /* ---------- la faille : les deux bords glissent sans arrêt, la faille reste coincée, puis lâche d'un coup ---------- */
  P.GLISSE = 0.034;                                                               // mètres par an, un morceau de la faille de San Andreas (USGS)
  P.Faille = function () { this.t = 0; this.charge = 0; this.seuil = this.tire(); this.seismes = []; };
  P.Faille.prototype.tire = function () { return 3 + 3.4 * P.source(); };         // elle ne lâche pas toujours au même moment : de 3 à 6,4 m, notre choix, autour des mesures de 1906
  P.Faille.prototype.avance = function (ans) { var i; for (i = 0; i < ans; i++) { this.t++; this.charge += P.GLISSE; if (this.charge >= this.seuil) { this.seismes.push({ t: this.t, saut: this.charge }); this.charge = 0; this.seuil = this.tire(); return true; } } return false; };

  /* ---------- les ondes : P pousse et court devant, S secoue et arrive après ---------- */
  P.VP = 6; P.VS = 3.5;                                                           // kilomètres par seconde, dans la croûte (USGS, entre Memphis et Saint-Louis)
  P.retard = function (km) { return km / P.VS - km / P.VP; };
  P.distance = function (s) { return s / (1 / P.VS - 1 / P.VP); };
  P.STATIONS = [{ id: 'A', x: 32, y: 33 }, { id: 'B', x: 140, y: 22 }, { id: 'C', x: 113, y: 86 }];                 // une carte de 180 km sur 100
  P.FOYER = { x: 92, y: 58 };
  P.loin = function (s, q) { q = q || P.FOYER; return Math.hypot(s.x - q.x, s.y - q.y); };
  // le tracé : un peu de bruit, l'arrivée de P, puis celle de S, plus forte
  P.trace = function (s, t) { var d = P.loin(s), a = t - d / P.VP, b = t - d / P.VS, v = 0.05 * Math.sin(t * 9 + s.x) + 0.03 * Math.sin(t * 23.1 + s.y); if (a > 0) v += 0.32 * Math.exp(-a / 2.6) * Math.sin(a * 15); if (b > 0) v += Math.exp(-b / 3.2) * Math.sin(b * 8.5); return v; };
  // le point le plus proche des trois cercles, cherché sur toute la carte
  P.cherche = function (rayons) { var m = null, best = 1e9, x, y, e; for (x = 0; x <= 180; x++) for (y = 0; y <= 100; y++) { e = 0; P.STATIONS.forEach(function (s, i) { e += Math.pow(Math.hypot(x - s.x, y - s.y) - rayons[i], 2); }); if (e < best) { best = e; m = { x: x, y: y, e: Math.sqrt(e / 3) }; } } return m; };

  /* ---------- l'immeuble : une masse sur un ressort, avec un peu de frein ---------- */
  P.periode = function (etages) { return etages / 10; };                          // dix étages : environ une seconde
  // le sol va et vient avec la période Ts ; on rend l'accélération ressentie en haut, comparée à celle du sol, une fois le mouvement installé
  P.secoue = function (T0, Ts, frein, garde) { var w = 2 * Math.PI / T0, W = 2 * Math.PI / Ts, dt = Math.min(T0, Ts) / 400, x = 0, v = 0, t = 0, fin = Math.max(24 * T0, 24 * Ts), m = 0, l = [], k = 0;
    function acc(X, V, t) { return -2 * frein * w * V - w * w * X - Math.sin(W * t); }
    while (t < fin) { var a1 = acc(x, v, t), v2 = v + a1 * dt / 2, a2 = acc(x + v * dt / 2, v2, t + dt / 2), v3 = v + a2 * dt / 2, a3 = acc(x + v2 * dt / 2, v3, t + dt / 2), v4 = v + a3 * dt, a4 = acc(x + v3 * dt, v4, t + dt); x += dt * (v + 2 * v2 + 2 * v3 + v4) / 6; v += dt * (a1 + 2 * a2 + 2 * a3 + a4) / 6; t += dt; if (t > fin * 0.75) m = Math.max(m, Math.abs(2 * frein * w * v + w * w * x)); if (garde && k++ % 10 === 0) l.push(x); } return garde ? { fort: m, l: l } : m; };
  P.secoueFormule = function (T0, Ts, z) { var r = T0 / Ts; return Math.sqrt((1 + Math.pow(2 * z * r, 2)) / (Math.pow(1 - r * r, 2) + Math.pow(2 * z * r, 2))); };
  P.ISOLE = { T: 3, frein: 0.15 }; P.FREIN = 0.05;                                // sur des patins souples, tout glisse lentement ensemble : valeurs courantes, nos choix

  /* ---------- la goutte d'eau : combien de temps on reste quelque part, en moyenne, et où l'on peut aller ---------- */
  P.LIEUX = { mer: { nom: 'la mer', jours: 3200 * 365, va: { air: 1 } }, air: { nom: 'l’air', jours: 9, va: { mer: 0.9, neige: 0.03, riviere: 0.04, sol: 0.03 } }, neige: { nom: 'le glacier', jours: 50 * 365, va: { riviere: 1 } }, riviere: { nom: 'la rivière', jours: 120, va: { mer: 0.8, air: 0.2 } }, sol: { nom: 'le sol', jours: 45, va: { arbre: 0.7, nappe: 0.3 } }, arbre: { nom: 'l’arbre', jours: 1, va: { air: 1 } }, nappe: { nom: 'l’eau souterraine', jours: 150 * 365, va: { riviere: 1 } } };
  P.duree = function (j) { return j < 60 ? Math.round(j) + (Math.round(j) > 1 ? ' jours' : ' jour') : j < 730 ? Math.round(j / 30.4) + ' mois' : Math.round(j / 365) + ' ans'; };
  // mille gouttes parties de la mer : neuf sur dix y retombent tout de suite (NOAA)
  P.mille = function () { var n = 0, i; for (i = 0; i < 1000; i++) if (P.source() < 0.9) n++; return n; };

  /* ---------- le temps qu'il fait, et le climat : une ville inventée, où un jour d'été fait 24 °C en moyenne ---------- */
  P.ETE = 24; P.ECART = 4;
  P.jour = function (plus) { var u = 1 - P.source(), v = P.source(); return P.ETE + (plus || 0) + P.ECART * Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v); };
  P.jours = function (n, plus) { var l = [], i; for (i = 0; i < n; i++) l.push(P.jour(plus)); return l; };
  function erf(x) { var s = x < 0 ? -1 : 1; x = Math.abs(x); var t = 1 / (1 + 0.3275911 * x); return s * (1 - (((((1.061405429 * t - 1.453152027) * t) + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * Math.exp(-x * x)); }
  P.chanceAuDessus = function (T, plus) { return (1 - erf((T - P.ETE - (plus || 0)) / P.ECART / Math.SQRT2)) / 2; };

  /* ---------- la couverture de gaz : ce qui entre, ce qui sort ---------- */
  P.SOLEIL = 1361; P.RENVOI = 0.3; P.SIGMA = 5.670374e-8; P.ENTRE = P.SOLEIL * (1 - P.RENVOI) / 4; P.CHALEUR = 2.9e8;      // une couche d'eau de 70 mètres, à réchauffer
  P.sort = function (T, g) { return (1 - g / 2) * P.SIGMA * Math.pow(T, 4); };      // g : la part de la chaleur du sol que la couche de gaz arrête, de 0 à 1
  P.equilibre = function (g) { return Math.pow(P.ENTRE / ((1 - g / 2) * P.SIGMA), 0.25); };
  P.chauffe = function (T, g, ans) { var dt = AN / 24, n = Math.round(ans * 24), i; for (i = 0; i < n; i++) T += dt * (P.ENTRE - P.sort(T, g)) / P.CHALEUR; return T; };

  /* ---------- la baignoire de carbone ---------- */
  P.ROBINET = 42.2; P.NIVEAU = 425.7; P.AVANT = 280; P.PPM = 7.78; P.DEJA = 1.36; P.PAR_MILLE = 0.45;       // milliards de tonnes de CO2 par an ; ppm ; milliards de tonnes par ppm ; °C déjà gagnés ; °C par mille milliards de tonnes (GIEC)
  // d'une bouffée de CO2, la mer et les forêts reprennent une part vite, une part lentement, et il en reste longtemps (Joos et ses collègues, 2013) : [part, durée en années]
  P.PARTS = [[0.2173, Infinity], [0.2240, 394.4], [0.2824, 36.54], [0.2763, 4.304]];
  // le passé : des envois qui ont grandi d'un même pourcentage chaque année, celui qui donne juste le niveau de 2025
  P.surplus = function (r) { return P.PARTS.map(function (q) { return q[0] * P.ROBINET / P.PPM / (r + 1 / q[1]); }); };
  function total(l) { return l.reduce(function (a, b) { return a + b; }, 0); }
  P.HAUSSE = (function () { var a = 0.001, b = 0.2, i, m; for (i = 0; i < 60; i++) { m = (a + b) / 2; if (total(P.surplus(m)) > P.NIVEAU - P.AVANT) a = m; else b = m; } return a; })();
  // but : ce qu'il reste du robinet en 2050, de 0 à 1. On descend tout droit de 2025 à 2050, puis on ne change plus
  P.robinet = function (an, but) { return P.ROBINET * (an >= 2050 ? but : 1 + (but - 1) * (an - 2025) / 25); };
  P.baignoire = function (but, fin) {
    var c = P.surplus(P.HAUSSE), n = P.AVANT + total(c), somme = 0, l = [], a, e, m;
    for (a = 2025; a <= (fin || 2100); a++) { e = (P.robinet(a, but) + P.robinet(a + 1, but)) / 2; c = c.map(function (v, i) { var q = P.PARTS[i]; return v * Math.exp(-1 / q[1]) + q[0] * e / P.PPM * Math.exp(-0.5 / q[1]); }); m = P.AVANT + total(c); l.push({ an: a, robinet: P.robinet(a, but), niveau: n, chaud: P.DEJA + P.PAR_MILLE * somme / 1000, somme: somme, pris: Math.max(0, e - (m - n) * P.PPM) }); n = m; somme += e; }
    return l;
  };

  /* ---------- ce que chaque chose change : kilos de CO2 par an (Wynes et Nicholas, 2017) ---------- */
  P.GESTES = [{ id: 'ampoules', nom: 'Changer les ampoules', kg: 100 }, { id: 'tri', nom: 'Tout recycler', kg: 200 }, { id: 'assiette', nom: 'Manger des plantes', kg: 800 }, { id: 'avion', nom: 'Un long vol de moins', kg: 1600 }, { id: 'voiture', nom: 'Vivre sans voiture', kg: 2400 }];
  P.EOLIENNE = 6.9e6 * (0.490 - 0.011);                                           // une éolienne de 3 MW, 6,9 GWh par an, à la place du gaz : en kilos par an

  /* ---------- la glace qui flotte, la glace posée ---------- */
  P.GLACE = 0.917;                                                                // la glace pèse 917 grammes par litre, l'eau douce 1 000
  // un bac de base 1, avec 1 d'eau ; une glace de volume v. Rend la hauteur de l'eau quand la part q a fondu
  P.eau = function (v, q, posee) { var fondu = v * q * P.GLACE, reste = v * (1 - q), sous = posee ? 0 : reste * P.GLACE; return 1 + fondu + sous; };

  /* ---------- la carotte de glace : les grandes vagues de froid. Courbe simplifiée : elle respecte les bornes publiées (174 au plus bas, moins de 300 au plus haut, environ 180 au froid et 280 au chaud), pas chaque détail ---------- */
  P.VAGUES = [[0, 280], [11, 265], [20, 185], [60, 205], [100, 235], [128, 285], [140, 190], [200, 230], [240, 275], [252, 195], [290, 230], [333, 298], [345, 195], [380, 230], [410, 283], [432, 185], [480, 240], [491, 245], [530, 195], [570, 245], [620, 235], [632, 185], [667, 174], [695, 243], [740, 190], [785, 245], [800, 190]];        // milliers d'années, ppm
  P.co2 = function (ka) { var l = P.VAGUES, i; for (i = 1; i < l.length; i++) if (ka <= l[i][0]) { var a = l[i - 1], b = l[i], q = (ka - a[0]) / (b[0] - a[0]); q = q * q * (3 - 2 * q); return a[1] + (b[1] - a[1]) * q; } return l[l.length - 1][1]; };

  /* ---------- la montagne et sa racine : la croûte flotte sur le manteau, bien plus lourd ---------- */
  P.CROUTE = 35; P.LARGE = 600; P.RAPPROCHE = 20;                                 // km d'épaisseur, km de large, km par million d'années (2 cm par an)
  P.epaisseur = function (km) { return P.CROUTE * P.LARGE / (P.LARGE - km); };
  P.altitude = function (km) { return (P.epaisseur(km) - P.CROUTE) * (1 - 2.8 / 3.3); };
  P.racine = function (km) { return (P.epaisseur(km) - P.CROUTE) * 2.8 / 3.3; };
  P.RENCONTRES = { 'terre+terre': 'montagne', 'mer+terre': 'volcans', 'terre+mer': 'volcans', 'mer+mer': 'iles' };

  /* ---------- le cycle des roches : chaque geste de la Terre mène quelque part ---------- */
  P.ROCHES = { granite: { nom: 'Granite', genre: 'magmatique' }, sable: { nom: 'Sable', genre: 'grains' }, gres: { nom: 'Grès', genre: 'sédimentaire' }, gneiss: { nom: 'Gneiss', genre: 'métamorphique' }, quartzite: { nom: 'Quartzite', genre: 'métamorphique' }, magma: { nom: 'Magma', genre: 'fondu' } };
  P.GESTES_TERRE = { user: { granite: 'sable', gres: 'sable', gneiss: 'sable', quartzite: 'sable' }, tasser: { sable: 'gres' }, serrer: { granite: 'gneiss', gres: 'quartzite' }, fondre: { granite: 'magma', gres: 'magma', gneiss: 'magma', quartzite: 'magma', sable: 'magma' }, refroidir: { magma: 'granite' } };

  /* ---------- l'horloge des atomes : chacun a la même chance de changer, à chaque instant ---------- */
  P.DEMI = 704;                                                                   // millions d'années : l'uranium 235 devient du plomb 207
  P.Atomes = function (n) { this.n = n; this.reste = n; this.t = 0; this.quand = []; for (var i = 0; i < n; i++) this.quand.push(-P.DEMI * Math.log(1 - P.source()) / Math.LN2); };
  P.Atomes.prototype.a = function (t) { return this.quand.filter(function (q) { return q > t; }).length; };
  P.part = function (t) { return Math.pow(0.5, t / P.DEMI); }; P.age = function (part) { return -P.DEMI * Math.log(part) / Math.LN2; };

  /* ---------- toute l'histoire en un jour ---------- */
  P.TERRE = 4540;                                                                 // millions d'années (USGS)
  P.heure = function (ma) { return 24 * (1 - ma / P.TERRE); }; P.ilya = function (h) { return P.TERRE * (1 - h / 24); };
  P.dit = function (h) { var s = Math.floor(h * 3600 + 1e-6), H = Math.floor(s / 3600), M = Math.floor(s % 3600 / 60); return H + ' h ' + String(M).padStart(2, '0'); };
  P.DATES = [{ id: 'vie', nom: 'Première trace de vie connue', ma: 3500 }, { id: 'air', nom: 'De l’oxygène dans l’air', ma: 2400 }, { id: 'trilobite', nom: 'Trilobites', ma: 521 }, { id: 'dino', nom: 'Dinosaures', ma: 230 }, { id: 'fin', nom: 'Fin des grands dinosaures', ma: 66 }, { id: 'nous', nom: 'Notre espèce', ma: 0.3 }];

  if (typeof module === 'object' && module.exports) module.exports = P; else R.Physique = P;
})(this);
