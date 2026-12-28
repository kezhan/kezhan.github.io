/* Ce que la nature répond, sans rien dessiner. Chaque expérience est une fonction : on lui donne les réglages et un hasard (de 0 à 1), elle rend une mesure un peu imparfaite, comme dans la vie.
 * verifier.js refait ces calculs autrement. Ce qui est un modèle simplifié le dit ici, et dans outils-jeux/sources.md. */
(function (R) {
  'use strict';
  var C = {}, PI = Math.PI, RAD = PI / 180;
  // un hasard en cloche, entre -1 et 1 (la somme de trois hasards)
  function cloche(a) { return (a() + a() + a()) / 1.5 - 1; } C.cloche = cloche;
  function rond(x, n) { var k = Math.pow(10, n || 0); return Math.round(x * k) / k; } C.rond = rond;

  /* ---------- Ératosthène : l'ombre à midi, le jour le plus long ---------- */
  // le Soleil est juste au-dessus de Syène (on néglige les 0,4 degré d'écart) : l'angle de l'ombre est l'écart de latitude
  C.VILLES = { syene: { nom: 'Syène', lat: 24.1 }, thebes: { nom: 'Thèbes', lat: 25.7 }, memphis: { nom: 'Memphis', lat: 29.85 }, alexandrie: { nom: 'Alexandrie', lat: 31.2 } };
  C.KM = 800; C.STADES = 5000;      // de Syène à Alexandrie
  C.ombreVraie = function (e) { var a = C.VILLES[e.ville].lat - C.VILLES.syene.lat; return { angle: a, ombre: e.baton * Math.tan(a * RAD) * 100 }; };
  C.terre = function (e, h) { var v = C.ombreVraie(e), o = Math.max(0, v.ombre + (v.ombre ? cloche(h) * 0.7 : 0)); o = rond(o, 1); return { ombre: o, angle: rond(Math.atan(o / 100 / e.baton) / RAD, 1) }; };
  // combien de parts comme celle-là font le tour, et la taille de la Terre
  C.parts = function (angle) { return Math.round(360 / angle); }; C.tour = function (n) { return n * C.KM; };

  /* ---------- Ibn al-Haytham : la chambre noire ---------- */
  // trois lampes à 1,2 m du trou ; la lumière va tout droit et se croise dans le trou. Tout est en mètres, le zéro à la hauteur du trou.
  C.LAMPES = { haute: 0.36, milieu: 0, basse: -0.36 }; C.LOIN = 1.2; C.FLAMME = 0.012;
  C.TROUS = { petit: 0.006, moyen: 0.03, grand: 0.09 }; C.MURS = { pres: 0.8, loin: 1.2 };
  C.tache = function (y, trou, mur) { return { y: -y * mur / C.LOIN, d: trou * (1 + mur / C.LOIN) + C.FLAMME * mur / C.LOIN, clarte: trou * trou / Math.pow(trou * (1 + mur / C.LOIN) + C.FLAMME * mur / C.LOIN, 2) }; };
  C.chambre = function (e, h) { var t = C.tache(0, C.TROUS[e.trou], C.MURS[e.mur]), l = Object.keys(C.LAMPES).filter(function (k) { return k !== e.cache; }); return { taches: l.length, large: rond(t.d * 100 * (1 + 0.05 * cloche(h)), 1), ecart: rond(0.36 * C.MURS[e.mur] / C.LOIN * 100 + 0.8 * cloche(h)) }; };

  /* ---------- Galilée : la bille et l'eau ---------- */
  // une boule pleine qui roule sans glisser : a = 5/7 g sin(pente), quel que soit son poids. Un pas fait 15 cm. L'eau coule de 30 mL par seconde.
  C.G = 9.81; C.PAS = 0.15; C.EAU = 30; C.PENTES = { douce: 5, raide: 10 };
  C.temps = function (pas, pente) { return Math.sqrt(2 * pas * C.PAS / (5 / 7 * C.G * Math.sin(C.PENTES[pente] * RAD))); };
  C.chute = function (e, h) { var t = C.temps(e.pas, e.pente); return { t: t, eau: Math.max(1, Math.round(t * C.EAU + 1.4 * cloche(h))) }; };
  // des clochettes posées sur la pente : le rythme est-il régulier ?
  C.rythme = function (places, pente) { var t = places.map(function (p) { return C.temps(p, pente); }), e = [t[0]], i; for (i = 1; i < t.length; i++) e.push(t[i] - t[i - 1]); return { t: t, ecarts: e, regulier: e.every(function (x) { return Math.abs(x / e[0] - 1) < 0.08; }) }; };

  /* ---------- Newton : le prisme ---------- */
  // un prisme de verre de 63 degrés, chaque couleur à sa déviation la plus faible ; l'écran est à 6,7 m (22 pieds). Les indices du verre sont choisis pour retrouver la tache de Newton, longue d'une trentaine de centimètres.
  C.COULEURS = { rouge: 1.52, orange: 1.5238, jaune: 1.5272, vert: 1.5312, bleu: 1.5356, indigo: 1.5394, violet: 1.543 }; C.ANGLE = 63; C.ECRAN = 6.7; C.SOLEIL = 0.5;
  C.devie = function (n) { return (2 * Math.asin(n * Math.sin(C.ANGLE / 2 * RAD)) - C.ANGLE * RAD) / RAD; };
  C.prisme = function (e, h) {
    var rondeur = 2 * C.ECRAN * Math.tan(C.SOLEIL / 2 * RAD) * 100, d = function (k) { return C.devie(C.COULEURS[k]); }, eventail = (d('violet') - d('rouge')) * RAD * C.ECRAN * 100, tout = e.carton === 'tout', k = e.verre === 'un' ? 1 : e.verre === 'encore' ? 2 : 0;
    return { long: Math.max(3, Math.round(rondeur + (tout ? eventail * k : 0) + 0.8 * cloche(h))), couleur: tout ? (k ? 'sept' : 'blanc') : e.carton, devie: tout ? null : k ? rond(d(e.carton) * k + 0.1 * cloche(h), 1) : 0 };
  };

  /* ---------- Ada Lovelace : le programme ---------- */
  // deux colonnes : N commence à 1, le total à 0. Ici rien n'est imparfait : la machine fait exactement ce qu'on lui dit.
  C.programme = function (e) { var n = 1, s = 0, l = [[n, s]], i; for (i = 0; i < e.tours; i++) { if (e.ordre === 'ajoute') { s += n; n += e.pas; } else { n += e.pas; s += n; } l.push([n, s]); } return { total: s, etapes: l }; };

  /* ---------- Semmelweis : un mois dans la première salle ---------- */
  // le hasard compte vraiment, malade par malade. 11 mères malades sur 100, et 2 sur 100 quand les médecins se lavent les mains au chlore (l'ordre de grandeur de 1846 et de 1848). Les autres changements ne font rien.
  C.RISQUE = { avant: 0.11, chlore: 0.02 };
  C.mains = function (e, h) { var p = e.mains === 'chlore' ? C.RISQUE.chlore : C.RISQUE.avant, l = [], i; for (i = 0; i < 100; i++) if (h() < p) l.push(i); return { malades: l.length, lesquelles: l }; };

  /* ---------- Mendel : les pois ---------- */
  // chaque pois reçoit une lettre de chaque parent, au hasard : J (jaune) l'emporte sur v (vert). Six ou sept pois par gousse.
  C.PARENTS = { jaunes: ['JJ', 'JJ'], croise: ['JJ', 'vv'], enfants: ['Jv', 'Jv'] };
  C.pois = function (e, h) { var p = C.PARENTS[e.parents], g = [], j = 0, v = 0, i, k; for (i = 0; i < e.gousses; i++) { var n = 6 + Math.floor(h() * 2), l = []; for (k = 0; k < n; k++) { var a = p[0][h() < 0.5 ? 0 : 1], b = p[1][h() < 0.5 ? 0 : 1], y = a === 'J' || b === 'J'; l.push(y ? 1 : 0); if (y) j++; else v++; } g.push(l); } return { gousses: g, jaunes: j, verts: v }; };

  /* ---------- Marie Curie : le courant ---------- */
  // en cent-milliardièmes d'ampère, les valeurs de 1898
  C.PIERRES = { craie: 0, fabriquee: 0.9, uranium: 2.4, chalcolite: 5.2, pechblende: 6.7 };
  C.curie = function (e, h) { var c = C.PIERRES[e.pierre]; return { courant: c ? rond(Math.max(0.1, c * (1 + 0.05 * cloche(h))), 1) : 0 }; };
  // le tri : à chaque fois, un verre garde presque toute l'activité (en nombre de fois l'uranium)
  C.TRI = [2.8, 17, 90, 400];

  /* ---------- Henrietta Leavitt : les étoiles qui battent ---------- */
  // des céphéides du Petit Nuage de Magellan. La magnitude suit la durée du battement : m = 17,1 - 2,5 x (log10(durée) - 1), pente arrondie. Plus la magnitude est petite, plus l'étoile brille.
  C.ETOILES = { a: 3, b: 7, c: 14, d: 30 };
  C.magnitude = function (jours) { return 17.1 - 2.5 * (Math.log(jours) / Math.LN10 - 1); }; C.eclatRelatif = function (jours) { return Math.pow(10, -0.4 * (C.magnitude(jours) - C.magnitude(3))); };
  // la courbe d'une céphéide : elle monte vite et redescend doucement ; phase de 0 à 1, le plus brillant à 0
  C.courbe = function (ph) { ph = ph - Math.floor(ph); return ph < 0.72 ? 1 - Math.pow(ph / 0.72, 0.8) : (1 - Math.cos((ph - 0.72) / 0.28 * PI)) / 2; };
  // deux fois plus loin : quatre fois moins de lumière
  C.lumiere = function (fois) { return 1 / (fois * fois); };

  /* ---------- Tu Youyou : l'armoise ---------- */
  // un modèle simplifié : la chaleur casse la molécule, et elle est surtout dans les feuilles. Part des parasites que l'extrait fait disparaître, en pour cent.
  C.CHALEURS = { bouillant: 100, chaud: 78, doux: 35 };
  C.force = function (e) { return (e.partie === 'feuilles' ? 1 : 0.12) * 98 / (1 + Math.exp((C.CHALEURS[e.chaleur] - 74) / 10)); };
  C.armoise = function (e, h) { var f = Math.max(0, Math.min(100, C.force(e) + 4 * cloche(h))), reste = Math.round(40 * (1 - f / 100)); return { reste: reste, partis: 40 - reste }; };

  if (typeof module === 'object' && module.exports) module.exports = C; R.Calculs = C;
})(typeof window !== 'undefined' ? window : this);
