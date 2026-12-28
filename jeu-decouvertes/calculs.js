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

  /* ---------- Darwin : une année dans l'île ---------- */
  // un modèle simplifié, réglé sur l'île de Daphne Major en 1977 (Peter et Rosemary Grant) : bec moyen 9,2 mm d'épaisseur, 9,9 mm chez les oiseaux qui restent après la sécheresse, 9,7 mm chez leurs petits. Un an sec : il ne reste que de grosses graines dures, et un gros bec a plus de chances. Une année de pluie : le bec ne change rien aux chances.
  C.BEC = 9.2; C.ECART = 0.8; C.HERITE = 0.7; C.OISEAUX = 200;
  function gauss(h) { return Math.sqrt(-2 * Math.log(1 - h())) * Math.cos(2 * PI * h()); }
  C.chance = function (bec, temps) { return temps === 'sec' ? 1 / (1 + Math.exp((10.95 - bec) / 0.75)) : 0.6; };
  function moyenneDe(l) { return l.reduce(function (a, b) { return a + b; }, 0) / l.length; } C.moyenne = moyenneDe;
  C.pinsons = function (e, h) {
    var n = C.OISEAUX, varie = e.depart === 'varies', av = [], vit = [], ap = [], i; for (i = 0; i < n; i++) av.push(rond(varie ? C.BEC + C.ECART * gauss(h) : C.BEC, 2)); for (i = 0; i < n; i++) if (h() < C.chance(av[i], e.temps)) vit.push(i); if (vit.length < 2) vit = [0, 1];
    function un() { return av[vit[Math.floor(h() * vit.length)]]; }
    // un petit ressemble à ses deux parents, sans les copier ; « au hasard » : son bec ne doit rien à ses parents
    for (i = 0; i < n; i++) ap.push(rond(!varie ? C.BEC : e.petits === 'parents' ? C.BEC + C.HERITE * ((un() + un()) / 2 - C.BEC) + C.ECART * 0.85 * gauss(h) : C.BEC + C.ECART * gauss(h), 2));
    return { avant: av, vivants: vit, apres: ap, bec0: rond(moyenneDe(av), 1), bec1: rond(moyenneDe(vit.map(function (k) { return av[k]; })), 1), bec2: rond(moyenneDe(ap), 1), restent: vit.length };
  };

  /* ---------- Pasteur : le bouillon ---------- */
  // un modèle simplifié : un microbe se partage en deux toutes les deux heures, et l'on voit le bouillon se troubler quand il y en a dix millions. Cru : il y en a déjà mille. Bouilli : aucun, il faut qu'une poussière tombe dedans.
  C.PARTAGE = 2; C.TROUBLE = 1e7; C.MOIS = 30;
  C.croissance = function (n) { return C.PARTAGE * Math.log(C.TROUBLE / n) / Math.LN2 / 24; };      // en jours
  C.cygne = function (e, h) {
    var debut = e.feu === 'cru' ? 0 : e.col === 'droit' ? 2 * h() : e.penche === 'oui' ? 0.6 * h() : null, n = e.feu === 'cru' ? 1000 : e.penche === 'oui' && e.col === 'cygne' ? 20 : 1;
    return { jours: debut === null ? null : Math.max(1, Math.round(debut + C.croissance(n) + 0.3 * cloche(h))) };
  };
  // ses ballons fermés, ouverts un instant puis refermés : combien se troublent, sur vingt (les comptes de 1860)
  C.AIRS = { cour: 20, jura: 8, mont: 5, glace: 1 };
  C.montagne = function (ou, h) { var l = [], i; for (i = 0; i < 20; i++) l.push(h() < C.AIRS[ou] / 20 ? 1 : 0); return l; };

  /* ---------- Zhang Heng : le poids pendu ---------- */
  // personne ne sait ce qu'il y avait dans l'appareil. Ici, deux idées modernes : un poids pendu, ou un poteau debout. Modèle simplifié : le sol fait un seul aller-retour, d'abord dans la direction opposée à la secousse ; le poids reste en arrière et penche donc vers elle.
  C.DIRS = ['n', 'ne', 'e', 'se', 's', 'so', 'o', 'no']; C.SOL = { pres: 40, loin: 8, tres: 1 }; C.CRAN = 2; C.PENDULE = 3; C.AMORTI = 0.1; C.PULSE = 1;      // en millimètres et en secondes ; il faut 2 mm pour ouvrir un dragon
  C.sol = function (t, a) { return t <= 0 || t >= C.PULSE ? 0 : -a * Math.pow(Math.sin(PI * t / C.PULSE), 2); };
  C.penduleAu = function (a, T, pas) { var w = 2 * PI / C.PENDULE, x = 0, v = 0, t = 0, d = pas || 0.002, l = [], q = 2 * PI / C.PULSE; function acc(t) { return t < 0 || t > C.PULSE ? 0 : -a * q * q / 2 * Math.cos(q * t); } while (t < T) { v += d * (-acc(t + d / 2) - 2 * C.AMORTI * w * v - w * w * x); x += d * v; t += d; l.push(x); } return l; };
  C.dragons = function (e, h) {
    var a = C.SOL[e.loin] * (1 + 0.15 * cloche(h)), vers = C.DIRS.indexOf({ ouest: 'o', nord: 'n', est: 'e' }[e.lieu]), b = null, x;
    if (e.dedans === 'poids') { x = C.penduleAu(a, 1.5).filter(function (x) { return Math.abs(x) >= C.CRAN; })[0]; if (x !== undefined) b = (vers + (x > 0 ? 0 : 4) + Math.round(0.35 * cloche(h)) + 8) % 8; }
    else b = Math.floor(h() * 8);      // le poteau tombe au premier frisson, et le sol le secoue dans tous les sens avant qu'il ne penche pour de bon
    return { boule: b, juste: b === vers, senti: e.loin === 'pres' };
  };

  /* ---------- Wegener : les morceaux de la Terre ---------- */
  // de vrais contours (terres.js) sur une vraie boule. On fait tourner le morceau autour du centre de la Terre, et l'on mesure l'écart moyen, en kilomètres, entre son bord et celui de l'Afrique.
  var TE = R.Terres || (typeof require === 'function' ? require('./terres.js') : null), B = C.boule = {}; C.RAYON = 6371;
  B.v = function (p) { var a = p[0] * RAD, b = p[1] * RAD; return [Math.cos(b) * Math.cos(a), Math.cos(b) * Math.sin(a), Math.sin(b)]; }; B.ll = function (v) { return [Math.atan2(v[1], v[0]) / RAD, Math.asin(Math.max(-1, Math.min(1, v[2]))) / RAD]; };
  B.dot = function (a, b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }; B.cross = function (a, b) { return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]; }; B.un = function (a) { var n = Math.sqrt(B.dot(a, a)) || 1; return [a[0] / n, a[1] / n, a[2] / n]; };
  // une rotation est un quaternion [w, x, y, z]
  B.q = function (axe, angle) { var s = Math.sin(angle / 2); return [Math.cos(angle / 2), axe[0] * s, axe[1] * s, axe[2] * s]; }; B.fois = function (a, b) { return [a[0] * b[0] - a[1] * b[1] - a[2] * b[2] - a[3] * b[3], a[0] * b[1] + a[1] * b[0] + a[2] * b[3] - a[3] * b[2], a[0] * b[2] - a[1] * b[3] + a[2] * b[0] + a[3] * b[1], a[0] * b[3] + a[1] * b[2] - a[2] * b[1] + a[3] * b[0]]; };
  B.tourne = function (q, v) { var u = [q[1], q[2], q[3]], c = B.cross(u, v), d = [c[0] + q[0] * v[0], c[1] + q[0] * v[1], c[2] + q[0] * v[2]], e = B.cross(u, d); return [v[0] + 2 * e[0], v[1] + 2 * e[1], v[2] + 2 * e[2]]; };
  B.entre = function (a, b, t) { var d = a.reduce(function (s, x, i) { return s + x * b[i]; }, 0), k = d < 0 ? -1 : 1, q = a.map(function (x, i) { return x * (1 - t) + b[i] * k * t; }), n = Math.sqrt(q.reduce(function (s, x) { return s + x * x; }, 0)); return q.map(function (x) { return x / n; }); };
  B.serre = function (l, pas) { var r = [], i, k; for (i = 0; i < l.length - 1; i++) { var a = B.v(l[i]), b = B.v(l[i + 1]), n = Math.max(1, Math.ceil(Math.acos(Math.min(1, B.dot(a, b))) * C.RAYON / pas)); for (k = 0; k < n; k++) r.push(B.un([a[0] + (b[0] - a[0]) * k / n, a[1] + (b[1] - a[1]) * k / n, a[2] + (b[2] - a[2]) * k / n])); } r.push(B.v(l[l.length - 1])); return r; };

  // le bord que l'on compare : celui de l'Afrique, de la Sierra Leone au Cap ; de l'autre côté, tout le tour du morceau
  function bout(l, a, b) { return l.slice(a, b + 1); } function ferme(l) { return l.concat([l[0]]); } var COTE = { plage: [42, 82], fond: [71, 95] }, PTS = {};
  C.bords = function (m, b) { var k = m + b; return PTS[k] || (PTS[k] = { ici: B.serre(bout(TE.afrique[b], COTE[b][0], COTE[b][1]), 150), la: B.serre(ferme(TE[m][b]), 60) }); };
  C.vides = function (q, m, b) { var p = C.bords(m, b), inv = [q[0], -q[1], -q[2], -q[3]]; return p.ici.map(function (x) { var v = B.tourne(inv, x), k = -1, i, a, d; for (i = 0; i < p.la.length; i++) { a = p.la[i]; d = a[0] * v[0] + a[1] * v[1] + a[2] * v[2]; if (d > k) k = d; } return Math.acos(Math.min(1, k)) * C.RAYON; }); }; C.ecart = function (q, m, b) { return moyenneDe(C.vides(q, m, b)); };
  C.CENTRE = { sud: [-58, -15], australie: [134, -25] }; 
  // on pousse le morceau par petits coups, tant que l'écart diminue
  C.cale = function (q, m, b) {
    var c = B.v(C.CENTRE[m]), pc = B.tourne(q, c), mieux = null, axes = [[1, 0, 0], [0, 1, 0], [0, 0, 1]];
    [0, 0.35, -0.35].forEach(function (d) { var r = B.fois(B.q(pc, d), q), e = C.ecart(r, m, b), pas = 0.12, i, s, u, f, ok; while (pas > 0.002) { ok = false; for (i = 0; i < 3; i++) for (s = -1; s <= 1; s += 2) { u = B.fois(B.q(axes[i], s * pas), r); f = C.ecart(u, m, b); if (f < e) { e = f; r = u; ok = true; } } if (!ok) pas /= 2; } if (Math.acos(Math.min(1, B.dot(pc, B.tourne(r, c)))) * C.RAYON < 2500 && (!mieux || e < mieux.km)) mieux = { q: r, km: e }; });
    return mieux;
  };
  C.PORTEE = 1100;      // au-delà de cet écart, le morceau est encore trop loin pour que l'on mesure
  C.continents = function (e, h, q) { if (C.ecart(q, e.morceau, e.bord) > C.PORTEE) return null; var r = C.cale(q, e.morceau, e.bord); return r && { q: r.q, km: Math.round(r.km * (1 + 0.04 * cloche(h))) }; };

  if (typeof module === 'object' && module.exports) module.exports = C; R.Calculs = C;
})(typeof window !== 'undefined' ? window : this);
