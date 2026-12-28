/* La physique du tour du monde des sports : huit petites simulations, sans dessin. Lues par la page et par verifier.js.
 * Longueurs en mètres, durées en secondes, forces en newtons. Les corps sont simplifiés (un poids, un appui, un pivot) ; les lois sont les vraies. */
(function (R) {
  'use strict';
  var G = 9.81, S = {};
  function borne(a, x, b) { return Math.max(a, Math.min(b, x)); } S.borne = borne;
  S.alea = function (g) { var s = g >>> 0 || 1; return function () { s = (s + 0x6D2B79F5) | 0; var t = Math.imul(s ^ (s >>> 15), 1 | s); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };

  /* 1. Karaté : l'équilibre. Le poids tombe entre les pieds ; une poussée en haut du corps le fait basculer autour du pied arrière. */
  var K = S.karate = { M: 35, JAMBE: 0.8, BUSTE: 0.32 };
  K.hautMax = function (ecart) { return Math.sqrt(Math.max(0.01, K.JAMBE * K.JAMBE - ecart * ecart / 4)); };
  K.hanche = function (ecart, bas) { var h = K.hautMax(ecart); return h - bas * Math.max(0, h - 0.42); };      // bas : de 0 (jambes tendues) à 1 (genoux très pliés)
  K.tient = function (ecart, bas) { return K.M * G * (ecart / 2 + 0.06) / (K.hanche(ecart, bas) + K.BUSTE); };      // la plus grande poussée supportée
  // sur une jambe : un bâton posé sur un pied. x : le penché, en radians ; appui : ce que l'enfant corrige, de -1 à 1.
  K.pied = function (vent) { return { x: 0.04, v: 0, t: 0, tombe: false, vent: vent || 0 }; };
  K.avancePied = function (p, dt, appui) { if (p.tombe) return p; p.t += dt; var pousse = p.vent * (Math.sin(p.t * 1.3) * 0.5 + Math.sin(p.t * 2.9 + 1) * 0.3); p.v += (3.2 * Math.sin(p.x) - 1.5 * p.v + 1.9 * appui + pousse) * dt; p.x += p.v * dt; if (Math.abs(p.x) > 0.5) p.tombe = true; return p; };

  /* 2. Judo : le levier. Ma hanche est le pivot ; mon partenaire penche d'un angle a (en degrés) ; je tire sa manche, à hauteur d'épaule. */
  var J = S.judo = { CENTRE: 0.8, EPAULE: 1.12, VENTRE: 0.12, FORCE: 60 };
  J.effort = function (masse, hanche, a) { var t = Math.tan(a * Math.PI / 180); return Math.max(0, masse * G * (J.VENTRE - (J.CENTRE - hanche) * t) / (J.EPAULE - hanche)); };
  J.passe = function (masse, hanche, a) { return J.effort(masse, hanche, a) <= J.FORCE; };
  // il avance, il recule : son penché va et vient
  J.balance = function (t) { return 13 + 13 * Math.sin(t * 1.9 - 1.4); };

  /* 3. Capoeira : le temps qui revient. Chaque battement a son geste ; « juste » veut dire assez près du battement. */
  var C = S.capoeira = { LARGE: 0.32 };
  C.partie = function (n, tempo, suite) { var l = []; for (var i = 0; i < n; i++) l.push({ t: 1.6 + i * tempo, q: suite[i % suite.length], fait: 0 }); return l; };
  C.toucher = function (l, t, q, large) { var b = null; l.forEach(function (x) { if (!x.fait && Math.abs(x.t - t) <= (large || C.LARGE) && (!b || Math.abs(x.t - t) < Math.abs(b.t - t))) b = x; }); if (!b) return null; b.fait = b.q === q ? 1 : -1; b.ecart = t - b.t; return b; };
  C.passes = function (l, t, large) { var n = 0; l.forEach(function (x) { if (!x.fait && t > x.t + (large || C.LARGE)) { x.fait = -1; n++; } }); return n; };

  /* 4. Football : l'effet (Magnus). Vu du tireur : x à droite, z devant, y en haut. vise : angle en degrés ; effet : de -1 (le ballon tourne et part à gauche) à 1 (à droite). */
  var F = S.foot = { MUR: 9.15, BUT: 18, POTEAU: 3.66, BARRE: 2.44, RAYON: 0.11, V: 23, M: 0.43 };
  F.tir = function (vise, effet) {
    var a = vise * Math.PI / 180, h = 0.235, p = { x: 0, y: F.RAYON, z: 0 }, v = { x: F.V * Math.sin(a) * Math.cos(h), y: F.V * Math.sin(h), z: F.V * Math.cos(a) * Math.cos(h) }, l = [], dt = 0.01, A = 0.5 * 1.2 * Math.PI * F.RAYON * F.RAYON / F.M, s, k, c, i;
    for (i = 0; i < 300; i++) { l.push([p.x, p.y, p.z]); if (p.z >= F.BUT) break; s = Math.hypot(v.x, v.y, v.z); k = A * 0.22 * s; c = A * 0.3 * effet * s;      // frottement de l'air, puis force de côté, à angle droit de la vitesse
      var ax = -k * v.x + c * v.z, az = -k * v.z - c * v.x; v.x += ax * dt; v.z += az * dt; v.y += (-G - k * v.y) * dt; p.x += v.x * dt; p.y = Math.max(F.RAYON, p.y + v.y * dt); p.z += v.z * dt; }
    return l;
  };
  F.au = function (l, z) { for (var i = 1; i < l.length; i++) if (l[i][2] >= z) { var f = (z - l[i - 1][2]) / (l[i][2] - l[i - 1][2]); return [0, 1].map(function (k) { return l[i - 1][k] + f * (l[i][k] - l[i - 1][k]); }); } return null; };
  // mur : [gauche, droite] ; gardien : [gauche, droite] qu'il peut couvrir. Rend 'but', 'mur', 'gardien' ou 'dehors'.
  F.juge = function (l, mur, gardien) { var m = F.au(l, F.MUR), b = F.au(l, F.BUT); if (m && m[0] > mur[0] - F.RAYON && m[0] < mur[1] + F.RAYON && m[1] < 2.4) return 'mur'; if (!b || Math.abs(b[0]) > F.POTEAU - F.RAYON || b[1] > F.BARRE - F.RAYON) return 'dehors'; return b[0] > gardien[0] && b[0] < gardien[1] ? 'gardien' : 'but'; };

  /* 5. Basket en fauteuil : l'élan. Une poussée donne de la vitesse, le sol en reprend peu à peu. */
  var B = S.fauteuil = { SOL: { parquet: 0.32, tapis: 0.85 } };
  B.depart = function (sol) { return { x: 0, v: 0, sol: B.SOL[sol || 'parquet'], mains: 0, poussees: 0, marcher: false }; };
  B.pousse = function (s, force) { if (s.mains >= 2) { s.marcher = true; return false; } s.mains++; s.poussees++; s.v += force; return true; };      // deux poussées, pas plus, le ballon sur les genoux
  B.dribble = function (s) { s.mains = 0; };
  B.avance = function (s, dt) { s.v = Math.max(0, s.v - (s.sol + 0.03 * s.v * s.v) * dt); s.x += s.v * dt; return s; };
  B.roule = function (force, sol) { var s = B.depart(sol); B.pousse(s, force); while (s.v > 0) B.avance(s, 0.005); return s.x; };

  /* 6. Patinage : la rotation. Ce qui se garde, c'est (masse × distance²) × vitesse : bras serrés, on tourne plus vite. */
  var P = S.patin = { CORPS: 0.62, BRAS: 2.3, MIN: 0.14, MAX: 0.68 };
  P.inertie = function (r) { return P.CORPS + 2 * P.BRAS * r * r; };
  P.depart = function (tours) { return { L: tours * P.inertie(P.MAX), a: 0, r: P.MAX }; };
  P.vitesse = function (s) { return s.L / P.inertie(s.r); };      // en tours par seconde
  P.avance = function (s, dt, but) { s.r += borne(-1.6 * dt, but - s.r, 1.6 * dt); s.L *= Math.exp(-0.018 * dt); s.a += P.vitesse(s) * dt; return s; };

  /* 7. Natation : la glisse. L'eau freine selon la forme du corps, et bien plus près de la surface, où l'on fait des vagues. */
  var N = S.nage = { LONG: 25, REGLE: 15, NAGE: 1.25 };
  N.freine = function (forme, prof) { return (0.95 - 0.68 * forme) * (1 + 1.3 * Math.exp(-prof / 0.2)); };      // forme : 0 bras ouverts, 1 en fuseau
  N.depart = function () { return { x: 0, v: 2.9, prof: 0.6, t: 0, nage: false, sorti: 0 }; };
  N.avance = function (s, dt, forme, prof) {
    s.t += dt; s.prof += borne(-0.7 * dt, prof - s.prof, 0.7 * dt); var f = N.freine(forme, s.prof);
    if (s.nage) s.v += (N.NAGE * (s.prof < 0.3 ? 1 : 0.8) - s.v) * Math.min(1, dt * 2.2); else s.v = Math.max(0, s.v - (f * s.v * s.v * 0.4 + 0.03) * dt);
    s.x += s.v * dt; if (!s.sorti && s.prof < 0.22) s.sorti = s.x; return s;
  };
  N.glisse = function (forme, prof) { var s = N.depart(); s.prof = prof; while (s.v > 0.35 && s.t < 60) N.avance(s, 0.01, forme, prof); return s.x; };

  /* 8. Course de fond : la réserve de souffle. Au-dessus de sa vitesse tranquille, on puise ; en dessous, on refait le plein. L'air freine, sauf derrière quelqu'un. */
  var E = S.course = { TRANQUILLE: 4, RESERVE: 100 };
  E.cout = function (v, vent, abri) { var a = v + (vent || 0); return v + 0.0075 * a * a * (abri ? 0.35 : 1); };      // ce que coûte une vitesse
  E.depart = function () { return { x: 0, t: 0, v: 0, r: E.RESERVE, vide: false }; };
  E.avance = function (s, dt, but, vent, abri) { var v = s.vide ? Math.min(but, 2.4) : but; s.v += (v - s.v) * Math.min(1, dt * 2); var trop = E.cout(s.v, vent, abri) - E.TRANQUILLE - 0.12; s.r = Math.min(E.RESERVE, s.r - (trop > 0 ? trop : trop * 0.6) * dt); if (s.r <= 0) { s.r = 0; s.vide = true; } if (s.r > 25) s.vide = false; s.x += s.v * dt; s.t += dt; return s; };

  if (typeof module !== 'undefined' && module.exports) module.exports = S; else R.Simulation = S;
})(typeof window === 'undefined' ? this : window);
