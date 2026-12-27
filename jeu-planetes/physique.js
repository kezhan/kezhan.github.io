// Mission planètes : la gravité des lancers. Le même fichier sert au jeu (navigateur) et au script
// verifier-lancers.js (node), pour que ce qui est vérifié soit exactement ce qui est joué.
// Unités : celles de la scène SVG (1200 × 620), secondes. Rien n'est à l'échelle : c'est un jouet de gravité.
(function (racine) {
  'use strict';
  var L = 1200, H = 620, PAS = 1 / 240, MARGE = 90;

  // Chaque astre attire la fusée : accélération = gm / distance², vers l'astre.
  function acc(astres, x, y) {
    var ax = 0, ay = 0;
    for (var i = 0; i < astres.length; i++) {
      var a = astres[i], dx = a.x - x, dy = a.y - y, d2 = dx * dx + dy * dy, d = Math.sqrt(d2);
      ax += a.gm * dx / (d2 * d); ay += a.gm * dy / (d2 * d);
    }
    return [ax, ay];
  }
  function vitesse(niv, force) { return niv.vmin + (niv.vmax - niv.vmin) * Math.max(0, Math.min(1, force)); }

  // angle en degrés (0 = vers la droite, 90 = vers le haut de l'écran), force de 0 à 1.
  // Rend { fin: 'cible' | 'astre' | 'perdu', astre, points: [[x, y], …] (un point tous les 1/60 s), t }.
  // Un vol qui dure plus de niv.limite secondes (la fusée tourne en rond) est compté perdu, dans le jeu comme dans la vérification.
  function lancer(niv, angle, force, sansGravite) {
    var r = angle * Math.PI / 180, v = vitesse(niv, force);
    var x = niv.depart.x, y = niv.depart.y, vx = v * Math.cos(r), vy = -v * Math.sin(r);
    var pts = [[x, y]], n = Math.round(niv.limite / PAS), a = sansGravite ? [0, 0] : acc(niv.astres, x, y);
    var passe = !niv.survol;      // « survol » : un astre à frôler avant que l'arrivée compte
    for (var i = 1; i <= n; i++) {
      // saute-mouton (vitesse de Verlet) : stable et identique partout
      vx += a[0] * PAS / 2; vy += a[1] * PAS / 2;
      x += vx * PAS; y += vy * PAS;
      a = sansGravite ? [0, 0] : acc(niv.astres, x, y);
      vx += a[0] * PAS / 2; vy += a[1] * PAS / 2;
      if (i % 4 === 0) pts.push([x, y]);
      for (var k = 0; k < niv.astres.length; k++) {
        var s = niv.astres[k], dx = s.x - x, dy = s.y - y;
        if (niv.survol && s.id === niv.survol.id && dx * dx + dy * dy < niv.survol.r * niv.survol.r) passe = true;
        if (dx * dx + dy * dy < s.r * s.r && !(s.depart && i * PAS < .35)) {
          pts.push([x, y]);
          return { fin: s.cible && passe ? 'cible' : 'astre', astre: s.id, tot: !!s.cible && !passe, points: pts, t: i * PAS };
        }
      }
      if (x < -MARGE || x > (niv.debout ? H : L) + MARGE || y < -MARGE || y > (niv.debout ? L : H) + MARGE) return { fin: 'perdu', points: pts, t: i * PAS };
    }
    return { fin: 'perdu', points: pts, t: niv.limite };
  }

  // Les lancers. « r » est le rayon touché ; pour la cible, c'est sa zone d'arrivée (dessinée en pointillés)
  // et « rd » le rayon de l'astre dessiné. « gm » est la force d'attraction, inventée pour le jeu.
  // « aide » est un lancer réussi au milieu de la zone qui marche (vérifié par verifier-lancers.js).
  var NIVEAUX = {
    // 4 ans : trois poussées toutes faites depuis la Terre vers la Lune
    poussee: {
      depart: { x: 285, y: 412 }, vmin: 150, vmax: 420, limite: 9,
      astres: [
        { id: 'terre', x: 217, y: 461, r: 80, gm: 4.7e6, depart: true },
        { id: 'lune', x: 894, y: 158, r: 96, rd: 46, gm: 1.4e6, cible: true }
      ],
      angle: 36, choix: { petit: .2, moyen: .58, grand: 1 }
    },
    // 7 ans
    lune: {
      depart: { x: 217, y: 436 }, vmin: 240, vmax: 420, limite: 5,
      astres: [
        { id: 'terre', x: 553, y: 447, r: 62, gm: 4.1e6 },
        { id: 'lune', x: 941, y: 149, r: 97, rd: 36, gm: 9e5, cible: true }
      ],
      aide: { angle: 31, force: .86 }
    },
    saturne: {
      depart: { x: 230, y: 334 }, vmin: 240, vmax: 420, limite: 5,
      astres: [
        { id: 'jupiter', x: 591, y: 344, r: 84, gm: 3.7e6 },
        { id: 'saturne', x: 940, y: 420, r: 99, rd: 44, gm: 6e5, cible: true }
      ],
      aide: { angle: -25, force: .28 }
    },
    uranus: {
      depart: { x: 198, y: 539 }, vmin: 240, vmax: 420, limite: 5,
      astres: [
        { id: 'jupiter', x: 464, y: 369, r: 70, gm: 2.7e6 },
        { id: 'saturne', x: 752, y: 264, r: 58, gm: 3.5e6 },
        { id: 'uranus', x: 1017, y: 467, r: 98, rd: 40, gm: 1.4e6, cible: true }
      ],
      aide: { angle: -5, force: .72 }
    },
    // troisième série
    neptune: {
      depart: { x: 120, y: 98 }, vmin: 240, vmax: 420, limite: 7,
      astres: [
        { id: 'jupiter', x: 436, y: 422, r: 72, gm: 5.1e6 },
        { id: 'saturne', x: 651, y: 423, r: 58, gm: 2.8e6 },
        { id: 'uranus', x: 844, y: 401, r: 46, gm: 2.4e6 },
        { id: 'neptune', x: 1069, y: 223, r: 90, rd: 42, gm: 9e5, cible: true }
      ],
      aide: { angle: 2, force: .85 }
    },
    // aller frôler la Lune, puis revenir : arriver sur Terre sans être passé dans le cercle ne compte pas
    retour: {
      depart: { x: 284, y: 174 }, vmin: 240, vmax: 420, limite: 9, survol: { id: 'lune', r: 190 },
      astres: [
        { id: 'lune', x: 747, y: 252, r: 46, gm: 3.88e7 },
        { id: 'terre', x: 181, y: 437, r: 110, rd: 60, gm: 2.4e6, cible: true }
      ],
      aide: { angle: 30, force: .1 }
    }
  };

  // le même lancer, tourné d'un quart de tour : la fusée monte (écran tenu debout) ; mêmes distances, mêmes forces
  function dresser(niv) {
    var n = {}, k; for (k in niv) n[k] = niv[k];
    function q(a) { var o = {}, j; for (j in a) o[j] = a[j]; o.x = a.y; o.y = L - a.x; return o; }
    n.debout = true; n.depart = q(niv.depart); n.astres = niv.astres.map(q);
    if (niv.angle !== undefined) n.angle = niv.angle + 90;
    if (niv.aide) n.aide = { angle: niv.aide.angle + 90, force: niv.aide.force };
    return n;
  }

  var P = { dresser: dresser, L: L, H: H, NIVEAUX: NIVEAUX, lancer: lancer, vitesse: vitesse };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Physique = P;
})(typeof window !== 'undefined' ? window : this);
