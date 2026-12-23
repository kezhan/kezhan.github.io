// Les défis de l'atelier. Chaque roue est décrite par son nombre de dents n ; sa place est donnée en clair (x, y),
// ou « de » une autre roue dans une direction a (en degrés), ou « entre » deux roues qu'elle touche toutes les deux.
// trou : un axe libre où l'enfant pose une roue du tiroir (n = la roue prévue, piege = aucune roue ne doit y aller).
// Le plan de travail mesure 1000 × 500. verifier.js prouve que chaque défi a une solution et que les réponses sont justes.
(function (racine) {
  'use strict';
  var Sim = racine.Sim || (typeof require !== 'undefined' ? require('./sim.js') : null);

  var D4 = [
    { genre: 'roues', titre: 'La roue qui manque', consigne: 'Glisse la roue sur le trou pour réparer la machine.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 300, y: 245, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 20, de: 'h', a: 0, cible: 1 }],
      tiroir: [20], but: {}, gadget: 'moulinet',
      bravo: 'Les dents se touchent : chaque roue pousse sa voisine.' },
    { genre: 'roues', titre: 'La bonne roue', consigne: 'Quelle roue touche ses deux voisines ?',
      m: 5, pieces: [{ id: 'M', n: 15, x: 325, y: 245, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }],
      tiroir: [10, 20], but: {}, gadget: 'fleur',
      bravo: 'Pour tourner ensemble, les dents doivent se toucher.' },
    { genre: 'roues', titre: 'Ni trop grande, ni trop petite', consigne: 'Trouve la roue qui va juste bien.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 325, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 20, de: 'h', a: 0, cible: 1 }],
      tiroir: [10, 20, 15], but: {}, gadget: 'etoile',
      bravo: 'Trop petite, elle ne touche pas. Trop grande, elle ne rentre pas.' },
    { genre: 'roues', titre: 'À l’envers !', consigne: 'La roue jaune tourne comme la flèche. Et la roue verte ?',
      m: 5, pieces: [{ id: 'M', n: 20, x: 400, y: 250, moteur: 1 }, { id: 'T', n: 15, de: 'M', a: 0, cible: 1 }],
      tiroir: [], but: {}, gadget: 'moulinet', question: { type: 'sens', reponse: 'antihoraire', aide: 'Regarde bien : la verte tourne à l’envers de la jaune.' },
      bravo: 'Deux roues qui se touchent tournent en sens inverse.' },
    { genre: 'roues', titre: 'La plus rapide', consigne: 'Touche la roue qui tourne le plus vite.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 330, y: 255, moteur: 1 }, { id: 'A', n: 10, de: 'M', a: 0 }, { id: 'B', n: 15, de: 'A', a: 0 }],
      tiroir: [], but: {}, question: { type: 'rapide', reponse: 'A', aide: 'Pas celle-ci. Regarde le point blanc de chaque roue.' },
      bravo: 'La petite roue tourne le plus vite.' },
    { genre: 'roues', titre: 'La plus lente', consigne: 'Touche la roue qui tourne le plus lentement.',
      m: 5, pieces: [{ id: 'M', n: 10, x: 300, y: 255, moteur: 1 }, { id: 'A', n: 20, de: 'M', a: 0 }, { id: 'B', n: 15, de: 'A', a: 0 }],
      tiroir: [], but: {}, question: { type: 'lente', reponse: 'A', aide: 'Pas celle-ci. Regarde le point blanc de chaque roue.' },
      bravo: 'La grande roue tourne le plus lentement.' },
    { genre: 'balance', titre: 'La balançoire', consigne: 'Assieds le petit pour que la balançoire soit bien droite.',
      places: [1, 2, 3, 4], fixes: [{ d: -3, m: 1 }], tiroir: [{ m: 1 }], solution: { p3: 0 },
      bravo: 'Même poids, même distance du milieu : c’est l’équilibre.' },
    { genre: 'balance', titre: 'Le gros et le petit', consigne: 'Le gros est lourd. Où asseoir le petit ?',
      places: [1, 2, 3, 4], fixes: [{ d: -2, m: 2 }], tiroir: [{ m: 1 }], solution: { p4: 0 },
      bravo: 'Le plus léger s’assoit plus loin du milieu.' },
    { genre: 'roues', titre: 'Deux roues à poser', consigne: 'Il manque deux roues. Pose-les au bon endroit.',
      m: 4, pieces: [{ id: 'M', n: 15, x: 215, y: 300, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: -22, trou: 1 }, { id: 'A', n: 10, de: 'h1', a: 30 },
        { id: 'h2', n: 15, de: 'A', a: -28, trou: 1 }, { id: 'T', n: 15, de: 'h2', a: 22, cible: 1 }],
      tiroir: [15, 20], but: {}, gadget: 'fleur',
      bravo: 'Chaque roue entraîne la suivante, jusqu’au bout.' },
    { genre: 'roues', titre: 'La grande machine', consigne: 'Répare la grande machine : trois roues à poser.',
      m: 4, pieces: [{ id: 'M', n: 10, x: 130, y: 250, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: 25, trou: 1 }, { id: 'h2', n: 15, de: 'h1', a: -30, trou: 1 },
        { id: 'A', n: 20, de: 'h2', a: 28 }, { id: 'h3', n: 10, de: 'A', a: -25, trou: 1 }, { id: 'T', n: 15, de: 'h3', a: 20, cible: 1 }],
      tiroir: [10, 15, 20], but: {}, gadget: 'etoile',
      bravo: 'Bravo ! Toute la machine tourne, roue après roue.' }
  ];

  var D7 = [
    { genre: 'roues', titre: 'La roue qui manque', consigne: 'Glisse sur l’axe libre la roue qui touche ses deux voisines. Le nombre écrit sur chaque roue, c’est son nombre de dents.',
      m: 4, pieces: [{ id: 'M', n: 10, x: 330, y: 300, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: -20, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 25, cible: 1 }],
      tiroir: [10, 15, 30, 20], but: {}, gadget: 'moulinet',
      bravo: 'Les dents s’emboîtent : la roue du moteur entraîne la suivante, qui entraîne la dernière.' },
    { genre: 'roues', titre: 'Dans quel sens ?', consigne: 'Le moteur va démarrer dans le sens de la flèche. Dans quel sens tournera l’hélice, tout au bout ?',
      m: 4, pieces: [{ id: 'M', n: 15, x: 230, y: 290, moteur: 1 }, { id: 'A', n: 10, de: 'M', a: -25 }, { id: 'B', n: 20, de: 'A', a: 20 }, { id: 'T', n: 15, de: 'B', a: -20, cible: 1 }],
      tiroir: [], but: {}, gadget: 'moulinet',
      question: { type: 'sens', reponse: 'antihoraire', aide: 'Suis la chaîne avec ton doigt : chaque roue tourne à l’envers de celle qui la pousse. Sens, contresens, sens…' },
      bravo: 'Chaque roue inverse le sens. Quatre roues : la 1re et la 3e tournent dans un sens, la 2e et la 4e dans l’autre.' },
    { genre: 'roues', titre: 'Le bon chemin', consigne: 'L’hélice doit tourner dans le même sens que le moteur. Par en haut ou par en bas ? Choisis ton chemin.',
      m: 5, pieces: [{ id: 'M', n: 10, x: 375, y: 235, moteur: 1 }, { id: 'T', n: 10, x: 625, y: 235, cible: 1 },
        { id: 'h1', n: 20, entre: ['M', 'T'], cote: -1, trou: 1 }, { id: 'h2', n: 15, de: 'M', a: 66.42, trou: 1, piege: 1 }, { id: 'h3', n: 15, de: 'T', a: 113.58, trou: 1, piege: 1 }],
      tiroir: [15, 20, 15], but: { sens: 1 }, gadget: 'moulinet',
      aides: { sens: 'L’hélice tourne à l’envers ! Par ce chemin, il y a quatre roues : la dernière tourne à l’opposé de la première. Essaie l’autre chemin.',
        bloque: 'Tout est coincé ! Les deux chemins se contredisent : par en haut l’hélice veut tourner dans un sens, par en bas dans l’autre. Enlève des roues.' },
      bravo: 'Trois roues à la file : la première et la dernière tournent dans le même sens.' },
    { genre: 'roues', titre: 'Deux fois plus de dents', consigne: 'La roue de 10 dents entraîne la roue de 20 dents. Quand la petite fait 2 tours, combien de tours fait la grande ?',
      m: 6, pieces: [{ id: 'M', n: 10, x: 380, y: 265, moteur: 1 }, { id: 'T', n: 20, de: 'M', a: 0, cible: 1 }],
      tiroir: [], but: {}, compteurs: 1,
      question: { type: 'tours', tours: 2, choix: [1, 2, 4], reponse: 1, aide: 'À chaque tour, la petite roue fait avancer 10 dents. La grande en a 20 : il lui faut plus de temps pour faire un tour.' },
      bravo: '10 dents entraînent 20 dents : la grande tourne 2 fois moins vite. Deux tours de la petite, un seul tour de la grande.' },
    { genre: 'roues', titre: 'Le manège au ralenti', consigne: 'Le manège doit tourner 3 fois moins vite que le moteur. Choisis la roue du moteur et la roue du manège.',
      m: 4.5, pieces: [{ id: 'hM', n: 10, x: 410, y: 240, trou: 1, moteur: 1 }, { id: 'hT', n: 30, de: 'hM', a: 0, trou: 1, cible: 1 }],
      tiroir: [20, 30, 10, 20], but: { rapport: 1 / 3 }, gadget: 'manege', compteurs: 1,
      aides: { rapport: { 1: 'Deux roues pareilles : le manège tourne aussi vite que le moteur. Il faut une petite roue qui entraîne une grande.',
        3: 'Oh là ! La grande roue entraîne la petite : le manège tourne 3 fois plus vite. Échange les deux roues.' } },
      bravo: '10 dents entraînent 30 dents : il faut 3 tours de moteur pour 1 tour de manège.' },
    { genre: 'force', machine: 'levier', titre: 'Le levier', consigne: 'La caisse pèse 12. Boulon appuie avec une force de 5 seulement. Où doit-il se placer pour la soulever ?',
      poids: 12, dCharge: 1, force: 5, places: [1, 2, 3, 4], tiroir: [{ robot: 1 }], solution: { p3: 0 },
      bravo: 'Plus on appuie loin du pivot, moins il faut de force : 3 fois plus loin, 3 fois moins de force.' },
    { genre: 'force', machine: 'poulie', titre: 'Les poulies', consigne: 'La caisse pèse 12. Boulon tire avec une force de 4. Quel montage de poulies lui faut-il ?',
      poids: 12, force: 4, tiroir: [{ v: 1 }, { v: 4 }, { v: 2 }], solution: { ici: 1 },
      bravo: 'Quatre brins de corde portent la caisse : chacun n’en porte que le quart. En échange, Boulon tire 4 fois plus de corde.' },
    { genre: 'force', machine: 'plan', titre: 'Le plan incliné', consigne: 'Le chariot pèse 12. Boulon pousse avec une force de 5. Quelle planche choisir pour monter sur l’estrade ?',
      poids: 12, hauteur: 1, force: 5, tiroir: [{ v: 2 }, { v: 4 }, { v: 3 }], solution: { ici: 2 },
      bravo: 'Plus la pente est longue et douce, moins il faut de force. En échange, le chemin est plus long.' },
    { genre: 'roues', titre: 'La machine à pièges', consigne: 'Fais tourner l’étoile. Attention : tous les axes libres ne sont pas bons à prendre !',
      m: 3.5, pieces: [{ id: 'M', n: 10, x: 190, y: 300, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: -28, trou: 1 }, { id: 'A', n: 15, de: 'h1', a: 22 },
        { id: 'h3', n: 10, entre: ['h1', 'A'], cote: 1, trou: 1, piege: 1 }, { id: 'h2', n: 15, de: 'A', a: -32, trou: 1 }, { id: 'T', n: 20, de: 'h2', a: 28, cible: 1 }],
      tiroir: [10, 20, 10, 15], but: {}, gadget: 'etoile',
      aides: { bloque: 'Tout est coincé ! Trois roues qui se touchent toutes les trois ne peuvent pas tourner : chacune devrait tourner à l’envers de ses deux voisines. Enlève-en une.' },
      bravo: 'Une chaîne de roues tourne ; trois roues en triangle se bloquent.' },
    { genre: 'roues', titre: 'La machine sur mesure', consigne: 'L’hélice doit tourner dans le même sens que le moteur, et 2 fois moins vite. Pose tes roues sur le rail.',
      m: 5, pieces: [{ id: 'M', n: 10, x: 270, y: 240, moteur: 1 }, { id: 'r2', x: 370, y: 240, trou: 1, piege: 1 }, { id: 'r3', n: 20, x: 420, y: 240, trou: 1 },
        { id: 'r4', x: 470, y: 240, trou: 1, piege: 1 }, { id: 'r5', x: 520, y: 240, trou: 1, piege: 1 }, { id: 'r6', x: 570, y: 240, trou: 1, piege: 1 },
        { id: 'r7', n: 20, x: 620, y: 240, trou: 1, cible: 1 }],
      tiroir: [10, 20, 10, 30, 20], but: { sens: 1, rapport: 1 / 2 }, gadget: 'moulinet', compteurs: 1,
      aides: { sens: 'La vitesse est bonne, mais l’hélice tourne à l’envers. Chaque roue inverse le sens : il faut un nombre impair de roues en tout.',
        rapport: { 1: 'L’hélice tourne aussi vite que le moteur. Pour aller 2 fois moins vite, il lui faut 2 fois plus de dents que la roue du moteur.',
          0.3333333: 'L’hélice tourne 3 fois moins vite : c’est trop lent. Il lui faut 2 fois plus de dents que le moteur, pas 3 fois.' } },
      bravo: 'La roue du milieu ne change pas la vitesse, seulement le sens. Ce qui compte : 10 dents au départ, 20 dents à l’arrivée.' }
  ];

  function tangente(A, B, r, cote) {            // centre d'une roue de rayon r qui touche les roues A et B
    var da = A.r + r, db = B.r + r, dx = B.x - A.x, dy = B.y - A.y, d = Math.hypot(dx, dy);
    var a = (da * da - db * db + d * d) / (2 * d), h2 = da * da - a * a;
    if (h2 < 0) throw new Error('pas de place entre ' + A.id + ' et ' + B.id);
    var h = Math.sqrt(h2), ux = dx / d, uy = dy / d;
    return { x: A.x + a * ux - cote * h * uy, y: A.y + a * uy + cote * h * ux };
  }

  // lit un défi : calcule les places, sépare roues fixes et axes libres, retrouve la solution annoncée
  function lire(def) {
    var d = {}, k; for (k in def) d[k] = def[k];
    d.tiroir = def.tiroir.slice();
    if (def.genre === 'roues') {
      var par = {}; d.roues = []; d.trous = []; d.solution = {};
      var pris = {};
      def.pieces.forEach(function (p) {
        var o = { id: p.id, n: p.n || 0, moteur: p.moteur || 0, cible: !!p.cible, piege: !!p.piege };
        o.r = Sim.rayon(o.n, def.m);
        if (p.de) { var q = par[p.de], t = p.a * Math.PI / 180; o.x = q.x + (q.r + o.r) * Math.cos(t); o.y = q.y + (q.r + o.r) * Math.sin(t); }
        else if (p.entre) { var c = tangente(par[p.entre[0]], par[p.entre[1]], o.r, p.cote || 1); o.x = c.x; o.y = c.y; }
        else { o.x = p.x; o.y = p.y; }
        par[o.id] = o;
        if (p.trou) {
          d.trous.push(o);
          if (!o.piege) {
            var i = -1; d.tiroir.forEach(function (n, j) { if (i < 0 && n === o.n && !pris[j]) i = j; });
            if (i < 0) throw new Error(def.titre + ' : pas de roue de ' + o.n + ' dents pour ' + o.id);
            pris[i] = true; d.solution[o.id] = i;
          }
        } else d.roues.push(o);
      });
    } else if (def.genre === 'balance' || def.machine === 'levier') {
      d.trous = def.places.map(function (p) { return { id: 'p' + p, d: p }; });
    } else d.trous = [{ id: 'ici' }];
    return d;
  }

  var api = { '4': D4, '7': D7, lire: lire };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Defis = api;
})(this);
