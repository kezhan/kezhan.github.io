// La mécanique de l'atelier, sans aucun dessin : le jeu et verifier.js (node) utilisent exactement les mêmes règles.
//  - engrenages : deux roues dont les dents se touchent tournent en sens inverse ; vitesses inversement proportionnelles
//    au nombre de dents (w2 = -w1 × n1 / n2) ; une boucle où ces règles se contredisent est bloquée.
//  - balançoire et levier : loi des moments (poids × distance au pivot, de chaque côté).
//  - poulies : force = poids ÷ nombre de brins qui portent la charge (poulies et corde idéales).
//  - plan incliné : force = poids × hauteur ÷ longueur de la planche (chariot à roulettes, sans frottement).
(function (racine) {
  'use strict';
  var TOL = 3;                       // tolérance (unités du dessin) pour dire que deux roues s'engrènent
  var EPS = 1e-9;

  function rayon(n, m) { return n * (m || 4); }      // rayon primitif : même « module » pour toutes les roues d'un défi

  // roues : [{id, x, y, n, r, moteur}] ; w > 0 = sens des aiguilles d'une montre (à l'écran)
  function engrenages(roues) {
    var N = roues.length, i, j, voisins = [], contacts = [], chevauche = [];
    for (i = 0; i < N; i++) voisins.push([]);
    for (i = 0; i < N; i++) for (j = i + 1; j < N; j++) {
      var d = Math.hypot(roues[i].x - roues[j].x, roues[i].y - roues[j].y), s = roues[i].r + roues[j].r;
      if (d < s - TOL) chevauche.push([i, j]);
      else if (d <= s + TOL) { voisins[i].push(j); voisins[j].push(i); contacts.push([i, j]); }
    }
    var w = [], parent = [], bloque = [], vu = [], ordre = [];
    for (i = 0; i < N; i++) { w.push(0); parent.push(-1); bloque.push(false); vu.push(false); }
    for (i = 0; i < N; i++) {
      if (vu[i]) continue;
      var groupe = [], file = [i]; vu[i] = true;                // le groupe de roues reliées à i
      while (file.length) { var a = file.shift(); groupe.push(a); voisins[a].forEach(function (b) { if (!vu[b]) { vu[b] = true; file.push(b); } }); }
      var moteurs = groupe.filter(function (a) { return roues[a].moteur; });
      if (!moteurs.length) continue;                            // personne ne l'entraîne : le groupe reste immobile
      var dep = moteurs[0], fixe = {}, conflit = false, o = [dep]; fixe[dep] = true; w[dep] = roues[dep].moteur; file = [dep];
      while (file.length) {
        var p = file.shift();
        voisins[p].forEach(function (q) {
          var attendu = -w[p] * roues[p].n / roues[q].n;
          if (!fixe[q]) { fixe[q] = true; w[q] = attendu; parent[q] = p; o.push(q); file.push(q); }
          else if (Math.abs(w[q] - attendu) > EPS) conflit = true;
        });
      }
      moteurs.forEach(function (a) { if (Math.abs(w[a] - roues[a].moteur) > EPS) conflit = true; });
      if (conflit) groupe.forEach(function (a) { w[a] = 0; bloque[a] = true; });
      ordre = ordre.concat(o);
    }
    return { w: w, parent: parent, bloque: bloque, contacts: contacts, chevauche: chevauche, voisins: voisins, ordre: ordre };
  }

  // les roues présentes : les roues fixes du défi, plus les roues du tiroir posées sur un axe libre
  function assemble(d, pose) {
    var l = d.roues.map(function (r) { return { id: r.id, x: r.x, y: r.y, n: r.n, r: rayon(r.n, d.m), moteur: r.moteur || 0, cible: !!r.cible }; });
    d.trous.forEach(function (t) {
      var k = pose[t.id]; if (k === undefined || k === null) return;
      var n = d.tiroir[k];
      l.push({ id: t.id, x: t.x, y: t.y, n: n, r: rayon(n, d.m), moteur: t.moteur || 0, cible: !!t.cible, piece: k });
    });
    return l;
  }

  function moment(charges) { return charges.reduce(function (s, c) { return s + c.m * c.d; }, 0); }   // d < 0 : à gauche du pivot
  function forceLevier(poids, dCharge, dEffort) { return poids * dCharge / dEffort; }
  function forcePoulie(poids, brins) { return poids / brins; }
  function forcePlan(poids, hauteur, longueur) { return poids * hauteur / longueur; }

  function forceQuIlFaut(d, piece) {
    if (d.machine === 'levier') return forceLevier(d.poids, d.dCharge, piece);          // piece = distance au pivot
    if (d.machine === 'poulie') return forcePoulie(d.poids, piece);                     // piece = nombre de brins porteurs
    return forcePlan(d.poids, d.hauteur, piece);                                        // piece = longueur de la planche
  }

  // Le juge : dit si la pose (axe ou place -> numéro de pièce du tiroir) réussit le défi, et pourquoi sinon.
  function juge(d, pose) {
    var r = { gagne: false };
    if (d.genre === 'roues') {
      var l = assemble(d, pose), s = engrenages(l), c = -1, m = -1;
      l.forEach(function (x, i) { if (x.cible) c = i; if (x.moteur && m < 0) m = i; });
      r.roues = l; r.sim = s; r.cible = c; r.moteur = m;
      r.bloque = s.bloque.some(Boolean);
      r.wc = c >= 0 ? s.w[c] : 0; r.wm = m >= 0 ? l[m].moteur : 0;
      r.tourne = Math.abs(r.wc) > EPS;
      r.sensOk = !d.but.sens || (r.tourne && (r.wc > 0 ? 1 : -1) === d.but.sens);
      r.rapport = r.tourne && r.wm ? Math.abs(r.wc / r.wm) : 0;
      r.rapportOk = !d.but.rapport || Math.abs(r.rapport - d.but.rapport) < 1e-6;
      r.gagne = !d.question && r.tourne && r.sensOk && r.rapportOk && !s.chevauche.length && !r.bloque;
    } else if (d.genre === 'balance') {
      var ch = d.fixes.map(function (f) { return { m: f.m, d: f.d }; }), poses = 0;
      d.trous.forEach(function (t) { var k = pose[t.id]; if (k !== undefined && k !== null) { ch.push({ m: d.tiroir[k].m, d: t.d }); poses++; } });
      r.moment = moment(ch); r.tous = poses === d.tiroir.length; r.poses = poses;
      r.gagne = r.tous && Math.abs(r.moment) < EPS;
    } else {                                   // force : levier, poulie, plan incliné
      var choix = null;
      d.trous.forEach(function (t) { var k = pose[t.id]; if (k !== undefined && k !== null) choix = d.machine === 'levier' ? t.d : d.tiroir[k].v; });
      r.choix = choix; r.force = d.force;
      r.faut = choix === null ? null : forceQuIlFaut(d, choix);
      r.gagne = choix !== null && r.faut < d.force - EPS;
    }
    return r;
  }

  // la bonne réponse d'une question, calculée par la simulation (le fichier des défis ne fait que l'annoncer)
  function reponse(d) {
    var j = juge(d, {}), q = d.question, l = j.roues, s = j.sim;
    if (q.type === 'sens') return j.wc > 0 ? 'horaire' : 'antihoraire';
    if (q.type === 'tours') return q.tours * l[j.moteur].n / l[j.cible].n;
    var best = null, egal = false;
    l.forEach(function (x, i) {
      var v = Math.abs(s.w[i]);
      if (best === null) { best = i; return; }
      var vb = Math.abs(s.w[best]);
      if (Math.abs(v - vb) < EPS) egal = true;
      else if (q.type === 'rapide' ? v > vb : v < vb) { best = i; egal = false; }
    });
    return egal ? null : l[best].id;
  }

  var api = { TOL: TOL, rayon: rayon, engrenages: engrenages, assemble: assemble, moment: moment, forceLevier: forceLevier,
    forcePoulie: forcePoulie, forcePlan: forcePlan, forceQuIlFaut: forceQuIlFaut, juge: juge, reponse: reponse };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Sim = api;
})(this);
