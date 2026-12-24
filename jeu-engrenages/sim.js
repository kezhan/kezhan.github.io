// L’atelier des engrenages : la mécanique, sans aucun dessin (le jeu et verifier.js s'en servent tous les deux).
//
// Engrenages. Une roue de z dents a un rayon de z × 3 (une « unité » = 30 = le rayon d'une roue de 10 dents).
// Deux roues de la même couche s'engrènent quand la distance de leurs centres vaut la somme de leurs rayons.
// Elles tournent alors en sens contraire, et leurs vitesses sont inverses de leurs nombres de dents :
//   vitesse_b = − vitesse_a × z_a / z_b.   Deux roues collées sur le même axe tournent ensemble.
// On part du moteur et on avance de roue en roue. Si l'on retombe sur une roue déjà calculée avec une autre vitesse
// (trois roues en triangle, par exemple), tout le groupe est bloqué. Les vitesses sont des fractions exactes.
//
// Levier : chaque côté pèse la somme des poids × distances au pivot. Pente : une bille qui roule sans glisser
// arrive en bas avec v² = (10/7) g h, puis ralentit régulièrement sur le sol : elle s'arrête à une distance
// proportionnelle à la hauteur de départ. Palan : avec n brins qui portent la charge, on tire n fois moins fort
// mais n fois plus de corde. Plan incliné : sur une planche de longueur L qui monte d'une hauteur h (chariot à roulettes,
// sans frottement), on pousse avec un effort de poids × h ÷ L, mais sur un chemin L ÷ h fois plus long.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique();
  else racine.Sim = fabrique();
})(this, function () {
  'use strict';
  var U = 30, JEU = 4, MARGE = 14, TAU = Math.PI * 2;

  function rayon(z) { return z * 3; }
  function pgcd(a, b) { a = Math.abs(a); b = Math.abs(b); while (b) { var t = a % b; a = b; b = t; } return a || 1; }
  function frac(n, d) { if (d < 0) { n = -n; d = -d; } var g = pgcd(n, d); return { n: n / g, d: d / g }; }
  function egal(a, b) { return a.n === b.n && a.d === b.d; }
  function dist(a, b) { var dx = a.x - b.x, dy = a.y - b.y; return Math.sqrt(dx * dx + dy * dy); }

  // 'touche' : les dents s'engrènent ; 'chevauche' : les roues se rentrent dedans (interdit) ;
  // 'frole' : trop près pour être net à l'œil (les défis l'évitent) ; '' : rien.
  function contact(a, b) {
    if ((a.c || 0) !== (b.c || 0)) return '';
    var d = dist(a, b), s = rayon(a.z) + rayon(b.z);
    if (Math.abs(d - s) <= JEU) return 'touche';
    if (d < s) return 'chevauche';
    return d < s + MARGE ? 'frole' : '';
  }
  function memeAxe(a, b) {
    if (a.axe != null && a.axe === b.axe) return true;
    return (a.c || 0) !== (b.c || 0) && dist(a, b) < 1;
  }

  // roues : [{ x, y, z, c (couche), axe, moteur (+1 : sens des aiguilles d'une montre, −1 : l'autre sens) }]
  // rend, pour chaque roue : w (fraction, en tours par tour de moteur), v (nombre), sens, phase (angle de départ
  // pour que les dents tombent dans les creux), bloque, lie (reliée à un moteur).
  function engrenages(roues) {
    var n = roues.length, i, j, liens = [], contacts = [], chevauche = [], frole = [], et = [], groupe = [], q;
    for (i = 0; i < n; i++) { liens.push([]); et.push({ w: null, v: 0, sens: 0, phase: 0, bloque: false, lie: false, voulu: 0 }); groupe.push(-1); }
    for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) {
      if (memeAxe(roues[i], roues[j])) { liens[i].push({ j: j, axe: true }); liens[j].push({ j: i, axe: true }); continue; }
      var k = contact(roues[i], roues[j]);
      if (k === 'touche') { liens[i].push({ j: j }); liens[j].push({ j: i }); contacts.push([i, j]); }
      else if (k === 'chevauche') chevauche.push([i, j]);
      else if (k === 'frole') frole.push([i, j]);
    }
    // les groupes de roues qui se tiennent
    var ng = 0;
    for (i = 0; i < n; i++) {
      if (groupe[i] >= 0) continue;
      q = [i]; groupe[i] = ng;
      while (q.length) { var a = q.pop(); liens[a].forEach(function (l) { if (groupe[l.j] < 0) { groupe[l.j] = ng; q.push(l.j); } }); }
      ng++;
    }
    var coince = [], anime = [];
    for (i = 0; i < ng; i++) { coince.push(false); anime.push(false); }
    q = [];
    roues.forEach(function (r, m) { if (r.moteur) { et[m].w = frac(r.moteur > 0 ? 1 : -1, 1); anime[groupe[m]] = true; q.push(m); } });
    while (q.length) {
      i = q.shift();
      liens[i].forEach(function (l) {
        var a = roues[i], b = roues[l.j], w = l.axe ? et[i].w : frac(-et[i].w.n * a.z, et[i].w.d * b.z), e = et[l.j];
        if (e.w) { if (!egal(e.w, w)) coince[groupe[i]] = true; return; }
        e.w = w;
        if (l.axe) e.phase = et[i].phase;
        else {
          var alpha = Math.atan2(b.y - a.y, b.x - a.x);
          e.phase = alpha + Math.PI + (Math.PI - a.z * (et[i].phase - alpha)) / b.z;
        }
        q.push(l.j);
      });
    }
    var bloque = false;
    et.forEach(function (e, m) {
      e.lie = anime[groupe[m]];
      if (!e.w) { e.w = frac(0, 1); return; }
      e.voulu = e.w.n > 0 ? 1 : -1;
      if (coince[groupe[m]]) { e.bloque = true; bloque = true; e.w = frac(0, 1); return; }
      e.v = e.w.n / e.w.d; e.sens = e.v > 0 ? 1 : -1;
    });
    return { roues: et, bloque: bloque, contacts: contacts, chevauche: chevauche, frole: frole };
  }

  // charges : [{ d (distance au pivot, négative à gauche), p (poids) }] ; penche : +1 si le côté droit descend
  function levier(charges) {
    var g = 0, dr = 0;
    charges.forEach(function (c) { if (c.d < 0) g += -c.d * c.p; else dr += c.d * c.p; });
    return { gauche: g, droite: dr, penche: dr > g ? 1 : dr < g ? -1 : 0 };
  }

  // La pente. Longueurs en pixels du dessin, temps en secondes.
  var G = 1100, CRAN = 36, BASE = 180, CASE = 80;
  var FROTTEMENT = (10 / 7) * G * CRAN / (2 * CASE);        // réglé pour qu'un cran de plus fasse une case de plus
  function bille(cran, rugueux) {
    var h = cran * CRAN, pente = Math.sqrt(BASE * BASE + h * h), sin = h / pente;
    var a1 = (5 / 7) * G * sin, t1 = Math.sqrt(2 * pente / a1), v = a1 * t1;
    var a2 = FROTTEMENT * (rugueux ? 2 : 1), d = v * v / (2 * a2);
    return { h: h, longueur: pente, a1: a1, t1: t1, v: v, a2: a2, t2: v / a2, d: d, cases: Math.round(d / CASE * 1000) / 1000 };
  }

  // Le palan : brins = nombre de brins de corde qui portent la charge (1 : une simple poulie fixe)
  function palan(brins, charge) { return { effort: charge / brins, corde: function (h) { return h * brins; } }; }
  // +1 : le contrepoids descend et la charge monte ; 0 : équilibre ; −1 : trop léger
  function monte(brins, charge, contrepoids) { var f = contrepoids * brins; return f > charge ? 1 : f === charge ? 0 : -1; }

  // Le plan incliné : effort pour pousser la charge le long de la planche, et chemin à parcourir pour monter de h
  function plan(charge, hauteur, longueur) { return { effort: charge * hauteur / longueur, base: Math.sqrt(longueur * longueur - hauteur * hauteur), chemin: function (h) { return h * longueur / hauteur; } }; }

  return { U: U, JEU: JEU, TAU: TAU, rayon: rayon, frac: frac, egal: egal, dist: dist, contact: contact, engrenages: engrenages,
    levier: levier, bille: bille, CRAN: CRAN, BASE: BASE, CASE: CASE, palan: palan, monte: monte, plan: plan };
});
