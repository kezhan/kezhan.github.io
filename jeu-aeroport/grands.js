// L'aéroport des petits pilotes, la série difficile : fuseaux horaires, vitesse et durée, carburant, caps, bagages, altitude,
// essais d'ingénieur et correspondances. Huit activités de cinq défis tirés au hasard ; tous les nombres sont calculés ici.
// Une sorte de défi nouvelle, « calcul » : un dessin qui montre les données, et un pavé de chiffres pour répondre.
(function (racine) {
  'use strict';
  var A = racine.Aero, D = racine.Dessins, C = D.C, F = A.FABRIQUE, R = A.REGLES, O = A.outils;
  var fr = A.fr, melange = A.melange, pris = O.pris, entre = O.entre, NB = '\u00a0', MOINS = '\u2212';

  A.ACT[9] = [
    { id: 'fuseaux', nom: "Quelle heure là-bas ?" },
    { id: 'vitesse', nom: 'Distance, vitesse, durée' },
    { id: 'carburant', nom: 'Le plein de carburant' },
    { id: 'cap', nom: 'Le cap et la boussole' },
    { id: 'bagages', nom: 'La pesée des bagages' },
    { id: 'altitude', nom: 'Toujours plus haut' },
    { id: 'essais', nom: 'Le bureau des essais' },
    { id: 'escales', nom: 'Les correspondances' }
  ];
  A.ACT[9].forEach(function (x) { x.nom = fr(x.nom); });

  /* ───────── les nombres bien écrits ───────── */
  function N(x) { var s = String(Math.abs(x)).replace(/\B(?=(\d{3})+(?!\d))/g, NB); return (x < 0 ? MOINS : '') + s; }
  function U(x, u) { return N(x) + NB + u; }
  function H(h) { return h + NB + 'h'; }
  function chez(v) { return v === 'Le Caire' ? 'au Caire' : 'à ' + v; }
  function de(v) { return A.deVille(v); }
  var maj = O.maj;
  function cap3(c) { return ('00' + c).slice(-3) + '°'; }
  function modulo(a, b) { return ((a % b) + b) % b; }
  A.ecritNombre = N;

  /* ───────── la règle : on tape un nombre ───────── */
  R.calcul = {
    debut: function () { return { saisie: '', fini: false }; },
    juge: function (d, S) {
      if (!/\d/.test(S.saisie)) return { ok: false, aide: fr('Tape ta réponse sur le pavé de chiffres, puis touche la coche.') };
      var v = parseInt(S.saisie, 10); if (v === d.rep) return { ok: true };
      return { ok: false, aide: (d.pieges && d.pieges[v]) || d.aide };
    },
    solution: function (d) { return { saisie: String(d.rep), fini: true }; }
  };
  function calcul(image, p, rep, unite, dit, aide, mot, pieges) {
    var d = { type: 'calcul', image: image, p: p, rep: rep, unite: unite, dit: fr(dit), aide: fr(aide), mot: fr(mot) };
    if (rep < 0 || p.signe) d.signe = true;
    if (pieges) { d.pieges = {}; Object.keys(pieges).forEach(function (k) { if (+k !== rep) d.pieges[k] = fr(pieges[k]); }); }
    return d;
  }

  /* ───────── 1. les fuseaux horaires (heures d'hiver, comptées depuis Paris) ───────── */
  A.FUSEAUX = {
    Paris: 0, Londres: -1, Dakar: -1, 'Rio': -4, 'New York': -6, 'Montréal': -6, 'Mexico': -7, 'Los Angeles': -9,
    'Le Caire': 1, 'Nairobi': 2, 'Dubaï': 3, 'Bangkok': 6, 'Pékin': 7, 'Tokyo': 8, 'Sydney': 10
  };
  function ecart(v) { var e = A.FUSEAUX[v]; return e === 0 ? 'heure de Paris' : (e > 0 ? '+' : MOINS) + NB + H(Math.abs(e)); }
  function ville(v, h) { return { nom: v, ecart: ecart(v), h: h }; }
  F.fuseaux = function (r) {
    var t = [], v, w, e, h, x, est = melange(['Dubaï', 'Bangkok', 'Pékin', 'Tokyo'], r), ouest = melange(['Rio', 'New York', 'Mexico', 'Los Angeles'], r), duree;
    v = est.pop(); e = A.FUSEAUX[v]; h = entre(8, 23 - e, r); x = h + e;
    t.push(calcul('fuseaux', { villes: [ville('Paris', h), ville(v, null)] }, x, 'h', "La Terre tourne : il n'est pas la même heure partout ! Il est " + H(h) + ' à Paris. Quelle heure est-il ' + chez(v) + ' ?', maj(chez(v)) + ', les horloges sont en avance de ' + H(e) + " sur Paris : il faut ajouter.", H(h) + ' + ' + H(e) + ' = ' + H(x) + ". À l'est, le Soleil se lève plus tôt : il est déjà plus tard."));
    v = ouest.pop(); e = -A.FUSEAUX[v]; h = entre(e + 6, 23, r); x = h - e;
    t.push(calcul('fuseaux', { villes: [ville(v, null), ville('Paris', h)] }, x, 'h', "Cette fois, on va vers l'ouest. Il est " + H(h) + ' à Paris. Quelle heure est-il ' + chez(v) + ' ?', maj(chez(v)) + ', les horloges sont en retard de ' + H(e) + ' sur Paris : il faut enlever.', H(h) + ' ' + MOINS + ' ' + H(e) + ' = ' + H(x) + ". À l'ouest, le Soleil se lève plus tard : il est encore tôt.", piege(h + e, "Tu as ajouté. À l'ouest, les horloges sont en retard : il faut enlever " + H(e) + '.')));
    v = pris(['Tokyo', 'Sydney', 'Pékin'], r); e = A.FUSEAUX[v]; h = entre(25 - e, 22, r); x = h + e - 24;
    t.push(calcul('fuseaux', { villes: [ville('Paris', h), ville(v, null)] }, x, 'h', 'Il est ' + H(h) + ' à Paris. À ' + v + ", on est déjà demain ! Quelle heure est-il là-bas ?", "Compte d'abord jusqu'à minuit : il reste " + H(24 - h) + '. Puis continue le lendemain.', H(24 - h) + " jusqu'à minuit, et encore " + H(x) + ' : il est ' + H(x) + ', le lendemain.', piege(h + e, "Une journée n'a que 24 heures. Après minuit, on recommence à zéro : enlève 24.")));
    v = pris(['New York', 'Montréal', 'Dubaï', 'Bangkok'], r); e = A.FUSEAUX[v]; duree = { 'New York': 8, 'Montréal': 7, 'Dubaï': 6, 'Bangkok': 11 }[v]; h = e > 0 ? entre(5, 23 - e - duree, r) : entre(9, 15, r); x = h + duree + e;
    t.push(calcul('fuseaux', { villes: [ville('Paris', h), ville(v, null)], trajet: H(duree) + ' de vol' }, x, 'h', "L'avion quitte Paris à " + H(h) + '. Le vol dure ' + H(duree) + '. Quelle heure est-il ' + chez(v) + " quand il se pose ?", "Deux étapes : l'heure de Paris à l'arrivée (" + H(h) + ' + ' + H(duree) + '), puis le décalage de ' + v + '.', "À Paris, il est " + H(h + duree) + ' ; à ' + v + ', ' + H(x) + '.', piege(h + duree, "C'est l'heure de Paris à l'arrivée. Il reste à compter le décalage de " + v + '.')));
    v = pris(['Le Caire', 'Nairobi', 'Dubaï', 'Bangkok'], r); w = pris(['Rio', 'New York', 'Mexico'], r); var ev = A.FUSEAUX[v], ew = A.FUSEAUX[w]; e = ev - ew; h = entre(e + 1, 23, r); x = h - e;
    t.push(calcul('fuseaux', { villes: [ville(w, null), ville('Paris', null), ville(v, h)], demande: 0 }, x, 'h', 'Deux villes, et pas Paris ! Il est ' + H(h) + ' ' + chez(v) + '. Quelle heure est-il ' + chez(w) + ' ?', "Passe par Paris : trouve d'abord l'heure de Paris, puis celle de " + w + '.', "À Paris, il est " + H(h - ev) + ' ; à ' + w + ', ' + H(x) + '. Les deux villes ont ' + H(e) + " d'écart.", piege(h - ev, "C'est l'heure de Paris. Continue vers l'ouest, jusqu'à " + w + '.')));
    return t;
  };
  function piege(v, texte) { var p = {}; p[v] = texte; return p; }

  /* ───────── 2. distance, vitesse, durée ───────── */
  function carte(nom, val, q) { return { nom: fr(nom), val: q ? null : val }; }
  F.vitesse = function (r) {
    var t = [], v, h, d, vent;
    v = pris([600, 700, 800, 900], r); h = entre(3, 6, r); d = v * h;
    t.push(calcul('route', { a: 'Paris', b: 'Dakar', cartes: [carte('Vitesse', U(v, 'km/h')), carte('Durée', H(h)), carte('Distance', '', 1)] }, d, 'km', "L'avion parcourt " + U(v, 'km') + ' en une heure. Il vole pendant ' + H(h) + '. Quelle distance parcourt-il ?', 'Chaque heure, il fait ' + U(v, 'km') + '. En ' + H(h) + ', il en fait ' + h + ' fois plus.', U(v, 'km') + ' × ' + h + ' = ' + U(d, 'km') + '.'));
    v = pris([500, 700, 800, 900], r); h = entre(4, 8, r); d = v * h;
    t.push(calcul('route', { a: 'Paris', b: 'Tokyo', cartes: [carte('Distance', U(d, 'km')), carte('Vitesse', U(v, 'km/h')), carte('Durée', '', 1)] }, h, 'h', 'Il reste ' + U(d, 'km') + ' à parcourir, à ' + U(v, 'km/h') + '. Combien d\'heures de vol reste-t-il ?', 'Cherche combien de fois ' + N(v) + ' il y a dans ' + N(d) + '.', U(d, 'km') + ' ÷ ' + N(v) + ' = ' + h + ' : encore ' + H(h) + ' de vol.'));
    v = pris([450, 550, 650, 750, 850], r); h = entre(3, 6, r); d = v * h;
    t.push(calcul('route', { a: 'Nice', b: 'Oslo', cartes: [carte('Distance', U(d, 'km')), carte('Durée', H(h)), carte('Vitesse', '', 1)] }, v, 'km/h', "L'avion a parcouru " + U(d, 'km') + ' en ' + H(h) + '. Quelle distance parcourt-il en une heure ? C\'est sa vitesse.', 'Partage la distance en ' + h + ' parts égales : une par heure.', U(d, 'km') + ' ÷ ' + h + ' = ' + U(v, 'km/h') + '.'));
    v = pris([600, 660, 720, 780, 840, 900], r); var mn = pris([10, 20, 30, 40], r); h = entre(1, 2, r); d = v * h + v * mn / 60;
    t.push(calcul('route', { a: 'Rome', b: 'Berlin', cartes: [carte('Vitesse', U(v, 'km/h')), carte('Durée', H(h) + NB + mn), carte('Distance', '', 1)] }, d, 'km', "L'avion vole à " + U(v, 'km/h') + ' pendant ' + H(h) + ' et ' + mn + ' minutes. Quelle distance parcourt-il ?', 'En 60 minutes, il fait ' + U(v, 'km') + ', donc en 10 minutes, 6 fois moins : ' + U(v / 6, 'km') + '.', H(h) + ' : ' + U(v * h, 'km') + '. ' + mn + ' minutes : ' + U(v * mn / 60, 'km') + '. En tout, ' + U(d, 'km') + '.', piege(v * h, "Tu as compté les heures entières. Ajoute la distance des " + mn + ' minutes.')));
    v = pris([700, 800, 850], r); vent = pris([50, 100, 150], r); if (v === 850 && vent === 100) vent = 50; h = entre(3, 5, r); var face = r() < 0.5, vs = face ? v - vent : v + vent; d = vs * h;
    t.push(calcul('route', { a: 'Paris', b: 'Montréal', vent: face ? -1 : 1, cartes: [carte("Dans l'air", U(v, 'km/h')), carte('Vent', U(vent, 'km/h')), carte('Durée', H(h)), carte('Distance', '', 1)] }, d, 'km', 'Attention au vent ! ' + (face ? 'Il souffle de face et freine' : "Il souffle dans le dos et pousse") + " l'avion de " + U(vent, 'km/h') + '. Quelle distance parcourt-on en ' + H(h) + ' ?', "Trouve d'abord la vitesse au-dessus du sol : " + N(v) + (face ? ' ' + MOINS + ' ' : ' + ') + N(vent) + '. Puis multiplie par la durée.', N(v) + (face ? ' ' + MOINS + ' ' : ' + ') + N(vent) + ' = ' + U(vs, 'km/h') + ', et ' + N(vs) + ' × ' + h + ' = ' + U(d, 'km') + '.', piege(v * h, 'Tu as oublié le vent : ' + (face ? 'de face, il ralentit' : 'dans le dos, il pousse') + " l'avion.")));
    return t;
  };

  /* ───────── 3. le carburant ───────── */
  F.carburant = function (r) {
    var t = [], c, h, x, res, n, k, tot;
    c = pris([1200, 1500, 2000, 2400, 2500], r); h = entre(3, 5, r); x = c * h;
    t.push(calcul('jauge', { cartes: [carte('Par heure', U(c, 'L')), carte('Durée', H(h)), carte('Il faut', '', 1)] }, x, 'L', "Les moteurs brûlent " + U(c, 'litres') + ' de carburant par heure. Combien de litres faut-il pour ' + H(h) + ' de vol ?', 'Une heure : ' + U(c, 'litres') + '. ' + h + ' heures : ' + h + ' fois plus.', N(c) + ' × ' + h + ' = ' + U(x, 'litres') + '.'));
    n = 4; tot = pris([12000, 16000, 20000, 24000], r); k = pris([1, 3], r); x = tot / n * k;
    t.push(calcul('jauge', { parts: n, niveau: k, cartes: [carte('Réservoir plein', U(tot, 'L')), carte('Il reste', '', 1)] }, x, 'L', 'Le réservoir plein contient ' + U(tot, 'litres') + '. La jauge indique ' + (k === 1 ? 'un quart' : 'trois quarts') + '. Combien de litres reste-t-il ?', "Partage d'abord " + N(tot) + ' en 4 parts égales.', 'Un quart, c\'est ' + U(tot / 4, 'litres') + (k === 3 ? ', et trois quarts, ' + U(x, 'litres') : '') + '.', k === 3 ? piege(tot / 4, "C'est un quart du réservoir. La jauge en indique trois !") : null));
    c = pris([1500, 2000, 2500, 3000], r); h = entre(3, 6, r); res = pris([1000, 2200, 3500], r); x = c * h + res;
    t.push(calcul('jauge', { reserve: true, cartes: [carte('Par heure', U(c, 'L')), carte('Durée', H(h)), carte('Réserve', U(res, 'L')), carte('Il faut', '', 1)] }, x, 'L', "Un avion emporte toujours une réserve, au cas où il devrait attendre ou changer d'aéroport. Combien de litres faut-il en tout ?", "Calcule le carburant du voyage, puis ajoute la réserve de " + U(res, 'litres') + '.', N(c) + ' × ' + h + ' = ' + N(c * h) + ', plus ' + N(res) + ' de réserve : ' + U(x, 'litres') + '.', piege(c * h, "C'est le carburant du voyage. Il manque la réserve !")));
    tot = pris([10000, 20000, 30000, 40000], r); k = pris([2, 3, 4, 6, 7, 8], r); x = tot / 10 * k;
    t.push(calcul('jauge', { parts: 10, niveau: k, pour: k * 10, cartes: [carte('Réservoir plein', U(tot, 'L')), carte('Il reste', '', 1)] }, x, 'L', 'La jauge indique ' + k * 10 + NB + '%. Le réservoir plein contient ' + U(tot, 'litres') + '. Combien de litres reste-t-il ?', '10' + NB + "% d'un réservoir, c'est un dixième : " + U(tot / 10, 'litres') + '.', '10' + NB + '% : ' + U(tot / 10, 'litres') + '. ' + k * 10 + NB + '% : ' + k + ' fois plus, ' + U(x, 'litres') + '.', piege(tot - x, "C'est ce qui manque dans le réservoir. On cherche ce qui reste.")));
    c = pris([1500, 2000, 2500], r); h = entre(2, 5, r); res = pris([1000, 2000, 3000], r); tot = c * h + res;
    t.push(calcul('jauge', { reserve: true, cartes: [carte('Il reste', U(tot, 'L')), carte('Réserve', U(res, 'L')), carte('Par heure', U(c, 'L')), carte('Durée', '', 1)] }, h, 'h', 'Il reste ' + U(tot, 'litres') + ". On garde la réserve sans y toucher. Pendant combien d'heures l'avion peut-il encore voler ?", "Enlève d'abord la réserve : " + N(tot) + ' ' + MOINS + ' ' + N(res) + '. Puis partage par ' + N(c) + '.', N(tot) + ' ' + MOINS + ' ' + N(res) + ' = ' + N(c * h) + ', et ' + N(c * h) + ' ÷ ' + N(c) + ' = ' + h + ' : ' + H(h) + ' de vol.'));
    return t;
  };

  /* ───────── 4. les caps : 0° au nord, on tourne comme les aiguilles d'une montre ───────── */
  F.cap = function (r) {
    var t = [], c, a, x, k, S = [["l'est", 90], ['le sud', 180], ["l'ouest", 270]], M = [['le nord-est', 45, 'le nord', "l'est", 0, 90], ['le sud-est', 135, "l'est", 'le sud', 90, 180], ['le sud-ouest', 225, 'le sud', "l'ouest", 180, 270], ['le nord-ouest', 315, "l'ouest", 'le nord', 270, 360]];
    k = pris(S, r);
    t.push(calcul('boussole', { lettres: true, cartes: [carte('Nord', '0°'), carte('Un tour', '360°'), carte('Cap', '', 1)] }, k[1], '°', "Le cap se compte en degrés, dans le sens des aiguilles d'une montre, à partir du nord. Quel est le cap pour aller vers " + k[0] + ' ?', "Un tour complet fait 360 degrés. Du nord à l'est, c'est un quart de tour : 90 degrés.", 'Vers ' + k[0] + ', cap ' + cap3(k[1]) + '.'));
    k = pris(M, r);
    t.push(calcul('boussole', { lettres: true, cartes: [carte('Nord', '0°'), carte('Est', '90°'), carte('Cap', '', 1)] }, k[1], '°', 'La tour de contrôle demande de voler vers ' + k[0] + '. Quel cap faut-il prendre ?', O.maj(k[0]) + ' est juste au milieu, entre ' + k[2] + ' (' + k[4] + '°) et ' + k[3] + ' (' + k[5] + '°).', 'Au milieu de ' + k[4] + ' et ' + k[5] + ' : cap ' + cap3(k[1]) + '.'));
    c = entre(4, 20, r) * 10; a = entre(3, 12, r) * 10; x = c + a;
    t.push(calcul('boussole', { cap: c, tourne: a, cartes: [carte('Cap', cap3(c)), carte('Virage', a + '° à droite'), carte('Nouveau cap', '', 1)] }, x, '°', "L'avion vole au cap " + c + '°. Il vire de ' + a + '° à droite. Quel est son nouveau cap ?', "À droite, on tourne dans le sens des aiguilles d'une montre : le cap grandit.", c + ' + ' + a + ' = ' + x + ' : cap ' + cap3(x) + '.', piege(c - a, 'Tu as viré à gauche ! À droite, le cap grandit.')));
    c = entre(1, 6, r) * 10; a = c + entre(2, 9, r) * 10; x = c - a + 360;
    t.push(calcul('boussole', { cap: c, tourne: -a, cartes: [carte('Cap', cap3(c)), carte('Virage', a + '° à gauche'), carte('Nouveau cap', '', 1)] }, x, '°', "L'avion vole au cap " + c + '°. Il vire de ' + a + '° à gauche et passe par le nord. Quel est son nouveau cap ?', "Jusqu'au nord, il tourne de " + c + '°. Il reste ' + (a - c) + '° à enlever à 360.', 'Il passe le nord (360°), puis tourne encore de ' + (a - c) + '° : 360 ' + MOINS + ' ' + (a - c) + ' = ' + x + '.', piege(c + a, 'Tu as viré à droite ! À gauche, le cap diminue.')));
    k = entre(1, 17, r); if (k === 9) k = 8; x = k + 18;
    t.push(calcul('piste', { num: ('0' + k).slice(-2), cartes: [carte('Piste ' + ('0' + k).slice(-2), 'cap ' + cap3(k * 10)), carte('Autre bout', '', 1)] }, x, '', 'Le numéro peint sur la piste est son cap, sans le dernier zéro. Un bout porte le ' + ('0' + k).slice(-2) + ". Quel numéro est peint à l'autre bout ?", "À l'autre bout, on roule dans l'autre sens : un demi-tour, 180 degrés de plus. Donc 18 de plus.", 'Cap ' + k * 10 + '° + 180° = ' + x * 10 + '° : piste ' + x + '.', piege(x * 10, "C'est le bon cap ! Pour le numéro de la piste, enlève le dernier zéro.")));
    return t;
  };

  /* ───────── 5. les bagages et l'équilibre ───────── */
  F.bagages = function (r) {
    var t = [], v, s, x, m, n, i;
    v = [entre(12, 23, r), entre(11, 22, r), entre(8, 19, r), entre(13, 21, r)]; s = v[0] + v[1] + v[2] + v[3];
    t.push(calcul('valises', { poids: v.map(function (y) { return U(y, 'kg'); }), cartes: [carte('Masse totale', '', 1)] }, s, 'kg', 'Une famille enregistre ces quatre valises. Quelle est leur masse totale ?', 'Ajoute-les deux par deux : ' + v[0] + ' + ' + v[1] + ', puis ' + v[2] + ' + ' + v[3] + '.', v.join(' + ') + ' = ' + U(s, 'kg') + '.'));
    m = entre(14, 21, r); n = pris([200, 300, 400, 600, 700, 800], r); x = 23000 - m * 1000 - n;
    t.push(calcul('valises', { poids: [m + NB + 'kg' + NB + n + NB + 'g'], cartes: [carte('Au plus', U(23, 'kg')), carte('Encore', '', 1)] }, x, 'g', 'Chaque valise doit peser 23' + NB + 'kg au plus. Celle-ci pèse ' + m + NB + 'kg et ' + n + NB + "g. Combien de grammes peut-on encore ajouter ?", "Un kilogramme, c'est 1" + NB + '000 grammes. De ' + n + ' g à 1' + NB + '000 g, il manque ' + (1000 - n) + ' g.', (1000 - n) + NB + 'g pour arriver à ' + (m + 1) + NB + 'kg' + (22 - m > 0 ? ', puis ' + (22 - m) + NB + 'kg' : '') + ' : ' + U(x, 'g') + '.'));
    n = 4; do { v = [entre(11, 23, r), entre(11, 23, r), entre(11, 23, r), entre(11, 23, r)]; s = v[0] + v[1] + v[2] + v[3]; } while (s % n || v.indexOf(s / n) >= 0);
    t.push(calcul('valises', { poids: v.map(function (y) { return U(y, 'kg'); }), cartes: [carte('En moyenne', '', 1)] }, s / n, 'kg', 'Combien pèsent ces quatre valises en moyenne ? Imagine que toutes pèsent pareil, pour la même masse totale.', "Fais d'abord le total, puis partage en 4 parts égales.", v.join(' + ') + ' = ' + s + ', et ' + s + ' ÷ 4 = ' + U(s / n, 'kg') + '.', piege(s, "C'est la masse totale. Partage-la maintenant entre les quatre valises.")));
    m = pris([30, 40, 45, 60, 70, 80], r); do { i = entre(9, 16, r) * 100; } while (i % m === 0); x = Math.floor(i / m);
    t.push(calcul('soute', { caisse: U(m, 'kg'), cartes: [carte('Une caisse', U(m, 'kg')), carte('Soute, au plus', U(i, 'kg')), carte('Caisses', '', 1)] }, x, 'caisses', 'La soute peut porter ' + U(i, 'kg') + ' au plus. Chaque caisse pèse ' + U(m, 'kg') + '. Combien de caisses peut-on charger ?', 'Cherche le plus grand nombre de caisses sans dépasser ' + U(i, 'kg') + '. Par exemple, 10 caisses pèsent ' + U(m * 10, 'kg') + '.', x + ' × ' + m + ' = ' + U(x * m, 'kg') + '. Une caisse de plus, et on dépasserait !', piege(x + 1, (x + 1) + ' caisses pèseraient ' + U((x + 1) * m, 'kg') + " : c'est trop lourd pour la soute.")));
    var L = pris([[60, 4, 3], [40, 6, 3], [50, 4, 2], [80, 3, 4], [90, 2, 3], [70, 4, 2], [60, 5, 3], [100, 3, 5], [90, 4, 3], [30, 6, 2]], r); x = L[0] * L[1] / L[2];
    t.push(calcul('levier', { m: L[0], a: L[1], b: L[2], cartes: [] }, x, 'kg', "Un avion doit être équilibré, comme une balançoire. À gauche, " + U(L[0], 'kg') + ' à ' + L[1] + ' m du milieu. Quelle masse faut-il à droite, à ' + L[2] + ' m ?', "D'un côté comme de l'autre, la masse multipliée par la distance doit donner le même nombre : " + L[0] + ' × ' + L[1] + ' = ' + N(L[0] * L[1]) + '.', L[0] + ' × ' + L[1] + ' = ' + N(L[0] * L[1]) + ', et ' + N(x) + ' × ' + L[2] + ' = ' + N(L[0] * L[1]) + (L[1] > L[2] ? '. Plus près du milieu, il faut plus lourd.' : '. Plus loin du milieu, il faut moins lourd.'), piege(L[0], 'La même masse ne suffit pas : les distances ne sont pas les mêmes.')));
    return t;
  };

  /* ───────── 6. l'altitude et la température (environ 6 degrés de moins tous les 1 000 mètres) ───────── */
  F.altitude = function (r) {
    var t = [], s, k, x, p, v, regle = 'Quand on monte de ' + U(1000, 'm') + ', il fait environ 6 degrés de moins. ';
    k = entre(2, 3, r); s = entre(k * 6 + 1, 28, r); x = s - 6 * k;
    t.push(calcul('ciel', { signe: true, alt: k, haut: 6, cartes: [carte('Au sol', U(s, '°C')), carte('Altitude', U(k * 1000, 'm')), carte('Dehors', '', 1)] }, x, '°C', regle + 'Il fait ' + U(s, '°C') + ' au sol. Quelle température fait-il à ' + U(k * 1000, 'm') + ' ?', 'On monte de ' + k + ' fois ' + U(1000, 'm') + ' : il faut enlever ' + k + ' fois 6 degrés.', s + ' ' + MOINS + ' ' + 6 * k + ' = ' + x + '. Il fait ' + U(x, '°C') + ' dehors.', piege(s + 6 * k, "En montant, il fait de plus en plus froid : il faut enlever.")));
    k = entre(5, 9, r); s = entre(8, 24, r); x = s - 6 * k;
    t.push(calcul('ciel', { signe: true, alt: k, haut: 10, cartes: [carte('Au sol', U(s, '°C')), carte('Altitude', U(k * 1000, 'm')), carte('Dehors', '', 1)] }, x, '°C', 'On monte encore, à ' + U(k * 1000, 'm') + '. Il fait ' + U(s, '°C') + ' au sol. Quelle température fait-il dehors ? Attention, on passe sous zéro !', 'Il faut enlever ' + k + ' fois 6, soit ' + 6 * k + ' degrés. De ' + s + ' à zéro, on en enlève ' + s + ' ; il en reste ' + (6 * k - s) + ' sous zéro.', s + ' ' + MOINS + ' ' + 6 * k + ' = ' + N(x) + '. Un froid glacial : la cabine est chauffée !', piege(-x, 'Presque : on est sous zéro. Ajoute le signe moins.')));
    k = entre(3, 7, r); s = entre(9, 25, r); x = s - 6 * k;
    t.push(calcul('ciel', { haut: 0, cartes: [carte('Au sol', U(s, '°C')), carte('Dehors', U(x, '°C')), carte('Altitude', '', 1)] }, k * 1000, 'm', "Il fait " + U(s, '°C') + ' au sol, et le thermomètre de l\'avion indique ' + U(x, '°C') + '. Avec 6 degrés de moins tous les ' + U(1000, 'm') + ", à quelle altitude vole-t-il ?", 'De ' + N(s) + ' à ' + N(x) + ', la température baisse de ' + 6 * k + ' degrés. Combien de fois 6 ?', 6 * k + ' ÷ 6 = ' + k + ' : il vole à ' + U(k * 1000, 'm') + '.', piege(k, 'Oui, ' + k + ' fois : mais ' + k + ' fois ' + U(1000, 'm') + ', cela fait combien de mètres ?')));
    p = pris([10, 20, 25, 30, 35, 40], r); x = p * 300;
    t.push(calcul('ciel', { alt: p * 0.3, haut: 14, sans: true, cartes: [carte('1' + NB + '000 pieds', U(300, 'm')), carte('Altimètre', U(p * 1000, 'pieds')), carte('Altitude', '', 1)] }, x, 'm', 'Les pilotes mesurent la hauteur en pieds. ' + U(1000, 'pieds') + ', c\'est environ ' + U(300, 'm') + ". L'altimètre indique " + U(p * 1000, 'pieds') + '. Combien de mètres ?', 'Il y a ' + p + ' fois ' + U(1000, 'pieds') + '. Multiplie donc ' + U(300, 'm') + ' par ' + p + '.', p + ' × 300 = ' + U(x, 'm') + (x >= 10000 ? '. Plus haut que toutes les montagnes !' : '.')));
    v = pris([400, 500, 600], r); k = entre(12, 20, r); s = v * k;
    t.push(calcul('ciel', { alt: s / 1000, haut: 14, sans: true, descend: true, cartes: [carte('Altitude', U(s, 'm')), carte('Descente', U(v, 'm') + ' par min'), carte('Durée', '', 1)] }, k, 'min', "On arrive ! L'avion vole à " + U(s, 'm') + ' et descend de ' + U(v, 'm') + ' par minute. Combien de minutes avant de toucher la piste ?', 'En 10 minutes, il descend de ' + U(v * 10, 'm') + '. Combien reste-t-il ensuite ?', U(s, 'm') + ' ÷ ' + v + ' = ' + k + ' : ' + k + ' minutes de descente.'));
    return t;
  };

  /* ───────── 7. le bureau des essais : les machines de l'aéroport, réglées au plus juste ───────── */
  F.essais = function (r) {
    var t = [], v = pris([5, 6, 7], r), tous = [], m, z, c, T, taille;
    [10, 15].forEach(function (a) { ['plate', 'bombee'].forEach(function (f) { tous.push(A.portance(v, a, f)); }); }); tous.sort(function (a, b) { return b - a; });
    t.push({ type: 'aile', v: v, angle: 0, forme: 'plate', libre: { v: false, angle: true, forme: true }, poids: Math.floor((tous[0] + tous[1]) / 2), but: 'porte', dit: fr("Un seul réglage soulève cette charge ! Le vent est bloqué. Trouve la bonne forme et la bonne inclinaison de l'aile."), mot: fr("Aile bombée, inclinée à 15 degrés : la portance est la plus grande. Un peu plus, et l'aile décroche.") });
    var d = { type: 'forces', W: entre(4, 7, r), D: entre(4, 7, r), but: { v: '>', h: '>' }, dit: fr("Décollage ! L'avion doit monter et accélérer en même temps. Règle la portance et la poussée."), mot: fr("Portance plus grande que le poids, poussée plus grande que la traînée : l'avion s'envole.") };
    d.L0 = entre(1, d.W - 1, r); d.T0 = entre(1, d.D - 1, r); t.push(d);
    m = pris(['fleche', 'planeur'], r); var vols = melange(A.tousVols(m).filter(function (k) { return k.dist >= 6; }), r);
    for (var i = 0; i < vols.length && !z; i++) { var a = Math.floor(vols[i].dist * 2) / 2, n = A.tousVols(m).filter(function (k) { return k.dist >= a && k.dist <= a + 0.5; }).length, d0 = A.vol(m, 60, 1).dist; if (n >= 2 && n <= 5 && !(d0 >= a && d0 <= a + 0.5)) z = [a, a + 0.5]; }
    if (!z) throw new Error('essais : pas de zone');
    t.push({ type: 'lancer', modele: m, zone: z, angle0: 60, force0: 1, dit: fr("Grande précision : la zone verte mesure 50 centimètres. Ne change qu'un réglage à la fois."), mot: fr("Changer un seul réglage à la fois : c'est la méthode des ingénieurs.") });
    c = pris([2, 3], r); taille = pris(c === 2 ? [3, 4] : [3, 4, 5], r); T = A.tempsChute(c, taille); var bas = Math.round((T - 0.25) * 10) / 10;
    t.push({ type: 'para', mode: 'regle', c: c, t0: taille === 3 ? 6 : 1, charge: 'caisse', but: { tmin: bas, tmax: Math.round((bas + 0.5) * 10) / 10 }, casse: '', dit: fr('Cette caisse pèse ' + (c === 2 ? 'deux' : 'trois') + " fois plus lourd que l'œuf. Sa descente doit durer entre " + A.nombre(bas, 1) + ' et ' + A.nombre(bas + 0.5, 1) + ' secondes. Règle la toile.'), mot: fr("Ni trop vite, ni trop lentement : la caisse arrive pile à l'heure.") });
    var g = r() < 0.5;
    t.push({ type: 'ballon', x0: g ? 80 : 20, soupape: true, savant: true, vents: [{ de: 130, a: 220, v: g ? 5 : -5 }, { de: 220, a: 999, v: g ? -9 : 9 }], etapes: [{ x: g ? [40, 62] : [38, 60], y: [300, 430], tenir: 0.3 }, { poser: true, vmax: 14, x: g ? [8, 28] : [72, 92] }], dit: fr("Dernier essai : traverse l'étoile tout en haut, puis pose-toi en douceur sur la cible. Le vent change selon la hauteur."), mot: fr("Quel pilote d'essai ! Tu lis le vent et tu freines au bon moment.") });
    return t;
  };

  /* ───────── 8. les correspondances ───────── */
  function duree(m) { var h = Math.floor(m / 60), mn = m % 60; return h ? H(h) + (mn ? NB + ('0' + mn).slice(-2) : '') : mn + NB + 'min'; }
  A.duree = duree;
  function choix(vals, bon, ecrit) { var o = vals.filter(function (x, i) { return vals.indexOf(x) === i; }).sort(function (a, b) { return a - b; }); return { options: o.map(ecrit), rep: o.indexOf(bon) }; }
  F.escales = function (r) {
    var t = [], v, k, x, m, q, i, ok;
    function met(d, q) { if (q) { d.options = q.options; d.rep = q.rep; d.mode = 'options'; } else d.mode = 'ligne'; t.push(d); }
    // 1. attendre plus d'une heure
    v = O.tableau(r, 5); k = entre(2, 4, r); x = pris([75, 85, 95, 105, 110], r); m = v[k].h - x;
    met({ verif: ['attend', k], vols: v, heure: m, dit: "L'horloge indique " + A.heure(m) + ". Combien de temps faut-il attendre l'avion " + de(v[k].ville) + ' ?', aide: 'Va d\'abord de ' + A.heure(m) + ' à ' + (Math.floor(m / 60) + 1) + ' h pile, puis continue jusqu\'à ' + A.heure(v[k].h) + '.', mot: 'De ' + A.heure(m) + ' à ' + A.heure(v[k].h) + ' : ' + duree(x) + '.' }, choix([x, x + 20, x - 20], x, duree));
    // 2. la correspondance : 45 minutes pour changer d'avion
    do { v = O.tableau(r, 5); k = entre(2, 3, r); m = v[k].h - pris([45, 50, 55], r); ok = v[k - 1].h - m < 45 && v[k - 1].h > m; } while (!ok);
    met({ verif: ['change', k], vols: v, heure: m, rep: k, dit: 'Tu atterris à ' + A.heure(m) + ". Il faut 45 minutes pour changer d'avion. Quel est le premier avion que tu peux prendre ? Touche sa ligne.", aide: A.heure(m) + ' plus 45 minutes, cela fait ' + A.heure(m + 45) + '. Cherche le premier départ à partir de cette heure.', mot: 'Tu es prêt à ' + A.heure(m + 45) + " : l'avion " + de(v[k].ville) + ' part à ' + A.heure(v[k].h) + '.' });
    // 3. l'heure d'arrivée, avec un retard
    v = O.tableau(r, 5); k = entre(1, 3, r); v[k].retard = pris([15, 25, 35, 40], r); var dur = pris([95, 110, 135, 160, 170], r); x = v[k].h + v[k].retard + dur;
    met({ verif: ['arrive', k], duree: dur, vols: v, dit: "L'avion " + de(v[k].ville) + ' part en retard, puis vole ' + duree(dur) + ". Quelle heure sera-t-il ici quand il arrivera ?", aide: 'Commence par le vrai départ : ' + A.heure(v[k].h) + ' plus ' + v[k].retard + ' minutes, cela fait ' + A.heure(v[k].h + v[k].retard) + '.', mot: 'Départ à ' + A.heure(v[k].h + v[k].retard) + ', arrivée à ' + A.heure(x) + '.' }, choix([x, x - v[k].retard, x + 20], x, A.heure));
    // 4. à quelle heure partir de la maison ?
    v = O.tableau(r, 5); k = entre(2, 4, r); q = pris([25, 35, 40, 50], r); x = v[k].h - 120 - q; v.forEach(function (y) { y.h += 120; }); x += 120;
    met({ verif: ['maison', k], trajet: q, vols: v, dit: "Pour l'avion " + de(v[k].ville) + ", il faut être à l'aéroport 2 heures avant le départ. Le trajet dure " + q + ' minutes. À quelle heure quitter la maison ?', aide: "Deux heures avant, il faut être à l'aéroport à " + A.heure(v[k].h - 120) + '. Enlève ensuite les ' + q + ' minutes de trajet.', mot: "À l'aéroport à " + A.heure(v[k].h - 120) + ', donc départ à ' + A.heure(x) + '.' }, choix([x, v[k].h - 120, x + 60], x, A.heure));
    // 5. l'ordre des vrais départs
    do { v = O.tableau(r, 5); i = melange([0, 1, 2, 3, 4], r); v[i[0]].retard = pris([20, 25, 30, 45], r); v[i[1]].retard = pris([35, 40, 50, 55], r); v[i[2]].retard = pris([5, 10, 15], r); q = v.map(A.vraiDepart); var tri = q.slice().sort(function (a, b) { return a - b; }); k = q.indexOf(tri[2]); ok = tri.every(function (y, j) { return !j || y > tri[j - 1]; }) && k !== 2; } while (!ok);
    met({ verif: ['troisieme', k], vols: v, rep: k, dit: 'Trois avions sont en retard : tout est mélangé ! En comptant les retards, quel avion décollera le troisième ? Touche sa ligne.', aide: "Calcule le vrai départ de chaque avion en retard, puis range les cinq avions dans l'ordre.", mot: "L'avion " + de(v[k].ville) + ' décollera le troisième, à ' + A.heure(A.vraiDepart(v[k])) + '.' });
    return t.map(function (d) { d.type = 'tableau'; d.dit = fr(d.dit); d.aide = fr(d.aide); d.mot = fr(d.mot); if (d.options) d.options = d.options.map(fr); return d; });
  };

  /* ───────── les vignettes ───────── */
  function vig(dedans, bas) { return '<rect x="2" y="2" width="96" height="96" rx="18" fill="' + (bas || C.ciel) + '"/>' + dedans; }
  function g(x, y, e, dedans, coul, rot) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + e + ')' + (rot ? ' rotate(' + rot + ' 50 50)' : '') + '"' + (coul ? ' style="color:' + coul + '"' : '') + '>' + dedans + '</g>'; }
  var trait = 'fill="none" stroke-linecap="round" stroke-linejoin="round"';
  D.act.fuseaux = vig('<circle cx="50" cy="50" r="32" fill="' + C.eau + '"/><path d="M34 26c10-4 16 2 12 10s-14 6-16 14s-8 2-10-4M56 40c8-6 20-4 22 6s-8 8-8 18s-12 8-12-2s-10-14-2-22z" fill="' + C.herbe + '"/><circle cx="72" cy="72" r="19" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/><path d="M72 61v11h8" stroke="' + C.rouge + '" stroke-width="4" ' + trait + '/>');
  D.act.vitesse = vig('<path d="M12 78q38-52 76-10" stroke="#fff" stroke-width="4" stroke-dasharray="7 7" ' + trait + '/><circle cx="12" cy="78" r="6" fill="' + C.rouge + '"/><circle cx="88" cy="70" r="6" fill="' + C.vert2 + '"/>' + g(26, 12, 0.5, D.o.avion));
  D.act.carburant = vig('<rect x="22" y="18" width="38" height="66" rx="8" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/><path d="M24 52h34v24q0 6-6 6H30q-6 0-6-6z" fill="' + C.orange + '"/><path d="M60 40h8q6 0 6 6v20q0 6 5 6t5-6V38l-10-10" stroke="' + C.encre + '" stroke-width="5" ' + trait + '/>');
  D.act.cap = vig('<circle cx="50" cy="50" r="38" fill="#fff" stroke="' + C.bleu2 + '" stroke-width="4"/><path d="M50 18l10 32H40z" fill="' + C.rouge + '"/><path d="M50 82l10-32H40z" fill="' + C.gris2 + '"/><path d="M14 50h6M80 50h6" stroke="' + C.encre + '" stroke-width="4" ' + trait + '/>');
  D.act.bagages = vig(g(8, 8, 0.42, D.o.valise, C.rouge) + g(48, 14, 0.36, D.o.valise, C.bleu) + '<path d="M12 54h76v8H12z" fill="' + C.gris2 + '"/><path d="M28 62h44l8 28H20z" fill="#fff" stroke="' + C.gris2 + '" stroke-width="3"/><path d="M50 84l8-12" stroke="' + C.rouge + '" stroke-width="4" ' + trait + '/><path d="M32 80q18-18 36 0" stroke="' + C.encre + '" stroke-width="3" ' + trait + '/>');
  D.act.altitude = vig('<path d="M2 82l26-34l16 20l14-16l40 30v0q0 16-18 16H20Q2 98 2 82z" fill="' + C.gris2 + '"/><path d="M28 48l8 10l-8 4l-7-5z" fill="#fff"/>' + g(28, 6, 0.44, D.o.avion) + '<path d="M86 60V20m-7 9l7-10l7 10" stroke="' + C.rouge + '" stroke-width="5" ' + trait + '/>');
  D.act.essais = vig('<path d="M16 60c10-22 40-26 68-6c-24 2-44 6-68 6z" fill="#fff" stroke="' + C.gris2 + '" stroke-width="3" stroke-linejoin="round"/>' + D.fleche(50, 40, 50, 12, C.vert2, 6) + '<path d="M26 80h48" stroke="' + C.encre + '" stroke-width="5" ' + trait + '/><circle cx="58" cy="80" r="8" fill="' + C.jaune + '" stroke="' + C.encre + '" stroke-width="3"/>');
  D.act.escales = vig('<rect x="12" y="16" width="76" height="44" rx="7" fill="' + C.encre + '"/><g stroke-width="5" stroke-linecap="round"><path d="M20 28h12M20 40h12M20 52h12" stroke="' + C.jaune + '"/><path d="M40 28h26M40 40h38M40 52h20" stroke="#fff"/></g>' + g(6, 58, 0.36, D.o.avion) + '<path d="M44 80h22m-7-8l8 8l-8 8" stroke="' + C.rouge + '" stroke-width="5" ' + trait + '/>' + g(66, 62, 0.28, D.o.avion));

  /* ───────── la scène : un dessin de 460 sur 270, agrandi comme il faut ───────── */
  var LV = 460, HV = 270;
  function n1(x) { return Math.round(x * 10) / 10; }
  function esc(s) { return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  function tx(x, y, s, t, coul, ancre, halo) { return '<text x="' + n1(x) + '" y="' + n1(y) + '" font-size="' + n1(t) + '" text-anchor="' + (ancre || 'middle') + '" fill="' + (coul || C.encre) + '" font-weight="800"' + (halo ? ' stroke="#fff" stroke-width="4" paint-order="stroke" stroke-linejoin="round"' : '') + '>' + esc(s) + '</text>'; }
  function im(nom, x, y, t, coul, rot) { return '<g transform="translate(' + n1(x) + ' ' + n1(y) + ')' + (rot ? ' rotate(' + n1(rot) + ')' : '') + ' scale(' + n1(t) / 100 + ') translate(-50 -50)"' + (coul ? ' style="color:' + coul + '"' : '') + '>' + D.o[nom] + '</g>'; }
  function reponse(d) { return (d.rep < 0 ? MOINS : '') + N(Math.abs(d.rep)) + (d.unite ? (d.unite === '°' ? '' : NB) + d.unite : ''); }
  function etiquette(x, y, w, h, c, S, d) {            // une étiquette : son nom, puis sa valeur ou « ? »
    var q = c.val == null, v = q ? (S.fini ? reponse(d) : '?') : c.val;
    return '<rect x="' + n1(x) + '" y="' + n1(y) + '" width="' + n1(w) + '" height="' + n1(h) + '" rx="12" fill="' + (q ? '#fff3c4' : '#fff') + '" stroke="' + (q ? C.jaune2 : C.bleu2) + '" stroke-width="' + (q ? 3.5 : 2) + '"/>' +
      tx(x + w / 2, y + h * 0.36, c.nom, 14.5, C.bleu2) + tx(x + w / 2, y + h * 0.82, v, Math.min(h * 0.46, w / Math.max(4, v.length) * 1.55), q ? C.rouge2 : C.encre);
  }
  function colonne(x, w, S, d) { var c = d.p.cartes, h = Math.min(62, (HV - 16 - (c.length - 1) * 7) / c.length), y = (HV - c.length * h - (c.length - 1) * 7) / 2; return c.map(function (k, i) { return etiquette(x, y + i * (h + 7), w, h, k, S, d); }).join(''); }
  function horloge(x, y, R0, h) {
    var s = '<circle cx="' + x + '" cy="' + y + '" r="' + R0 + '" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/>', i, a;
    for (i = 0; i < 12; i++) { a = i * Math.PI / 6; s += '<path d="M' + n1(x + Math.sin(a) * (R0 - 5)) + ' ' + n1(y - Math.cos(a) * (R0 - 5)) + 'L' + n1(x + Math.sin(a) * (R0 - (i % 3 ? 9 : 13))) + ' ' + n1(y - Math.cos(a) * (R0 - (i % 3 ? 9 : 13))) + '" stroke="' + C.encre + '" stroke-width="2.500"/>'; }
    if (h == null) return s + tx(x, y + 13, '?', 38, C.rouge2);
    a = (h % 12) * Math.PI / 6;
    return s + '<path d="M' + x + ' ' + y + 'L' + n1(x + Math.sin(a) * R0 * 0.5) + ' ' + n1(y - Math.cos(a) * R0 * 0.5) + '" stroke="' + C.rouge + '" stroke-width="6" stroke-linecap="round"/><path d="M' + x + ' ' + y + 'V' + n1(y - R0 * 0.7) + '" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/><circle cx="' + x + '" cy="' + y + '" r="4.500" fill="' + C.encre + '"/>';
  }
  var VUE = {};
  VUE.fuseaux = function (S, d) {
    var p = d.p, nb = p.villes.length, w = nb === 2 ? 180 : 142, e = (LV - nb * w) / (nb + 1), s = '', q = p.demande != null ? p.demande : p.villes.map(function (v) { return v.h; }).indexOf(null);
    p.villes.forEach(function (v, i) {
      var x = e + i * (w + e), h = i === q && S.fini ? d.rep : v.h, cx = x + w / 2, su = h != null && h >= 7 && h < 20, c = h == null ? '#fff' : su ? '#fff6d8' : '#dfe3f7';
      s += '<rect x="' + n1(x) + '" y="8" width="' + w + '" height="254" rx="18" fill="' + c + '" stroke="' + (i === q ? C.jaune2 : C.bleu2) + '" stroke-width="' + (i === q ? 4 : 2) + '"/>' + tx(cx, 36, v.nom, 21, C.encre) + horloge(cx, 104, 52, h) +
        (h != null ? tx(cx, 189, H(h), 26, i === q ? C.rouge2 : C.encre) : tx(cx, 189, i === q ? '? h' : '…', 26, C.rouge2)) +
        (h != null ? (su ? im('soleil', x + w - 24, 178, 30) : '<path transform="translate(' + n1(x + w - 32) + ' 164)" d="M12 0a13 13 0 1 0 12 19A11 11 0 0 1 12 0z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '"/>') : '') +
        '<rect x="' + n1(x + 8) + '" y="208" width="' + (w - 16) + '" height="38" rx="19" fill="' + C.bleu2 + '"/>' + tx(cx, 233, v.ecart, 17, '#fff');
    });
    if (p.trajet) s += '<rect x="' + (LV / 2 - 62) + '" y="126" width="124" height="34" rx="17" fill="' + C.rouge + '"/>' + tx(LV / 2, 149, p.trajet, 17, '#fff') + D.fleche(LV / 2 - 44, 112, LV / 2 + 48, 112, C.rouge, 7);
    return s;
  };
  VUE.route = function (S, d) {
    var p = d.p, nb = p.cartes.length, w = (LV - 12 - (nb - 1) * 8) / nb, s = '<path d="M42 162Q230 -34 418 162" fill="none" stroke="#fff" stroke-width="5" stroke-dasharray="11 10" stroke-linecap="round"/>', k = S.fini ? 0.86 : 0.5, x = 42 + 376 * k, y = 162 * (1 - k) * (1 - k) - 34 * 2 * k * (1 - k) + 162 * k * k;
    [[42, p.a, C.rouge, 'start', 12], [418, p.b, C.vert2, 'end', 448]].forEach(function (v) { s += '<circle cx="' + v[0] + '" cy="162" r="9" fill="' + v[2] + '" stroke="#fff" stroke-width="3"/>' + tx(v[4], 143, v[1], 18, C.encre, v[3], true); });
    if (p.vent) for (var i = 0; i < 3; i++) { var vx = 150 + i * 80, vy = 108 + (i % 2) * 24; s += p.vent > 0 ? D.fleche(vx - 24, vy, vx + 26, vy, C.bleu2, 5) : D.fleche(vx + 24, vy, vx - 26, vy, C.bleu2, 5); }
    s += im('avion', x, y, 92, null, S.fini ? 24 : 0);
    return s + p.cartes.map(function (c, i) { return etiquette(6 + i * (w + 8), 192, w, 70, c, S, d); }).join('');
  };
  VUE.jauge = function (S, d) {
    var p = d.p, y0 = 24, h = 222, plein = p.parts ? p.niveau / p.parts : p.reserve ? 0.7 : 0.55, yy = y0 + h * (1 - plein), s = '', i;
    s += '<rect x="34" y="' + y0 + '" width="150" height="' + h + '" rx="22" fill="#fff"/><path d="M34 ' + n1(yy) + 'q37 -9 75 0t75 0V' + (y0 + h - 22) + 'q0 22 -22 22H56q-22 0 -22 -22z" fill="' + C.orange + '"/>';
    if (p.reserve) s += '<path d="M34 ' + (y0 + h - 52) + 'h150v30q0 22 -22 22H56q-22 0 -22 -22z" fill="' + C.rouge + '"/>' + tx(109, y0 + h - 20, 'réserve', 17, '#fff');
    s += '<rect x="34" y="' + y0 + '" width="150" height="' + h + '" rx="22" fill="none" stroke="' + C.encre + '" stroke-width="5"/><rect x="88" y="10" width="42" height="15" rx="4" fill="' + C.encre + '"/>';
    if (p.parts) for (i = 1; i < p.parts; i++) s += '<path d="M' + (p.parts === 4 ? 128 : 150) + ' ' + n1(y0 + h * i / p.parts) + 'H182" stroke="' + C.encre + '" stroke-width="3"/>';
    if (p.parts) s += '<path d="M190 ' + n1(yy) + 'l18 -11v22z" fill="' + C.rouge + '"/>' + (p.pour ? tx(92, Math.max(74, Math.min(220, yy + 32)), p.pour + NB + '%', 24, C.encre, 'middle', true) : '');
    return s + colonne(228, 222, S, d);
  };
  VUE.boussole = function (S, d) {
    var p = d.p, cx = 134, cy = 135, R0 = 112, s = '<circle cx="' + cx + '" cy="' + cy + '" r="' + (R0 + 14) + '" fill="' + C.bleu2 + '"/><circle cx="' + cx + '" cy="' + cy + '" r="' + R0 + '" fill="#fff"/>', i, a, c = p.cap != null ? p.cap : null;
    function P(deg, r) { var z = deg * Math.PI / 180; return [n1(cx + Math.sin(z) * r), n1(cy - Math.cos(z) * r)]; }
    for (i = 0; i < 360; i += 10) { a = P(i, R0 - 2); var b = P(i, R0 - (i % 90 ? i % 30 ? 8 : 13 : 17)); s += '<path d="M' + a + 'L' + b + '" stroke="' + C.encre + '" stroke-width="' + (i % 30 ? 1.5 : 3) + '"/>'; }
    [['N', 0], ['E', 90], ['S', 180], ['O', 270]].forEach(function (k) { var q = P(k[1], R0 - 31); s += tx(q[0], q[1] + 8, k[0], 23, k[0] === 'N' ? C.rouge2 : C.encre); });
    if (S.fini && p.tourne == null) c = d.rep;
    if (p.tourne) {
      var fin = p.cap + p.tourne, m = P(p.cap, 62), z = P(fin, 62), sens = p.tourne > 0 ? 1 : 0, bout = P(fin - (sens ? 14 : -14), 62);
      if (S.fini) { s += '<path d="M' + m + 'A62 62 0 ' + (Math.abs(p.tourne) > 180 ? 1 : 0) + ' ' + sens + ' ' + bout + '" fill="none" stroke="' + C.orange + '" stroke-width="6"/>' + D.fleche(bout[0], bout[1], z[0], z[1], C.orange, 6); c = modulo(fin, 360); }
      else { bout = P(p.cap + (sens ? 34 : -34), 62); z = P(p.cap + (sens ? 48 : -48), 62); s += '<path d="M' + m + 'A62 62 0 0 ' + sens + ' ' + bout + '" fill="none" stroke="' + C.orange + '" stroke-width="6"/>' + D.fleche(bout[0], bout[1], z[0], z[1], C.orange, 6); }
    }
    if (c != null) { a = P(c, 46); var e = P(c, R0 - 20); s += '<path d="M' + a + 'L' + e + '" stroke="' + C.rouge + '" stroke-width="4" stroke-dasharray="7 6"/>'; }
    s += c != null ? im('avionHaut', cx, cy, 84, C.rouge, c - 90) : '<circle cx="' + cx + '" cy="' + cy + '" r="30" fill="' + C.ciel + '"/>' + tx(cx, cy + 13, '?', 38, C.rouge2);
    return s + colonne(280, 172, S, d);
  };
  VUE.piste = function (S, d) {
    function num(x, rot, t, c) { return '<g transform="translate(' + x + ' 88) rotate(' + rot + ')">' + tx(0, 16, t, 46, c) + '</g>'; }
    var s = '<rect x="6" y="30" width="448" height="116" rx="8" fill="' + C.piste + '"/><path d="M130 88h200" stroke="#fff" stroke-width="6" stroke-dasharray="28 18"/>', i;
    for (i = 0; i < 6; i++) s += '<path d="M18 ' + (43 + i * 18) + 'h30M412 ' + (43 + i * 18) + 'h30" stroke="#fff" stroke-width="8"/>';
    s += num(86, 90, d.p.num, '#fff') + num(374, -90, S.fini ? String(d.rep) : '?', C.jaune) + im('avionHaut', S.fini ? 250 : 180, 88, 74, C.rouge, 0);
    return s + d.p.cartes.map(function (c, i) { return etiquette(20 + i * 216, 172, 204, 80, c, S, d); }).join('');
  };
  var COUL = [C.rouge, C.bleu, C.vert, C.orange];
  VUE.valises = function (S, d) {
    var p = d.p, nb = p.poids.length, t = nb === 1 ? 150 : 98, s = '', nbC = p.cartes.length, w = nbC === 1 ? 240 : 200;
    s += '<rect x="6" y="158" width="448" height="18" rx="9" fill="' + C.piste + '"/>';
    p.poids.forEach(function (x, i) { var cx = LV * (i + 0.5) / nb, wl = nb === 1 ? 160 : 78; s += im('valise', cx, 160 - t / 2, t, COUL[i]) + '<rect x="' + n1(cx - wl / 2) + '" y="' + n1(160 - t * 0.56) + '" width="' + wl + '" height="34" rx="10" fill="#fff" stroke="' + C.encre + '" stroke-width="2"/>' + tx(cx, 160 - t * 0.56 + 24, x, 20, C.encre); });
    return s + p.cartes.map(function (c, i) { return etiquette((LV - nbC * w - (nbC - 1) * 16) / 2 + i * (w + 16), 188, w, 76, c, S, d); }).join('');
  };
  VUE.soute = function (S, d) {
    var s = '<path d="M20 168V70q0 -48 60 -48h110q60 0 60 48v98q0 60 -60 60H80q-60 0 -60 -60z" fill="#fff" stroke="' + C.bleu2 + '" stroke-width="6"/><path d="M24 178h222" stroke="' + C.gris2 + '" stroke-width="6"/>', i;
    for (i = 0; i < 6; i++) s += im('caisse', 76 + (i % 3) * 58, 150 - Math.floor(i / 3) * 56, 56);
    return s + tx(135, 208, 'la soute', 18, C.bleu2) + colonne(272, 180, S, d);
  };
  VUE.levier = function (S, d) {
    var p = d.p, u = 34, cx = 230, y = 150, pen = S.fini ? 0 : -7, i, s = '<path d="M' + cx + ' ' + (y + 6) + 'l-32 66h64z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="4" stroke-linejoin="round"/><path d="M0 ' + (y + 74) + 'H460" stroke="' + C.herbe2 + '" stroke-width="5"/>';
    var b = '<rect x="' + (cx - 215) + '" y="' + (y - 7) + '" width="430" height="14" rx="7" fill="' + C.brun + '"/>';
    for (i = -6; i <= 6; i++) if (i) b += '<circle cx="' + (cx + i * u) + '" cy="' + y + '" r="3.500" fill="#fff"/>';
    b += im('caisse', cx - p.a * u, y - 7 - 36, 74) + im('caisse', cx + p.b * u, y - 7 - 36, 74);
    [[-p.a, U(p.m, 'kg'), C.encre], [p.b, S.fini ? reponse(d) : '? kg', C.rouge2]].forEach(function (k) { b += '<rect x="' + n1(cx + k[0] * u - 42) + '" y="' + (y - 116) + '" width="84" height="32" rx="10" fill="#fff" stroke="' + k[2] + '" stroke-width="2.500"/>' + tx(cx + k[0] * u, y - 93, k[1], 20, k[2]); });
    s += '<g transform="rotate(' + pen + ' ' + cx + ' ' + y + ')">' + b + '</g>';
    [[-p.a, p.a], [p.b, p.b]].forEach(function (k) { var x = cx + k[0] * u, m = (x + cx) / 2, dec = k[0] < 0 ? -58 : 58; s += '<path d="M' + n1(x) + ' ' + (y + 88) + 'H' + cx + '" stroke="' + C.bleu2 + '" stroke-width="4"/><path d="M' + n1(x) + ' ' + (y + 81) + 'v14M' + cx + ' ' + (y + 81) + 'v14" stroke="' + C.bleu2 + '" stroke-width="4"/>' + tx(Math.abs(m - cx) < 20 ? cx + dec : m, y + 108, U(k[1], 'm'), 19, C.bleu2, 'middle', true); });
    return s;
  };
  VUE.ciel = function (S, d) {
    var p = d.p, y0 = 236, H0 = 196, s = '', i, k = p.haut && p.alt != null ? p.alt / p.haut : S.fini ? 0.72 : 0.55, y = y0 - H0 * k, pas = p.haut > 8 ? 2 : 1;
    s += '<path d="M0 ' + (y0 + 4) + 'l54 -74l34 44l30 -30l72 60z" fill="' + C.gris2 + '" opacity=".55"/><path d="M0 ' + (y0 + 4) + 'H262" stroke="' + C.herbe2 + '" stroke-width="8"/>' + '<path d="M66 ' + y0 + 'V26" stroke="' + C.encre + '" stroke-width="3"/><path d="M60 34l6 -10l6 10" fill="none" stroke="' + C.encre + '" stroke-width="3"/>';
    if (p.haut && !p.sans) for (i = 0; i < p.haut; i += pas) s += '<path d="M60 ' + n1(y0 - H0 * i / p.haut) + 'h12" stroke="' + C.encre + '" stroke-width="3"/>' + tx(55, y0 - H0 * i / p.haut + 5, i ? N(i * 1000) : '0', 14.5, C.encre, 'end', true);
    s += tx(66, 18, 'altitude', 14.5, C.encre, 'middle', true) + '<path d="M66 ' + n1(y) + 'H128" stroke="' + C.rouge + '" stroke-width="3" stroke-dasharray="6 6"/>';
    if (p.descend) s += D.fleche(214, y + 20, 246, Math.min(y0 - 10, y + 80), C.rouge, 6);
    s += im('avion', 176, y, 96, null, p.descend ? 12 : 0);
    return s + colonne(270, 184, S, d);
  };

  var avant = A.SCENES;
  A.SCENES = function (o) {
    var T = avant(o);
    T.calcul = {
      init: function (d) { return A.debut(d); },
      vue: function (S, w, h, d) {
        var e = Math.min(w / LV, h / HV), s = '<rect width="' + n1(w) + '" height="' + n1(h) + '" fill="' + (d.image === 'piste' ? C.herbe : C.ciel) + '"/>';
        return s + '<g transform="translate(' + n1((w - LV * e) / 2) + ' ' + n1((h - HV * e) / 2) + ') scale(' + Math.round(e * 1000) / 1000 + ')">' + VUE[d.image](S, d) + '</g>';
      },
      bas: function (S, d) {
        function touche(a, v, nom, dedans, cls) { return '<button type="button" class="touche ' + (cls || '') + '" data-a="' + a + '"' + (v != null ? ' data-v="' + v + '"' : '') + ' aria-label="' + nom + '">' + dedans + '</button>'; }
        return '<div class="pave' + (d.signe ? ' signe' : '') + '"><div class="ligne">' + (d.signe ? touche('signe', null, 'Moins, sous zéro', MOINS) : '') + '<output class="saisie">' + T.calcul.ecran(S, d) + '</output>' + touche('efface', null, 'Effacer', '⌫') + touche('valider', null, 'Valider', D.p('coche', 'ic'), 'ok') + '</div><div class="chiffres">' +
          [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (k) { return touche('chiffre', k, String(k), k); }).join('') + '</div></div>';
      },
      ecran: function (S, d) { var m = S.saisie.charAt(0) === '-', c = S.saisie.replace('-', ''); return (m ? MOINS : '') + (c ? N(+c) : '<i>?</i>') + (d.unite ? '<small>' + (d.unite === '°' ? '' : NB) + d.unite + '</small>' : ''); },
      montre: function (S, d) { var e = document.querySelector('#bas .saisie'); if (e) e.innerHTML = T.calcul.ecran(S, d); },
      touche: function (S, k, d) {                     // le clavier de l'ordinateur
        if (/^\d$/.test(k)) T.calcul.action(S, 'chiffre', k, d); else if (k === 'Backspace') T.calcul.action(S, 'efface', null, d); else if (k === '-' && d.signe) T.calcul.action(S, 'signe', null, d); else if (k === 'Enter') T.calcul.action(S, 'valider', null, d); else return false;
        return true;
      },
      action: function (S, a, v, d) {
        var m = S.saisie.charAt(0) === '-' ? '-' : '', c = S.saisie.replace('-', '');
        if (a === 'chiffre') { if (c.length < 5) c = c === '0' ? String(v) : c + v; o.sons.tic(); }
        else if (a === 'efface') { if (c) c = c.slice(0, -1); else m = ''; o.sons.tic(); }
        else if (a === 'signe') { m = m ? '' : '-'; o.sons.tic(); }
        else if (a === 'valider') {
          var r = A.juge(d, S);
          if (r.ok) { S.fini = true; o.gagne(d.mot); } else { S.saisie = ''; T.calcul.montre(S, d); o.oups(r.aide); }
          return;
        } else return;
        S.saisie = m + c; T.calcul.montre(S, d);
      }
    };
    return T;
  };
})(typeof window !== 'undefined' ? window : globalThis);
