// Le métro des explorateurs, la série difficile : neuf voyages. Changer de ligne prend du temps, passer par une station imposée,
// horaires et retards, fréquence des rames, échelle du plan, vitesses, tarifs, grande ligne et heure de pointe.
// Une sorte de manche nouvelle, « calcul » : un dessin, les données, et un pavé de chiffres pour répondre (un nombre ou une heure).
// d.n garde les nombres bruts du défi : verifier.js refait chaque calcul à sa façon à partir d'eux.
(function () {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, M = node ? require('./donnees.js') : window.Metro, O = M.outils;
  var ent = O.ent, pris = O.pris, melange = O.melange, finir = O.finir, g = O.g, hm = M.hm;
  function N(x) { return String(x).replace(/\B(?=(\d{3})+(?!\d))/g, '\u00a0'); }
  M.ecritNombre = N;
  function H(t) { return Math.floor(t / 60) * 100 + t % 60; }                 // 14 h 37 se tape 1437

  /* ───────── itinéraires : le temps des changements compte ; une station imposée ───────── */
  M.GEN.change = function (rnd, vus, p) {
    for (var essai = 0; essai < 200; essai++) {
      var R = O.nouveauReseau(rnd, vus), n = R.st.length, k;
      for (k = 0; k < 60; k++) {
        var a = ent(0, n - 1, rnd), b = ent(0, n - 1, rnd); if (a === b) continue;
        var best = M.chemin(R, a, b, 'tot', -1, p.pen), naif = M.chemin(R, a, b, 'min');
        if (best.pas < 4 || best.pas > 9 || best.chg < (p.chg || 0) || M.entre(R, a, b) >= 0) continue;
        if (naif.min + p.pen * naif.chg <= best.min + p.pen * best.chg) continue;      // le chemin qui oublie les changements doit être un piège
        var tot = best.min + p.pen * best.chg;
        return finir({ t: 'trajet', R: R, de: a, vers: b, but: 'tot', pen: p.pen, coupe: -1, min: true, meilleur: { pas: best.pas, min: best.min, chg: best.chg, tot: tot }, sol: best.ch, mauvais: naif.ch,
          txt: 'Changer de ligne prend ' + p.pen + ' minutes. Trouve le trajet le plus rapide de ' + R.st[a].nom + ' à ' + R.st[b].nom + ', changements compris.',
          savoir: 'Bravo ! ' + best.min + ' minutes dans la rame' + (best.chg ? ', plus ' + best.chg + ' × ' + p.pen + ' pour changer : ' + tot + ' minutes.' : ', et aucun changement : le chemin qui semblait plus court faisait perdre du temps dans les couloirs.') });
      }
      vus.plan = null;
    }
    throw new Error('trajet introuvable');
  };
  function distances(R, a) { var d = R.st.map(function () { return 99; }), f = [a], u; d[a] = 0; while (f.length) { u = f.shift(); R.adj[u].forEach(function (x) { if (d[x.v] === 99) { d[x.v] = d[u] + 1; f.push(x.v); } }); } return d; }
  // le chemin de L arrêts, sans repasser deux fois par la même station, qui visite toutes les stations imposées
  function parVia(R, a, b, via, L) {
    var D = R.st.map(function (s) { return distances(R, s.id); }), vu = {}, ch = [a]; vu[a] = 1;
    function va(u) {
      if (u === b) return ch.length - 1 === L && via.every(function (v) { return vu[v]; });
      var reste = L - (ch.length - 1), i;
      if (D[u][b] > reste || via.some(function (v) { return !vu[v] && D[u][v] + D[v][b] > reste; })) return false;
      for (i = 0; i < R.adj[u].length; i++) { var v = R.adj[u][i].v; if (vu[v]) continue; vu[v] = 1; ch.push(v); if (va(v)) return true; ch.pop(); vu[v] = 0; }
      return false;
    }
    return va(a) ? ch : null;
  }
  M.GEN.tournee = function (rnd, vus, p) {
    for (var essai = 0; essai < 200; essai++) {
      var R = O.nouveauReseau(rnd, vus), D = R.st.map(function (s) { return distances(R, s.id); }), k;
      for (k = 0; k < 80; k++) {
        var s = melange(R.st.map(function (x) { return x.id; }), rnd), a = s[0], b = s[1], via = s.slice(2, 2 + p.via), L, sol, court, m;
        L = via.length === 1 ? D[a][via[0]] + D[via[0]][b] : Math.min(D[a][via[0]] + D[via[0]][via[1]] + D[via[1]][b], D[a][via[1]] + D[via[1]][via[0]] + D[via[0]][b]);
        if (L < p.min || L > 10 || L <= D[a][b] || D[a][b] < 3) continue;
        sol = parVia(R, a, b, via, L); if (!sol) continue;
        court = M.chemin(R, a, b, 'pas'); m = M.mesure(R, sol, -1);
        var noms = via.map(function (v) { return R.st[v].nom; }).join(' et par ');
        return finir({ t: 'trajet', R: R, de: a, vers: b, via: via, but: 'via', coupe: -1, min: false, meilleur: { pas: L, min: m.min, chg: m.chg }, sol: sol, mauvais: court.ch,
          txt: 'Va de ' + R.st[a].nom + ' à ' + R.st[b].nom + ' en passant par ' + noms + (via.length > 1 ? ', dans l’ordre que tu veux' : '') + '. Fais le moins d’arrêts possible !',
          savoir: 'Bravo ! ' + L + ' arrêts en passant par ' + noms + ' : impossible de faire mieux.' });
      }
      vus.plan = null;
    }
    throw new Error('tournée introuvable');
  };

  /* ───────── les calculs ───────── */
  // vue : { sorte: 'etude', dessin, o (ce que le dessin montre), cartes: [[nom, valeur]] } ; valeur null = ce qu'on cherche
  function calcul(q, vue, n, rep, unite, txt, aide, savoir, pieges) {
    var d = { t: 'calcul', q: q, vue: vue, n: n, val: rep, unite: unite, txt: txt, aide: aide, savoir: savoir, pieges: {} };
    if (unite === 'heure') { d.heure = true; d.val = H(rep); d.unite = ''; }
    (pieges || []).forEach(function (x) { var v = d.heure ? H(x[0]) : x[0]; if (v > 0 && v !== d.val && v === Math.round(v)) d.pieges[v] = M.typo(x[1]); });
    return finir(d);
  }
  function etude(dessin, o, cartes) { return { sorte: 'etude', dessin: dessin, o: o, cartes: cartes.map(function (c) { return [c[0], c[1] == null ? null : M.typo(c[1])]; }) }; }
  function fiche(rnd, T, now) { return { sorte: 'fiche', station: pris(M.LONGS, rnd), dir: pris(M.COURTS, rnd), coul: pris(M.COULS, rnd), T: T, now: now }; }

  // horaires : correspondance, somme de durées, heure limite, durée au passage de l'heure
  M.GEN.horaires = function (rnd, vus, p) {
    var T = [], i, t0, pas, k, c, arr, a, b, w, x, v;
    if (p.q === 'corresp') {
      pas = pris([7, 8, 9, 11, 12, 13], rnd); t0 = ent(7, 18, rnd) * 60 + ent(5, 40, rnd); for (i = 0; i < 8; i++) T.push(t0 + i * pas);
      k = ent(2, 6, rnd); c = ent(3, 6, rnd); arr = T[k - 1] - ent(0, c - 1, rnd);      // une rame passe pendant qu'on marche encore
      x = T.filter(function (t) { return t >= arr + c; })[0];
      v = fiche(rnd, T, arr);
      return calcul(p.q, v, { T: T, arr: arr, c: c }, x, 'heure', 'Tu descends du train à ' + hm(arr) + '. Il faut ' + c + ' minutes de marche jusqu’à ce quai. À quelle heure est le premier métro que tu peux prendre ?',
        'Tu arrives sur le quai à ' + hm(arr + c) + '. Cherche le premier horaire à partir de là.', 'Oui ! Sur le quai à ' + hm(arr + c) + ', tu prends le métro de ' + hm(x) + '.', [[T[k - 1], 'Trop tôt : tu marches encore dans les couloirs ! Ajoute d’abord les ' + c + ' minutes de marche.']]);
    }
    if (p.q === 'somme') {
      a = ent(8, 24, rnd); w = ent(3, 9, rnd); b = ent(11, 28, rnd); t0 = ent(7, 18, rnd) * 60 + ent(61 - Math.min(50, a + w + b), 57, rnd); if (t0 % 60 + a + w + b < 60) t0 += 60 - (t0 % 60 + a + w + b); x = t0 + a + w + b;
      return calcul(p.q, etude('horloge', { t: t0 }, [['Départ', hm(t0)], ['Ligne 1', a + ' min'], ['Attente', w + ' min'], ['Ligne 2', b + ' min'], ['Arrivée', null]]), { t0: t0, a: a, w: w, b: b }, x, 'heure',
        'Tu pars à ' + hm(t0) + '. Tu roules, tu attends la correspondance, puis tu roules encore. À quelle heure arrives-tu ?', 'Additionne d’abord les durées : ' + a + ' + ' + w + ' + ' + b + ' = ' + (a + w + b) + ' minutes. Puis avance l’heure.',
        'Oui ! ' + (a + w + b) + ' minutes après ' + hm(t0) + ', il est ' + hm(x) + '.', [[x - w, 'Et l’attente ? Ajoute aussi les ' + w + ' minutes passées sur le quai.'], [t0 + a, 'C’est l’heure à la correspondance. Continue le voyage !']]);
    }
    if (p.q === 'depart') {
      x = ent(10, 20, rnd) * 60 + pris([0, 5, 10, 15, 20], rnd); a = ent(5, 11, rnd) * 5; w = pris([5, 10, 15], rnd); if (a + w <= x % 60) a = 45; b = x - a - w;
      return calcul(p.q, etude('horloge', { t: x }, [['Spectacle', hm(x)], ['Trajet', a + ' min'], ['Avance', w + ' min'], ['Départ', null]]), { fin: x, a: a, w: w }, b, 'heure',
        'Le spectacle commence à ' + hm(x) + '. Le trajet dure ' + a + ' minutes, et tu veux arriver ' + w + ' minutes en avance. À quelle heure pars-tu ?', 'Remonte le temps : enlève ' + w + ' minutes, puis encore ' + a + ' minutes.',
        'Oui ! ' + hm(x) + ' moins ' + (a + w) + ' minutes, cela fait ' + hm(b) + '.', [[x - a, 'Tu arriverais juste à l’heure. Il faut encore ' + w + ' minutes d’avance.'], [x + a, 'On part avant le spectacle : il faut remonter le temps !']]);
    }
    if (p.q === 'duree') {
      t0 = ent(7, 17, rnd) * 60 + ent(32, 56, rnd); a = ent(65, 128, rnd); x = t0 + a; if (x % 60 === 0) { x++; a++; }
      return calcul(p.q, etude('horloge', { t: t0 }, [['Départ', hm(t0)], ['Arrivée', hm(x)], ['Durée', null]]), { t0: t0, fin: x }, a, 'min',
        'Un explorateur a visité toute la ville en métro : parti à ' + hm(t0) + ', revenu à ' + hm(x) + '. Combien de minutes a duré son voyage ?', 'Va d’abord jusqu’à l’heure pile : de ' + hm(t0) + ' à ' + hm(Math.ceil(t0 / 60) * 60) + ', il y a ' + (60 - t0 % 60) + ' minutes. Puis continue.',
        'Oui ! ' + (60 - t0 % 60) + ' minutes jusqu’à l’heure pile, puis ' + (a - 60 + t0 % 60) + ' : ' + a + ' minutes en tout.', [[H(x) - H(t0), 'Attention : une heure compte 60 minutes, pas 100.'], [a - 60, 'Il manque une heure entière, c’est-à-dire 60 minutes.']]);
    }
    pas = pris([6, 7, 8, 9, 11], rnd); t0 = ent(8, 18, rnd) * 60 + ent(1, 20, rnd); for (i = 0; i < 8; i++) T.push(t0 + i * pas);
    k = ent(2, 5, rnd); a = ent(17, 38, rnd); x = T[k]; b = x + a + ent(0, pas - 1, rnd);
    v = fiche(rnd, T); v.limite = b;
    return calcul('dernier', v, { T: T, a: a, fin: b }, x, 'heure', 'Tu as rendez-vous à ' + hm(b) + '. Le trajet dure ' + a + ' minutes. Quel est le dernier métro qui te fait arriver à l’heure ?', 'Il faut être parti à ' + hm(b - a) + ' au plus tard. Cherche le dernier horaire qui convient.',
      'Oui ! Avec le métro de ' + hm(x) + ', tu arrives à ' + hm(x + a) + '. Le suivant arrive trop tard.', [[T[k + 1], 'Avec celui-là, tu arrives à ' + hm(T[k + 1] + a) + ' : trop tard !'], [T[k - 1], 'Tu arrives à l’heure, mais tu peux dormir un peu plus : il y en a un plus tard qui convient.']]);
  };

  // la fréquence : combien de rames, tous les combien
  M.GEN.frequence = function (rnd, vus, p) {
    var f, T, K, n, cap, t0, x;
    if (p.q === 'heure') {
      f = pris([3, 4, 5, 6, 10, 12], rnd); x = 60 / f;
      return calcul(p.q, etude('route', { n: 6 }, [['Une rame toutes les', f + ' min'], ['En une heure', null]]), { f: f }, x, 'rames', 'Une rame passe toutes les ' + f + ' minutes. Combien de rames passent en une heure ?', 'Une heure, c’est 60 minutes. Combien de fois ' + f + ' minutes dans 60 ?', 'Oui ! 60 ÷ ' + f + ' = ' + x + ' rames par heure.');
    }
    if (p.q === 'ecart') {
      K = ent(4, 9, rnd); f = ent(3, 9, rnd); T = K * f;
      return calcul(p.q, etude('boucle', { k: K }, [['Un tour', T + ' min'], ['Rames', String(K)], ['Écart', null]]), { T: T, K: K }, f, 'min', 'Une rame fait le tour de la ligne en ' + T + ' minutes. Il y a ' + K + ' rames, bien espacées. Toutes les combien de minutes en passe-t-il une ?', 'En ' + T + ' minutes, les ' + K + ' rames passent toutes devant toi. Partage ' + T + ' en ' + K + '.', 'Oui ! ' + T + ' ÷ ' + K + ' = ' + f + ' : une rame toutes les ' + f + ' minutes.');
    }
    if (p.q === 'combien') {
      f = ent(3, 8, rnd); K = ent(6, 12, rnd); T = K * f;
      return calcul(p.q, etude('boucle', { k: 0 }, [['Un tour', T + ' min'], ['Une rame toutes les', f + ' min'], ['Rames', null]]), { T: T, f: f }, K, 'rames', 'Le tour de la ligne dure ' + T + ' minutes. On veut une rame toutes les ' + f + ' minutes. Combien de rames faut-il ?', 'La première rame revient après ' + T + ' minutes. Entre-temps, il faut en lancer une toutes les ' + f + ' minutes.', 'Oui ! ' + T + ' ÷ ' + f + ' = ' + K + ' rames sur la ligne.');
    }
    if (p.q === 'departs') {
      f = pris([5, 6, 10, 12, 15, 20], rnd); n = ent(2, 4, rnd); t0 = ent(5, 8, rnd) * 60; x = n * 60 / f + 1;
      return calcul(p.q, etude('horloge', { t: t0 }, [['Premier', hm(t0)], ['Dernier', hm(t0 + n * 60)], ['Un départ toutes les', f + ' min'], ['Départs', null]]), { f: f, t0: t0, fin: t0 + n * 60 }, x, 'départs', 'Une rame part toutes les ' + f + ' minutes. La première part à ' + hm(t0) + ', la dernière à ' + hm(t0 + n * 60) + '. Combien de départs en tout ?',
        'Il y a ' + 60 / f + ' intervalles par heure, donc ' + (x - 1) + ' intervalles. Compte aussi le tout premier départ !', 'Oui ! ' + (x - 1) + ' intervalles, et un départ de plus au début : ' + x + ' départs.', [[x - 1, 'Tu as compté les intervalles. Il y a un départ au début et un à la fin : un de plus !']]);
    }
    f = pris([3, 4, 5, 6], rnd); cap = pris([150, 200, 250, 300, 400], rnd); x = 60 / f * cap;
    return calcul('voyageurs', etude('route', { n: 6 }, [['Une rame', cap + ' places'], ['Toutes les', f + ' min'], ['En une heure', null]]), { f: f, cap: cap }, x, 'voyageurs', 'Chaque rame transporte ' + cap + ' voyageurs. Il en passe une toutes les ' + f + ' minutes. Combien de voyageurs peut-on transporter en une heure ?', 'Trouve d’abord le nombre de rames en 60 minutes, puis multiplie par ' + cap + '.', 'Oui ! ' + 60 / f + ' rames × ' + cap + ' = ' + N(x) + ' voyageurs par heure.', [[60 / f, 'C’est le nombre de rames par heure. Combien de voyageurs dans toutes ces rames ?']]);
  };

  // l'échelle du plan
  M.GEN.echelle = function (rnd, vus, p) {
    var e = pris([200, 250, 300, 400, 500], rnd), L, s, x, ech = '1 cm = ' + e + ' m', tr;
    if (p.q === 'reel') {
      L = ent(4, 9, rnd); x = L * e;
      return calcul(p.q, etude('echelle', { l: [L] }, [['Sur le plan', '1 cm'], ['En vrai', N(e) + ' m'], ['Le trajet', null]]), { L: L, e: e }, x, 'm', 'Sur ce plan, 1 cm représente ' + e + ' m. Le trajet mesure ' + L + ' cm. Quelle est sa vraie longueur, en mètres ?', 'Chaque centimètre du plan vaut ' + e + ' m. Il y en a ' + L + '.', 'Oui ! ' + L + ' × ' + e + ' = ' + N(x) + ' mètres.');
    }
    if (p.q === 'inverse') {
      L = ent(5, 12, rnd); x = L * e;
      return calcul(p.q, etude('tunnel', { txt: N(x) + ' m' }, [['Sur le plan', '1 cm'], ['En vrai', N(e) + ' m'], ['À dessiner', null]]), { D: x, e: e }, L, 'cm', 'On creuse un tunnel de ' + N(x) + ' m. Sur le plan, 1 cm représente ' + e + ' m. Quelle longueur dessines-tu, en centimètres ?', 'Combien de fois ' + e + ' m dans ' + N(x) + ' m ?', 'Oui ! ' + N(x) + ' ÷ ' + e + ' = ' + L + ' : un trait de ' + L + ' cm.');
    }
    if (p.q === 'somme') {
      e = pris([200, 300, 400, 500], rnd); s = [ent(2, 4, rnd), ent(2, 4, rnd) + 0.5, ent(1, 3, rnd) + 0.5, ent(2, 4, rnd)]; L = s[0] + s[1] + s[2] + s[3]; x = L * e;
      return calcul(p.q, etude('echelle', { l: s }, [['Sur le plan', '1 cm'], ['En vrai', N(e) + ' m'], ['En tout', null]]), { s: s, e: e }, x, 'm', 'Une ligne passe par cinq stations. Sur le plan, 1 cm représente ' + e + ' m. Quelle est la longueur de toute la ligne, en mètres ?', 'Additionne d’abord les centimètres : deux demi-centimètres font 1 cm. Tu trouves ' + L + ' cm.', 'Oui ! ' + L + ' cm sur le plan, et ' + L + ' × ' + e + ' = ' + N(x) + ' mètres.', [[L, 'C’est la longueur sur le plan, en centimètres. Et en vrai ?']]);
    }
    if (p.q === 'trouve') {
      L = ent(4, 9, rnd); x = L * e;
      return calcul(p.q, etude('echelle', { l: [L] }, [['Sur le plan', L + ' cm'], ['En vrai', N(x) + ' m'], ['1 cm vaut', null]]), { L: L, D: x }, e, 'm', 'Entre deux stations, il y a ' + N(x) + ' m en vrai, et ' + L + ' cm sur le plan. Combien de mètres représente 1 cm ?', 'Partage ' + N(x) + ' m en ' + L + ' parts égales : une par centimètre.', 'Oui ! ' + N(x) + ' ÷ ' + L + ' = ' + e + ' : 1 cm pour ' + e + ' m. C’est l’échelle du plan.');
    }
    tr = pris([[3, 4, 5], [6, 8, 10], [5, 12, 13], [4, 3, 5], [8, 6, 10]], rnd); x = (tr[0] + tr[1] - tr[2]) * e;
    return calcul('detour', etude('triangle', { c: tr }, [['Sur le plan', '1 cm'], ['En vrai', N(e) + ' m'], ['En plus', null]]), { c: tr, e: e }, x, 'm', 'Le métro fait un angle : ' + tr[0] + ' cm, puis ' + tr[1] + ' cm. L’oiseau vole tout droit : ' + tr[2] + ' cm. 1 cm représente ' + e + ' m. Combien de mètres le métro fait-il en plus ?', 'Sur le plan, le métro fait ' + (tr[0] + tr[1]) + ' cm et l’oiseau ' + tr[2] + ' cm. Cherche la différence, puis passe en mètres.', 'Oui ! ' + (tr[0] + tr[1] - tr[2]) + ' cm de plus sur le plan : ' + N(x) + ' mètres en vrai.', [[(tr[0] + tr[1]) * e, 'C’est tout le trajet du métro. On cherche seulement ce qu’il fait en plus.'], [tr[0] + tr[1] - tr[2], 'Oui, en centimètres sur le plan. Et en mètres ?']]);
  };

  // vitesses et chantiers
  M.GEN.vitesse = function (rnd, vus, p) {
    var v, m, x, n, r, a, b, c;
    if (p.q === 'distance') {
      v = pris([30, 36, 42, 48, 54, 60], rnd); m = pris([10, 20, 30], rnd); x = v * m / 60;
      return calcul(p.q, etude('route', { n: 4 }, [['Vitesse', v + ' km/h'], ['Durée', m + ' min'], ['Distance', null]]), { v: v, m: m }, x, 'km', 'La rame roule à ' + v + ' km/h : ' + v + ' kilomètres en une heure. Combien de kilomètres fait-elle en ' + m + ' minutes ?', m + ' minutes, c’est ' + (m === 10 ? 'un sixième' : m === 20 ? 'un tiers' : 'la moitié') + ' d’une heure.', 'Oui ! ' + v + ' ÷ ' + 60 / m + ' = ' + x + ' km.');
    }
    if (p.q === 'vitesse') {
      m = pris([10, 12, 15, 20, 30], rnd); a = 60 / m; x = 0; while (x < 24 || x > 72) { n = ent(5, 24, rnd); x = n * a; }
      return calcul(p.q, etude('route', { n: 5 }, [['Distance', n + ' km'], ['Durée', m + ' min'], ['Vitesse', null]]), { d: n, m: m }, x, 'km/h', 'La rame parcourt ' + n + ' km en ' + m + ' minutes. À cette allure, combien de kilomètres ferait-elle en une heure ? C’est sa vitesse.', 'Dans une heure, il y a ' + a + ' fois ' + m + ' minutes.', 'Oui ! ' + n + ' × ' + a + ' = ' + x + ' km/h.');
    }
    if (p.q === 'arrets') {
      n = ent(4, 11, rnd) * 2; r = ent(18, 37, rnd); x = r + n / 2;
      return calcul(p.q, etude('route', { n: 7 }, [['Rouler', r + ' min'], ['Arrêts', String(n)], ['Un arrêt', '30 s'], ['En tout', null]]), { r: r, n: n }, x, 'min', 'La rame roule pendant ' + r + ' minutes. En plus, elle s’arrête ' + n + ' fois, 30 secondes à chaque fois. Combien de minutes dure tout le trajet ?', 'Deux arrêts de 30 secondes font une minute. Combien de minutes pour ' + n + ' arrêts ?', 'Oui ! ' + n + ' arrêts font ' + n / 2 + ' minutes, et ' + r + ' + ' + n / 2 + ' = ' + x + ' minutes.', [[r + n, 'Un arrêt dure 30 secondes : la moitié d’une minute seulement.']]);
    }
    if (p.q === 'tunnelier') {
      v = pris([12, 14, 15, 16, 18, 20, 25], rnd); n = ent(12, 45, rnd); a = v * n;
      return calcul(p.q, etude('tunnel', { txt: N(a) + ' m' }, [['Tunnel', N(a) + ' m'], ['Par jour', v + ' m'], ['Jours', null]]), { D: a, v: v }, n, 'jours', 'Le tunnelier, une énorme machine, creuse ' + v + ' m par jour. Combien de jours faut-il pour un tunnel de ' + N(a) + ' m ?', 'En 10 jours, il creuse ' + 10 * v + ' m. Avance ainsi par dizaines, puis complète.', 'Oui ! ' + n + ' × ' + v + ' = ' + N(a) + ' : ' + n + ' jours de travail.');
    }
    c = pris([[6, 36, 12], [6, 36, 18], [9, 36, 18], [12, 48, 16], [12, 36, 18], [12, 48, 18], [8, 48, 16], [15, 60, 20], [10, 40, 15], [6, 40, 15]], rnd); a = 60 * c[0] / c[1]; b = 60 * c[0] / c[2]; x = b - a;
    return calcul('avance', etude('course', {}, [['Distance', c[0] + ' km'], ['Métro', c[1] + ' km/h'], ['Vélo', c[2] + ' km/h'], ['Avance', null]]), { d: c[0], vm: c[1], vv: c[2] }, x, 'min', 'Le métro et le vélo partent ensemble, pour ' + c[0] + ' km. Le métro roule à ' + c[1] + ' km/h, le vélo à ' + c[2] + ' km/h. Combien de minutes d’avance a le métro à l’arrivée ?', 'Calcule chaque durée. Le métro met ' + a + ' minutes. Et le vélo ?', 'Oui ! ' + a + ' minutes en métro, ' + b + ' minutes à vélo : ' + x + ' minutes d’avance.', [[b, 'C’est la durée à vélo. Quelle est la différence avec le métro ?']]);
  };

  // les tarifs
  M.GEN.tarifs = function (rnd, vus, p) {
    var A, b, x, r, a, e, n, c, u, k, t;
    if (p.q === 'seuil') {
      b = pris([2, 3, 4], rnd); A = b * ent(9, 16, rnd) + ent(0, b - 1, rnd); x = Math.floor(A / b) + 1;
      return calcul(p.q, etude('billets', { n: 3 }, [['Un voyage', b + ' €'], ['Abonnement', A + ' €'], ['Voyages', null]]), { A: A, b: b }, x, 'voyages', 'Un billet coûte ' + b + ' €. L’abonnement du mois coûte ' + A + ' €, et on voyage autant qu’on veut. À partir de combien de voyages l’abonnement coûte-t-il moins cher ?', 'Avec ' + (x - 1) + ' billets, tu paies ' + (x - 1) * b + ' €. Compare avec ' + A + ' €.', 'Oui ! ' + x + ' billets coûteraient ' + x * b + ' € : plus que les ' + A + ' € de l’abonnement.', [[x - 1, (x - 1) + ' billets coûtent ' + (x - 1) * b + ' € : l’abonnement n’est pas encore moins cher.']]);
    }
    if (p.q === 'reduc') {
      r = pris([10, 20, 25, 50], rnd); A = pris(r === 25 ? [16, 24, 28, 32, 36, 44, 48] : r === 50 ? [18, 26, 34, 38, 46] : [20, 30, 40, 50, 60, 70], rnd); x = A - A * r / 100;
      return calcul(p.q, etude('billets', { n: 1 }, [['Prix normal', A + ' €'], ['Réduction', r + ' %'], ['Tu paies', null]]), { A: A, r: r }, x, '€', 'Une carte coûte ' + A + ' €. Les enfants ont ' + r + ' % de réduction. Combien paies-tu ?', r + ' %, c’est ' + { 10: 'un dixième', 20: 'deux dixièmes', 25: 'un quart', 50: 'la moitié' }[r] + ' du prix. On l’enlève.', 'Oui ! La réduction est de ' + (A - x) + ' € : tu paies ' + x + ' €.', [[A - x, 'C’est la réduction. Il reste combien à payer ?']]);
    }
    if (p.q === 'groupe') {
      b = pris([4, 6, 8], rnd); a = ent(2, 4, rnd); e = ent(7, 18, rnd); x = a * b + e * b / 2;
      return calcul(p.q, etude('billets', { n: 4 }, [['Adulte', b + ' €'], ['Enfant', 'demi-tarif'], ['Groupe', a + ' + ' + e], ['Total', null]]), { a: a, e: e, b: b }, x, '€', a + ' adultes accompagnent ' + e + ' enfants. Un adulte paie ' + b + ' €, un enfant paie demi-tarif : la moitié. Combien paie tout le groupe ?', 'Un enfant paie ' + b / 2 + ' €. Calcule le prix des adultes, celui des enfants, puis additionne.', 'Oui ! ' + a * b + ' € pour les adultes et ' + e * b / 2 + ' € pour les enfants : ' + x + ' €.', [[(a + e) * b, 'Les enfants paient demi-tarif : la moitié du prix d’un adulte.']]);
    }
    if (p.q === 'carnets') {
      t = pris([[2, 15], [2, 14], [3, 21], [3, 24]], rnd); u = t[0]; c = t[1]; k = ent(1, 3, rnd); n = 10 * k + pris([2, 3, 8, 9], rnd);
      x = Infinity; for (r = 0; r <= 5; r++) x = Math.min(x, r * c + Math.max(0, n - 10 * r) * u);
      return calcul(p.q, etude('billets', { n: 4 }, [['Un billet', u + ' €'], ['Carnet de 10', c + ' €'], ['Il en faut', String(n)], ['Au moins cher', null]]), { u: u, c: c, n: n }, x, '€', 'Il faut ' + n + ' billets. Un billet coûte ' + u + ' €, un carnet de 10 coûte ' + c + ' €. Quel est le prix le plus bas possible ? Tu peux en acheter un peu trop !', 'Compare deux façons : ' + k + ' carnet' + (k > 1 ? 's' : '') + ' et ' + (n - 10 * k) + ' billets, ou bien ' + (k + 1) + ' carnets.', x === (k + 1) * c ? 'Oui ! ' + (k + 1) + ' carnets coûtent ' + x + ' € : mieux que ' + (k * c + (n - 10 * k) * u) + ' €, et il reste des billets.' : 'Oui ! ' + k + ' carnet' + (k > 1 ? 's' : '') + ' et ' + (n - 10 * k) + ' billets : ' + x + ' €.',
        [[(k + 1) * c, 'Avec un carnet de moins et quelques billets, on paie moins cher.'], [k * c + (n - 10 * k) * u, 'Compare avec un carnet de plus : on peut payer encore moins cher !'], [n * u, 'Sans carnet, c’est plus cher. Regarde le prix de 10 billets.']]);
    }
    b = pris([120, 130, 140, 160, 170, 180, 190], rnd); n = ent(4, 9, rnd); A = n * b < 1000 ? 1000 : 2000; x = A - n * b;
    function eu(z) { return Math.floor(z / 100) + ',' + ('0' + z % 100).slice(-2) + ' €'; }
    return calcul('monnaie', etude('billets', { n: 2 }, [['Un billet', eu(b)], ['Il en faut', String(n)], ['Tu donnes', A / 100 + ' €'], ['On te rend', null]]), { b: b, n: n, A: A }, x, 'centimes', 'Un billet coûte ' + eu(b) + '. Tu en achètes ' + n + ' et tu donnes ' + A / 100 + ' €. Combien te rend-on, en centimes ? 1 € vaut 100 centimes.', n + ' billets coûtent ' + eu(n * b) + '. Compte jusqu’à ' + A / 100 + ' €, puis passe en centimes.', 'Oui ! ' + A / 100 + ' € moins ' + eu(n * b) + ', cela fait ' + eu(x) + ', donc ' + N(x) + ' centimes.', [[n * b, 'C’est le prix des billets. Combien reste-t-il de tes ' + A / 100 + ' € ?']]);
  };

  /* ───────── les voyages ───────── */
  M.MISSIONS[9] = [
    { id: 'horaires', nom: 'Ne rate pas le métro', ico: 'icoFiche', teinte: '#ffc29e', retenir: 'Une heure compte 60 minutes : on avance ou on recule en passant par l’heure pile.',
      manches: [g('horaires', { q: 'corresp' }), g('horaires', { q: 'somme' }), g('horaires', { q: 'depart' }), g('horaires', { q: 'duree' }), g('horaires', { q: 'dernier' })] },
    { id: 'change', nom: 'Changer prend du temps', ico: 'icoCorr2', teinte: '#ffd166', retenir: 'Un chemin plus court peut être plus lent : on compte aussi le temps des changements.',
      manches: [g('change', { pen: 4 }), g('change', { pen: 5, chg: 1 }), g('change', { pen: 6 })] },
    { id: 'frequence', nom: 'Toutes les 5 minutes', ico: 'icoChrono', teinte: '#d6c1f2', retenir: 'Plus il y a de rames sur la ligne, moins on attend : durée du tour ÷ nombre de rames.',
      manches: [g('frequence', { q: 'heure' }), g('frequence', { q: 'ecart' }), g('frequence', { q: 'combien' }), g('frequence', { q: 'departs' }), g('frequence', { q: 'voyageurs' })] },
    { id: 'tournee', nom: 'La tournée', ico: 'icoCourt', teinte: '#b5e3a1', retenir: 'Pour passer partout avec peu d’arrêts, on essaie plusieurs ordres et on compare.',
      manches: [g('tournee', { via: 1, min: 5 }), g('tournee', { via: 1, min: 7 }), g('tournee', { via: 2, min: 7 })] },
    { id: 'echelle', nom: 'L’échelle du plan', ico: 'icoPlan', teinte: '#9ad0f5', retenir: 'L’échelle dit combien de mètres représente 1 cm du plan.',
      manches: [g('echelle', { q: 'reel' }), g('echelle', { q: 'inverse' }), g('echelle', { q: 'somme' }), g('echelle', { q: 'trouve' }), g('echelle', { q: 'detour' })] },
    { id: 'vitesse', nom: 'À toute vitesse', ico: 'metro', teinte: '#a8e0c8', retenir: 'La vitesse dit combien de kilomètres on parcourt en une heure.',
      manches: [g('vitesse', { q: 'distance' }), g('vitesse', { q: 'vitesse' }), g('vitesse', { q: 'arrets' }), g('vitesse', { q: 'tunnelier' }), g('vitesse', { q: 'avance' })] },
    { id: 'tarifs', nom: 'Le bon tarif', ico: 'icoBillets', teinte: '#ffe08a', retenir: 'Avant d’acheter, on compare : billets, carnets, réduction ou abonnement.',
      manches: [g('tarifs', { q: 'reduc' }), g('tarifs', { q: 'groupe' }), g('tarifs', { q: 'monnaie' }), g('tarifs', { q: 'seuil' }), g('tarifs', { q: 'carnets' })] },
    { id: 'batir', nom: 'La grande ligne', ico: 'icoRails', teinte: '#c9e4a6', retenir: 'Avant de poser des rails, on imagine le tracé entier dans sa tête.',
      manches: [g('batir', { lieux: 4, min: 10, max: 13, lacs: 4 }), g('batir', { lieux: 5, min: 10, max: 14, lacs: 3 }), g('batir', { lieux: 5, min: 11, max: 15, lacs: 5 })] },
    { id: 'regul', nom: 'L’heure de pointe', ico: 'icoRegul', teinte: '#b9d7f7', retenir: 'Un petit retard grandit vite : le régulateur agit tôt, avant que les rames se rattrapent.',
      manches: [g('regul', { N: 15, K: 3, arrets: 2 }), g('regul', { N: 20, K: 4, arrets: 3 }), g('regul', { N: 20, K: 5, arrets: 2 })] }
  ];
  if (node) module.exports = M;
})();
