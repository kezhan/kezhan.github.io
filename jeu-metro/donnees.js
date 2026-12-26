// Le métro des explorateurs : tout ce que le jeu sait, en données et en calculs. Huit voyages à 4 ans, onze à 7 ans.
// La ville de Bellefeuille, ses lignes et ses stations sont entièrement imaginaires.
// Sortes de manches : choix (une question, des réponses), tri (bon geste ou pas), suivre (suivre une ligne du doigt),
// arrets (compter les arrêts), wagons (un voyageur par siège), station (toucher une station du plan), trajet (construire
// un itinéraire de station en station), panier (préparer les billets), batir (poser sa ligne avec un budget de rails),
// regul (espacer les rames). Chaque manche est fabriquée par un générateur (M.GEN) à partir d'un tirage : les parties varient.
// Les plus courts chemins sont calculés ici (M.chemin, Dijkstra) ; tout itinéraire aussi bon que le meilleur est accepté.
// verifier.js (node) relit ce fichier et contrôle, sur des centaines de tirages, que chaque défi a une solution juste.
(function () {
  'use strict';
  var M = { MISSIONS: { 4: [], 7: [], 9: [] }, GEN: {} };   // la série 9, la plus difficile, est dans grands.js

  /* ───────── hasard et petits outils ───────── */
  M.alea = function (g) { var a = g >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = a; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  function ent(a, b, rnd) { return a + Math.floor(rnd() * (b - a + 1)); }
  function pris(t, rnd) { return t[Math.floor(rnd() * t.length)]; }
  function melange(t, rnd) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(rnd() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; }
  function typo(s) {
    return String(s).replace(/\bde (?=Écureuil|Abricot|Orange|Olive)/g, 'd’').replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (h|min|€|rails?|min|cm|km|km\/h|m|kg|%|minutes?|stations?|arrêts?)(?![a-zà-ü\/])/g, '$1\u00a0$2').replace(/(\d\u00a0h) (\d)/g, '$1\u00a0$2');
  }
  M.typo = typo;
  function hm(t) { var h = Math.floor(t / 60), m = t % 60; return h + ' h ' + (m < 10 ? '0' : '') + m; }
  function pl(n, mot, pluriel) { return n + ' ' + (n > 1 ? (pluriel || mot + 's') : mot); }
  function sansDoublon(t) { var vu = {}; return t.filter(function (x) { var k = String(x); if (vu[k]) return false; vu[k] = 1; return true; }); }
  M.hm = hm;
  M.ORD = ['', 'premier', 'deuxième', 'troisième', 'quatrième', 'cinquième', 'sixième'];
  M.GRADES = ['Petit voyageur', 'Voyageur malin', 'Guide du métro', 'Chef de station', 'Grand explorateur'];

  /* ───────── la ville : couleurs des lignes, noms des stations ───────── */
  var COULS = [{ id: 'rouge', c: '#e5484d' }, { id: 'bleue', c: '#2f86d6' }, { id: 'verte', c: '#2fa35d' }, { id: 'jaune', c: '#f2b300' }, { id: 'violette', c: '#9461d3' }, { id: 'orange', c: '#f2852e' }, { id: 'rose', c: '#ec6ea8' }];
  var COULS4 = COULS.slice(0, 5);
  var COURTS = ['Hibou', 'Pomme', 'Poire', 'Prune', 'Lapin', 'Panda', 'Kiwi', 'Melon', 'Zèbre', 'Figue', 'Koala', 'Pêche', 'Loup', 'Puma', 'Lynx', 'Noix'];
  var LONGS = ['Hérisson', 'Cerise', 'Renard', 'Fraise', 'Castor', 'Loutre', 'Citron', 'Écureuil', 'Abricot', 'Marmotte', 'Pingouin', 'Girafe', 'Noisette', 'Myrtille', 'Papillon', 'Tortue', 'Banane', 'Orange', 'Baleine', 'Lézard', 'Mangue', 'Cigogne', 'Groseille', 'Mésange', 'Olive', 'Raisin', 'Chamois', 'Blaireau'];
  // les stations en images, pour les 4 ans : « la station du Renard »
  var ICONES = [{ id: 'renard', de: 'du Renard' }, { id: 'lapin', de: 'du Lapin' }, { id: 'ours', de: 'de l’Ours' }, { id: 'souris', de: 'de la Souris' }, { id: 'chat', de: 'du Chat' }, { id: 'hibou', de: 'du Hibou' },
    { id: 'grenouille', de: 'de la Grenouille' }, { id: 'pingouin', de: 'du Pingouin' }, { id: 'pomme', de: 'de la Pomme' }, { id: 'cerise', de: 'de la Cerise' }, { id: 'citron', de: 'du Citron' }, { id: 'fraise', de: 'de la Fraise' },
    { id: 'poire', de: 'de la Poire' }, { id: 'orange', de: 'de l’Orange' }, { id: 'banane', de: 'de la Banane' }, { id: 'prune', de: 'de la Prune' }];
  var ANIMAUX = ['renard', 'lapin', 'ours', 'souris', 'chat', 'hibou', 'grenouille', 'pingouin'];
  M.COULS = COULS; M.COULS4 = COULS4; M.COURTS = COURTS; M.LONGS = LONGS; M.ICONES = ICONES; M.ANIMAUX = ANIMAUX;

  // Les plans : chaque ligne est une suite de points d'une grille (6 colonnes, 5 rangées). Deux lignes ne partagent jamais un tronçon.
  M.PLANS = [
    { id: 'grille', l: [[[0, 1], [1, 1], [2, 1], [3, 1], [4, 1], [5, 1]], [[0, 3], [1, 3], [2, 3], [3, 3], [4, 3], [5, 3]], [[1, 0], [1, 1], [1, 2], [1, 3], [1, 4]], [[4, 0], [4, 1], [4, 2], [4, 3], [4, 4]]] },
    { id: 'papillon', l: [[[0, 0], [1, 1], [2, 1], [3, 1], [4, 1], [5, 0]], [[0, 4], [1, 3], [2, 3], [3, 3], [4, 3], [5, 4]], [[2, 0], [2, 1], [2, 2], [2, 3], [2, 4]], [[0, 2], [1, 2], [2, 2], [3, 2], [4, 2], [5, 2]], [[4, 0], [4, 1], [4, 2], [4, 3], [4, 4]]] },
    { id: 'croix', l: [[[0, 1], [1, 1], [2, 2], [3, 2], [4, 3], [5, 3]], [[0, 3], [1, 3], [2, 3], [3, 2], [4, 1], [5, 1]], [[1, 0], [1, 1], [1, 2], [1, 3], [1, 4]], [[4, 0], [4, 1], [4, 2], [4, 3], [4, 4]]] },
    { id: 'peigne', l: [[[0, 0], [1, 0], [2, 1], [3, 1], [4, 1], [5, 1]], [[0, 4], [1, 4], [2, 3], [3, 3], [4, 3], [5, 3]], [[3, 0], [3, 1], [3, 2], [3, 3], [3, 4]], [[0, 2], [1, 2], [2, 2], [3, 2], [4, 2], [5, 2]], [[5, 0], [5, 1], [5, 2], [5, 3], [5, 4]]] }
  ];

  // Un réseau concret : un plan, retourné ou non, avec ses couleurs, ses noms et ses minutes tirés au sort.
  M.reseau = function (plan, rnd) {
    var fx = rnd() < 0.5, fy = rnd() < 0.5, couls = melange(COULS, rnd), courts = melange(COURTS, rnd), longs = melange(LONGS, rnd);
    var R = { plan: plan.id, st: [], li: [], ar: [], adj: [], cle: {} }, parPoint = {};
    plan.l.forEach(function (pts, k) {
      var L = { id: k, nom: couls[k].id, c: couls[k].c, st: [] };
      pts.forEach(function (p) {
        var x = fx ? 5 - p[0] : p[0], y = fy ? 4 - p[1] : p[1], c = x + ',' + y, s = parPoint[c];
        if (!s) { s = parPoint[c] = { id: R.st.length, x: x, y: y, nom: '', l: [] }; R.st.push(s); R.adj.push([]); }
        s.l.push(k); L.st.push(s.id);
      });
      R.li.push(L);
    });
    R.st.forEach(function (s) { s.nom = s.l.length > 1 ? courts.pop() : longs.pop(); });
    R.li.forEach(function (L) {
      for (var i = 1; i < L.st.length; i++) {
        var a = L.st[i - 1], b = L.st[i], e = R.ar.length;
        R.ar.push({ a: a, b: b, l: L.id, min: ent(2, 6, rnd) });
        R.adj[a].push({ v: b, l: L.id, e: e }); R.adj[b].push({ v: a, l: L.id, e: e });
        R.cle[Math.min(a, b) + '-' + Math.max(a, b)] = e;
      }
    });
    return R;
  };
  M.entre = function (R, a, b) { var e = R.cle[Math.min(a, b) + '-' + Math.max(a, b)]; return e === undefined ? -1 : e; };

  // Le meilleur chemin de a à b (Dijkstra sur les couples station + ligne d'arrivée).
  // mode 'pas' : le moins de stations (puis le moins de changements) ; 'min' : le moins de minutes (puis de stations) ;
  // 'chg' : le moins de changements de ligne (puis de stations) ; 'tot' : minutes et changements, « pen » minutes chacun. coupe : numéro d'un tronçon fermé.
  M.chemin = function (R, a, b, mode, coupe, pen) {
    var nL = R.li.length + 1, n = R.st.length * nL, cout = [], d1 = [], d2 = [], d3 = [], avant = [], fait = [], i, u, v, best, fin = -1;
    for (i = 0; i < n; i++) { cout.push(Infinity); avant.push(-1); fait.push(false); d1.push(0); d2.push(0); d3.push(0); }
    u = a * nL + nL - 1; cout[u] = 0;
    for (;;) {
      best = Infinity; u = -1;
      for (i = 0; i < n; i++) if (!fait[i] && cout[i] < best) { best = cout[i]; u = i; }
      if (u < 0) break;
      fait[u] = true;
      var s = Math.floor(u / nL), l = u % nL;
      if (s === b) { fin = u; break; }
      R.adj[s].forEach(function (x) {
        if (x.e === coupe) return;
        var chg = (l !== nL - 1 && l !== x.l) ? 1 : 0, m = R.ar[x.e].min;
        var c = mode === 'pas' ? 1000 + chg : mode === 'min' ? m * 1000 + 1 : mode === 'tot' ? (m + chg * pen) * 1000 + 1 : chg * 1000 + 1;
        v = x.v * nL + x.l;
        if (cout[u] + c < cout[v]) { cout[v] = cout[u] + c; avant[v] = u; d1[v] = d1[u] + 1; d2[v] = d2[u] + m; d3[v] = d3[u] + chg; }
      });
    }
    if (fin < 0) return null;
    var ch = []; for (u = fin; u >= 0; u = avant[u]) ch.unshift(Math.floor(u / nL));
    return { ch: ch, pas: d1[fin], min: d2[fin], chg: d3[fin] };
  };
  // Ce que vaut un chemin proposé : valide (stations voisines, pas deux fois la même, pas de tronçon fermé), stations, minutes, changements.
  M.mesure = function (R, ch, coupe) {
    var r = { ok: ch.length > 0, pas: 0, min: 0, chg: 0, corr: [] }, vu = {}, l = -1, i, e;
    for (i = 0; i < ch.length; i++) {
      if (vu[ch[i]]) r.ok = false; vu[ch[i]] = 1;
      if (i === 0) continue;
      e = M.entre(R, ch[i - 1], ch[i]);
      if (e < 0 || e === coupe) { r.ok = false; continue; }
      r.pas++; r.min += R.ar[e].min;
      if (l >= 0 && R.ar[e].l !== l) { r.chg++; r.corr.push(ch[i - 1]); }
      l = R.ar[e].l;
    }
    return r;
  };
  M.jugeTrajet = function (d, ch) {
    var m = M.mesure(d.R, ch, d.coupe), b = d.meilleur, ok = m.ok && ch[0] === d.de && ch[ch.length - 1] === d.vers, pourquoi = '';
    if (!ok) return { ok: false, m: m, pourquoi: 'Ce chemin ne va pas du départ à l’arrivée.' };
    if (d.but === 'chg') {
      ok = m.chg <= b.chg;
      if (!ok) pourquoi = 'Tu es arrivé, mais en changeant ' + m.chg + ' fois de ligne. On peut y arriver ' + (b.chg === 0 ? 'sans changer de ligne.' : b.chg === 1 ? 'avec une seule correspondance.' : 'avec ' + b.chg + ' correspondances seulement.');
    } else if (d.but === 'tot') {
      var tot = m.min + d.pen * m.chg; ok = tot === b.tot;
      if (!ok) pourquoi = 'Ton trajet dure ' + m.min + ' minutes, plus ' + m.chg + ' × ' + d.pen + ' pour changer de ligne : ' + tot + ' minutes en tout. On peut faire mieux. Cherche encore !';
    } else if (d.but === 'via') {
      var oublis = d.via.filter(function (v) { return ch.indexOf(v) < 0; }).map(function (v) { return d.R.st[v].nom; });
      ok = !oublis.length && m.pas === b.pas;
      if (!ok) pourquoi = oublis.length ? 'Tu es arrivé, mais tu n’es pas passé par ' + oublis.join(' ni par ') + '.' : 'Tu es passé partout, en ' + m.pas + ' arrêts. On peut faire mieux : ' + b.pas + ' arrêts. Cherche encore !';
    } else if (d.but === 'pas') {
      ok = m.pas === b.pas;
      if (!ok) pourquoi = 'Tu es arrivé en ' + m.pas + ' arrêts. Il existe un chemin plus court : en ' + b.pas + ' arrêts. Cherche encore !';
    } else {
      ok = m.min === b.min;
      if (!ok) pourquoi = 'Ton trajet dure ' + m.min + ' minutes. Il existe un chemin plus rapide : ' + b.min + ' minutes. Cherche encore !';
    }
    return { ok: ok, m: m, pourquoi: typo(pourquoi) };
  };

  function nouveauReseau(rnd, vus) {
    var plans = M.PLANS.filter(function (p) { return p.id !== vus.plan; }), p = pris(plans, rnd);
    vus.plan = p.id; return M.reseau(p, rnd);
  }
  function nomL(R, l) { return 'la ligne ' + R.li[l].nom; }
  function nomS(R, s) { return R.st[s].nom; }

  /* ───────── 7 ans : itinéraires ───────── */
  // p : { but: 'chg' | 'pas' | 'min', chg: nombre de correspondances voulu, coupe: vrai pour une ligne coupée }
  M.GEN.trajet = function (rnd, vus, p) {
    for (var essai = 0; essai < 80; essai++) {
      var R = nouveauReseau(rnd, vus), d = defiTrajet(R, rnd, p, essai < 60);
      if (d) return d;
      vus.plan = null;
    }
    throw new Error('trajet introuvable');
  };
  function defiTrajet(R, rnd, p, strict) {
    var n = R.st.length, paires = [], a, b, i;
    for (a = 0; a < n; a++) for (b = 0; b < n; b++) if (a !== b) paires.push([a, b]);
    paires = melange(paires, rnd);
    for (i = 0; i < paires.length; i++) {
      a = paires[i][0]; b = paires[i][1];
      var bp = M.chemin(R, a, b, 'pas'), bc, bm, best = null, coupe, mauvais = null, txt, savoir, A = nomS(R, a), B = nomS(R, b);
      if (bp.pas < (p.minPas || 3) || bp.pas > 8) continue;
      if (p.coupe) {
        var es = melange(bp.ch.slice(1).map(function (s, k) { return M.entre(R, bp.ch[k], s); }), rnd), k, bd = null;
        for (k = 0; k < es.length && !best; k++) { bd = M.chemin(R, a, b, 'pas', es[k]); if (bd && bd.pas > bp.pas && bd.pas <= 9) { best = bd; coupe = es[k]; } }
        if (!best) continue;
        txt = 'Travaux ! La voie est coupée entre ' + nomS(R, R.ar[coupe].a) + ' et ' + nomS(R, R.ar[coupe].b) + '. Trouve le détour le plus court de ' + A + ' à ' + B + '.';
        savoir = 'Bravo ! Avec ce détour, ' + best.pas + ' arrêts au lieu de ' + bp.pas + ' : les voyageurs arrivent quand même.';
      } else if (p.but === 'chg') {
        bc = M.chemin(R, a, b, 'chg'); if (bc.chg !== p.chg || bc.pas > 9) continue;
        best = bc; if (bp.chg > bc.chg) mauvais = bp.ch;
        txt = p.chg === 0 ? 'Va de ' + A + ' à ' + B + ' sans changer de ligne. Touche les stations une par une.'
          : p.chg === 1 ? 'Va de ' + A + ' à ' + B + ' avec une seule correspondance : un seul changement de ligne.'
            : 'Va de ' + A + ' à ' + B + ' avec deux correspondances, pas plus.';
        savoir = '';
      } else if (p.but === 'pas') {
        bc = M.chemin(R, a, b, 'chg'); if (bp.chg < 1 || bp.pas < 4) continue;
        if (strict && bc.pas <= bp.pas) continue;
        best = bp; if (bc.pas > bp.pas) mauvais = bc.ch;
        txt = 'Trouve le chemin le plus court de ' + A + ' à ' + B + ' : celui qui a le moins d’arrêts.';
        savoir = 'Bravo ! ' + bp.pas + ' arrêts : impossible de faire plus court.';
      } else {
        bm = M.chemin(R, a, b, 'min');
        if (strict && bm.pas <= bp.pas) continue;
        if (bm.pas < 3) continue;
        best = bm; if (bp.min > bm.min) mauvais = bp.ch;
        txt = 'Trouve le chemin le plus rapide de ' + A + ' à ' + B + '. Les nombres sont des minutes : additionne-les !';
        savoir = 'Bravo ! ' + bm.min + ' minutes : c’est le plus rapide' + (bm.pas > bp.pas ? ', même s’il a plus d’arrêts.' : '.');
      }
      var d = { t: 'trajet', R: R, de: a, vers: b, but: p.coupe ? 'pas' : p.but, coupe: p.coupe ? coupe : -1, min: p.but === 'min', meilleur: { pas: best.pas, min: best.min, chg: best.chg }, sol: best.ch, mauvais: mauvais };
      if (!savoir) { var corr = M.mesure(R, best.ch, -1).corr.map(function (s) { return nomS(R, s); }); savoir = corr.length ? 'Bravo ! Tu as changé de ligne à ' + corr.join(' puis à ') + '.' : 'Bravo ! Tu es resté sur la même ligne, sans correspondance.'; }
      d.txt = typo(txt); d.savoir = typo(savoir);
      return d;
    }
    return null;
  }

  /* ───────── 7 ans : lire le plan ───────── */
  // p.q : 'terminus', 'corr', 'nieme' (toucher une station) ; 'compte', 'direction' (choisir une réponse)
  M.GEN.plan = function (rnd, vus, p) {
    var R = nouveauReseau(rnd, vus), L = pris(R.li, rnd), d = { R: R }, n = L.st.length, i, j;
    if (p.q === 'terminus') {
      d.t = 'station'; d.bons = [L.st[0], L.st[n - 1]];
      d.txt = 'Touche un terminus de ' + nomL(R, L.id) + ' : c’est la dernière station, tout au bout de la ligne.';
      d.aide = 'Suis ' + nomL(R, L.id) + ' jusqu’au bout : le terminus est la dernière station.';
      d.savoir = 'Oui ! ' + nomL(R, L.id).replace(/^l/, 'L') + ' a deux terminus : ' + nomS(R, L.st[0]) + ' et ' + nomS(R, L.st[n - 1]) + '.';
    } else if (p.q === 'corr') {
      var croise = R.st.filter(function (s) { return s.l.length > 1; }), s = pris(croise, rnd);
      d.t = 'station'; d.bons = R.st.filter(function (x) { return x.l.indexOf(s.l[0]) >= 0 && x.l.indexOf(s.l[1]) >= 0; }).map(function (x) { return x.id; });
      d.txt = 'Touche la station de correspondance entre ' + nomL(R, s.l[0]) + ' et ' + nomL(R, s.l[1]) + ' : là où elles se croisent.';
      d.aide = 'Cherche la station où passent à la fois ' + nomL(R, s.l[0]) + ' et ' + nomL(R, s.l[1]) + '.';
      d.savoir = 'Oui ! À ' + s.nom + ', on peut changer de ligne : c’est une correspondance.';
    } else if (p.q === 'nieme') {
      var sens = rnd() < 0.5, st = sens ? L.st.slice() : L.st.slice().reverse(), k = ent(2, 3, rnd); i = ent(0, n - 1 - k, rnd);
      d.t = 'station'; d.bons = [st[i + k]]; d.marque = [st[i]];
      d.txt = 'Tu montes à ' + nomS(R, st[i]) + ', sur ' + nomL(R, L.id) + ', direction ' + nomS(R, st[n - 1]) + '. Tu descends au ' + M.ORD[k] + ' arrêt : touche cette station.';
      d.aide = 'Pars de ' + nomS(R, st[i]) + ' et compte ' + k + ' arrêts sur ' + nomL(R, L.id) + ', vers ' + nomS(R, st[n - 1]) + '.';
      d.savoir = 'Oui ! ' + k + ' arrêts plus loin, direction ' + nomS(R, st[n - 1]) + ', c’est ' + nomS(R, st[i + k]) + '.';
    } else if (p.q === 'compte') {
      d.t = 'choix'; d.vue = { sorte: 'plan', R: R };
      d.txt = 'Combien de stations compte ' + nomL(R, L.id) + ', d’un terminus à l’autre ?';
      d.rep = [n - 1, n, n + 1].map(function (v) { return { mot: String(v), ok: v === n, aide: 'Compte chaque rond sur ' + nomL(R, L.id) + ', sans oublier les terminus.' }; });
      d.savoir = 'Oui ! ' + nomL(R, L.id).replace(/^l/, 'L') + ' compte ' + n + ' stations.';
    } else {
      i = ent(0, n - 3, rnd); j = ent(i + 2, n - 1, rnd); var aller = rnd() < 0.5, de = aller ? L.st[i] : L.st[j], vers = aller ? L.st[j] : L.st[i], bon = aller ? L.st[n - 1] : L.st[0], autre = aller ? L.st[0] : L.st[n - 1];
      if (vers === bon && n > 3) { /* la destination est le terminus : la question reste juste */ }
      d.t = 'choix'; d.vue = { sorte: 'plan', R: R, marque: [de], but: vers };
      d.txt = 'Sur ' + nomL(R, L.id) + ', tu vas de ' + nomS(R, de) + ' à ' + nomS(R, vers) + '. Quelle direction prends-tu ?';
      d.rep = melange([{ mot: 'Direction ' + nomS(R, bon), ok: true }, { mot: 'Direction ' + nomS(R, autre), ok: false, aide: 'Vers ' + nomS(R, autre) + ', tu t’éloignes ! La direction, c’est le terminus vers lequel roule la rame.' }], rnd);
      d.savoir = 'Oui ! La direction, c’est le nom du terminus vers lequel roule la rame : ici ' + nomS(R, bon) + '.';
    }
    return finir(d);
  };

  /* ───────── 7 ans : la fiche horaire ───────── */
  M.GEN.fiche = function (rnd, vus, p) {
    var pasT = pris([10, 12, 15, 20], rnd), h0 = ent(7, 17, rnd) * 60 + ent(0, pasT / (pasT === 12 ? 4 : 5) - 1, rnd) * (pasT === 12 ? 4 : 5), T = [], i;
    for (i = 0; i < 8; i++) T.push(h0 + i * pasT);
    var coul = pris(COULS, rnd), st = pris(LONGS, rnd), dir = pris(COURTS, rnd);
    var d = { t: 'choix', vue: { sorte: 'fiche', station: st, dir: dir, coul: coul, T: T } }, k = ent(1, 5, rnd), now = T[k] - ent(2, pasT - 2, rnd);
    function h(v) { return { mot: hm(v) }; }
    if (p.q === 'prochain') {
      d.vue.now = now;
      d.txt = 'Il est ' + hm(now) + '. À quelle heure passe le prochain métro ?';
      d.rep = [T[k - 1], T[k], T[k + 1]].map(function (v) { var r = h(v); r.ok = v === T[k]; r.aide = v < now ? 'À ' + hm(v) + ', il est déjà passé : il est ' + hm(now) + ' !' : 'Il y en a un plus tôt, juste après ' + hm(now) + '.'; return r; });
      d.savoir = 'Oui ! Le premier horaire après ' + hm(now) + ', c’est ' + hm(T[k]) + '.';
    } else if (p.q === 'attente') {
      var att = T[k] - now, faux = sansDoublon([now - T[k - 1], pasT, att + 5, att + 2, att + 10].filter(function (v) { return v !== att && v > 0; })).slice(0, 2);
      d.vue.now = now;
      d.txt = 'Il est ' + hm(now) + '. Combien de minutes vas-tu attendre le prochain métro ?';
      d.rep = [att].concat(faux).sort(function (x, y) { return x - y; }).map(function (v) { return { mot: v + ' min', ok: v === att, aide: 'Le prochain passe à ' + hm(T[k]) + '. Compte les minutes de ' + hm(now) + ' à ' + hm(T[k]) + '.' }; });
      d.savoir = 'Oui ! De ' + hm(now) + ' à ' + hm(T[k]) + ', il y a ' + pl(att, 'minute') + '.';
    } else if (p.q === 'frequence') {
      d.txt = 'Regarde bien la fiche. Un métro passe toutes les combien de minutes ?';
      var choix = melange([10, 12, 15, 20].filter(function (v) { return v !== pasT; }), rnd).slice(0, 2).concat([pasT]).sort(function (x, y) { return x - y; });
      d.rep = choix.map(function (v) { return { mot: v + ' min', ok: v === pasT, aide: 'Compare deux horaires qui se suivent : de ' + hm(T[0]) + ' à ' + hm(T[1]) + ', combien de minutes ?' }; });
      d.savoir = 'Oui ! De ' + hm(T[0]) + ' à ' + hm(T[1]) + ', puis à ' + hm(T[2]) + ' : un métro toutes les ' + pasT + ' minutes.';
    } else {
      var lim = (Math.floor(T[2] / 60) + 1) * 60, der = T.filter(function (v) { return v < lim; }).pop(), j = T.indexOf(der);
      if (j < 1 || j > 6) { lim = T[4] + 3; der = T[4]; j = 4; }
      d.vue.limite = lim;
      d.txt = 'Tu dois partir avant ' + hm(lim) + '. Quel est le dernier métro que tu peux prendre ?';
      d.rep = [T[j - 1], T[j], T[j + 1]].map(function (v) { var r = h(v); r.ok = v === der; r.aide = v >= lim ? 'À ' + hm(v) + ', il est trop tard : il faut partir avant ' + hm(lim) + '.' : 'Tu peux en prendre un plus tard, toujours avant ' + hm(lim) + '.'; return r; });
      d.savoir = 'Oui ! ' + hm(der) + ' est le dernier horaire avant ' + hm(lim) + '.';
    }
    return finir(d);
  };

  /* ───────── 7 ans : durée du trajet, heure d'arrivée ───────── */
  M.GEN.duree = function (rnd, vus, p) {
    var d = { t: 'choix' }, dur, dep, arr, faux;
    if (p.q === 'duree') {
      dur = ent(2, 8, rnd) * 5; dep = ent(7, 18, rnd) * 60 + ent(0, Math.floor((55 - dur) / 5), rnd) * 5; arr = dep + dur;
      d.vue = { sorte: 'billet', dep: hm(dep), arr: hm(arr), dur: '?' };
      d.txt = 'Départ à ' + hm(dep) + ', arrivée à ' + hm(arr) + '. Combien de temps dure le trajet ?';
      faux = melange([dur - 5, dur + 5, dur + 10, dur - 10].filter(function (v) { return v > 0; }), rnd).slice(0, 2);
      d.rep = [dur].concat(faux).sort(function (x, y) { return x - y; }).map(function (v) { return { mot: v + ' min', ok: v === dur, aide: 'Compte de 5 en 5 de ' + hm(dep) + ' jusqu’à ' + hm(arr) + '.' }; });
      d.savoir = 'Oui ! De ' + hm(dep) + ' à ' + hm(arr) + ', le trajet dure ' + dur + ' minutes.';
    } else if (p.q === 'arrivee') {
      dur = ent(2, 7, rnd) * 5;
      if (p.passe) { var mm = ent(8, 11, rnd) * 5; if (mm + dur < 65) dur = 65 - mm + ent(0, 2, rnd) * 5; dep = ent(7, 18, rnd) * 60 + mm; }
      else dep = ent(7, 18, rnd) * 60 + ent(0, Math.floor((55 - dur) / 5), rnd) * 5;
      arr = dep + dur;
      d.vue = { sorte: 'billet', dep: hm(dep), dur: dur + ' min', arr: '?' };
      d.txt = 'Tu pars à ' + hm(dep) + '. Le trajet dure ' + dur + ' minutes. À quelle heure arrives-tu ?';
      d.rep = [{ mot: hm(arr), ok: true }];
      if (p.passe) d.rep.push({ mot: Math.floor(dep / 60) + ' h ' + (dep % 60 + dur), aide: 'Une heure n’a que 60 minutes ! Après ' + Math.floor(dep / 60) + ' h 59, on passe à ' + (Math.floor(dep / 60) + 1) + ' h 00.' });
      else d.rep.push({ mot: hm(arr - 5), aide: 'Ajoute bien les ' + dur + ' minutes à ' + hm(dep) + '.' });
      d.rep.push({ mot: hm(arr + 10), aide: 'C’est trop tard : ajoute seulement ' + dur + ' minutes à ' + hm(dep) + '.' });
      d.rep = melange(d.rep, rnd);
      d.savoir = 'Oui ! ' + hm(dep) + ' plus ' + dur + ' minutes, cela fait ' + hm(arr) + '.';
    } else {
      var n = ent(4, 5, rnd), noms = melange(COURTS.concat(LONGS), rnd).slice(0, n), mins = [], i, a = 0, b = n - 1, coul = pris(COULS, rnd);
      for (i = 0; i < n - 1; i++) mins.push(ent(2, 6, rnd));
      if (n === 5 && rnd() < 0.5) { if (rnd() < 0.5) a = 1; else b = 3; }
      dur = 0; for (i = a; i < b; i++) dur += mins[i];
      d.vue = { sorte: 'ruban', noms: noms, mins: mins, coul: coul, a: a, b: b };
      if (p.q === 'ruban') {
        d.txt = 'Combien de minutes faut-il pour aller de ' + noms[a] + ' à ' + noms[b] + ' ?';
        faux = melange([dur - 1, dur + 1, dur + 2, dur - 2], rnd).slice(0, 2);
        d.rep = [dur].concat(faux).sort(function (x, y) { return x - y; }).map(function (v) { return { mot: v + ' min', ok: v === dur, aide: 'Additionne les minutes entre les stations : ' + mins.slice(a, b).join(' + ') + '.' }; });
        d.savoir = 'Oui ! ' + mins.slice(a, b).join(' + ') + ' = ' + dur + ' minutes.';
      } else {
        dep = ent(7, 18, rnd) * 60 + ent(0, 7, rnd) * 5; arr = dep + dur; d.vue.dep = hm(dep);
        d.txt = 'Tu pars de ' + noms[a] + ' à ' + hm(dep) + '. À quelle heure arrives-tu à ' + noms[b] + ' ?';
        d.rep = melange([{ mot: hm(arr), ok: true }, { mot: hm(arr + 2), aide: 'Additionne d’abord les minutes du trajet : ' + mins.slice(a, b).join(' + ') + '.' }, { mot: hm(arr - mins[a]), aide: 'N’oublie aucun tronçon : ' + mins.slice(a, b).join(' + ') + ' minutes en tout.' }], rnd);
        d.savoir = 'Oui ! Le trajet dure ' + dur + ' minutes : ' + hm(dep) + ' plus ' + dur + ' minutes, cela fait ' + hm(arr) + '.';
      }
    }
    return finir(d);
  };

  /* ───────── 7 ans : au guichet ───────── */
  var TARIFS = [{ enfant: 1, adulte: 2, carnet: 8 }, { enfant: 2, adulte: 3, carnet: 15 }, { enfant: 1, adulte: 3, carnet: 7 }];
  var FAMILLES = [['renard', 'la famille Renard'], ['lapin', 'la famille Lapin'], ['ours', 'la famille Ours'], ['souris', 'la famille Souris'], ['chat', 'la famille Chat'], ['pingouin', 'la famille Pingouin']];
  M.TARIFS = TARIFS;
  function articles(t, carnet) {
    var a = [{ id: 'enfant', nom: 'Billet enfant', prix: t.enfant, vaut: { enfant: 1 }, max: 14 }, { id: 'adulte', nom: 'Billet adulte', prix: t.adulte, vaut: { adulte: 1 }, max: 6 }];
    if (carnet) a.push({ id: 'carnet', nom: 'Carnet de 10 billets enfant', prix: t.carnet, vaut: { enfant: 10 }, max: 2 });
    return a;
  }
  // le panier le moins cher qui donne exactement les billets demandés (on essaie tout)
  M.panierMin = function (d) {
    var A = d.articles, best = null;
    (function essai(i, n) {
      if (i === A.length) {
        var c = M.panierVaut(d, n);
        if (c.enfant === (d.demande.enfant || 0) && c.adulte === (d.demande.adulte || 0) && (!best || c.cout < best.cout)) best = { cout: c.cout, n: n.slice() };
        return;
      }
      for (var k = 0; k <= A[i].max; k++) { n[i] = k; essai(i + 1, n); }
    })(0, []);
    return best;
  };
  M.panierVaut = function (d, n) {
    var r = { enfant: 0, adulte: 0, cout: 0 };
    d.articles.forEach(function (a, i) { var k = n[i] || 0; r.cout += k * a.prix; r.enfant += k * (a.vaut.enfant || 0); r.adulte += k * (a.vaut.adulte || 0); });
    return r;
  };
  M.GEN.guichet = function (rnd, vus, p) {
    var t = vus.tarif || (vus.tarif = pris(TARIFS, rnd)), f = pris(FAMILLES.filter(function (x) { return x[0] !== vus.fam; }), rnd), d = {}, a = ent(1, 2, rnd), e = ent(1, 3, rnd), prix = a * t.adulte + e * t.enfant, qui;
    vus.fam = f[0];
    qui = pl(a, 'adulte') + ' et ' + pl(e, 'enfant');
    if (p.q === 'panier') {
      d = { t: 'panier', articles: articles(t, false), demande: { adulte: a, enfant: e }, fam: f[0] };
      d.txt = 'Voici ' + f[1] + ' : ' + qui + '. Prépare leurs billets, puis valide.';
      d.savoir = 'Oui ! ' + pl(a, 'billet adulte', 'billets adulte') + ' et ' + pl(e, 'billet enfant', 'billets enfant') + ' : ' + prix + ' € en tout.';
    } else if (p.q === 'prix') {
      d = { t: 'choix', vue: { sorte: 'tarifs', tarif: t, fam: f[0], adulte: a, enfant: e } };
      d.txt = 'Pour ' + f[1] + ' : ' + qui + '. Combien coûtent tous les billets ?';
      d.rep = sansDoublon([prix, prix + 1, prix - 1, a * t.enfant + e * t.adulte, prix + 2]).filter(function (v) { return v > 0; }).slice(0, 3).sort(function (x, y) { return x - y; }).map(function (v) {
        return { mot: v + ' €', ok: v === prix, aide: pl(a, 'adulte') + ' à ' + t.adulte + ' €, ' + pl(e, 'enfant') + ' à ' + t.enfant + ' € : calcule chaque groupe, puis additionne.' };
      });
      d.savoir = 'Oui ! ' + a * t.adulte + ' € pour les adultes, ' + e * t.enfant + ' € pour les enfants : ' + prix + ' € en tout.';
    } else if (p.q === 'rendu') {
      var donne = prix < 5 ? 5 : prix < 10 ? 10 : 20; if (donne === prix) donne = prix < 10 ? 10 : 20;
      var rendu = donne - prix;
      d = { t: 'choix', vue: { sorte: 'caisse', prix: prix, donne: donne } };
      d.txt = 'Les billets coûtent ' + prix + ' €. Tu donnes ' + (donne === 5 ? 'un billet de 5 €' : donne === 10 ? 'un billet de 10 €' : 'un billet de 20 €') + '. Combien te rend-on ?';
      d.rep = sansDoublon([rendu, rendu + 1, rendu - 1, rendu + 2]).filter(function (v) { return v > 0; }).slice(0, 3).sort(function (x, y) { return x - y; }).map(function (v) {
        return { mot: v + ' €', ok: v === rendu, aide: 'Pars de ' + prix + ' € et compte jusqu’à ' + donne + ' €.' };
      });
      d.savoir = 'Oui ! ' + donne + ' € moins ' + prix + ' €, on te rend ' + rendu + ' €.';
    } else if (p.q === 'carnet') {
      d = { t: 'choix', vue: { sorte: 'tarifs', tarif: t, carnet: true } };
      d.txt = 'Tu vas prendre le métro 10 fois. Qu’est-ce qui coûte le moins cher ?';
      d.rep = melange([{ mot: '10 billets enfant : ' + 10 * t.enfant + ' €', aide: 'Compare : ' + 10 * t.enfant + ' € ou ' + t.carnet + ' € ?' }, { mot: '1 carnet de 10 : ' + t.carnet + ' €', ok: true }], rnd);
      d.savoir = 'Oui ! Avec le carnet, tu économises ' + (10 * t.enfant - t.carnet) + ' € : ici, acheter dix billets d’un coup coûte moins cher.';
    } else {
      e = ent(11, 13, rnd);
      d = { t: 'panier', articles: articles(t, true), demande: { adulte: 0, enfant: e }, classe: e };
      d.txt = 'La classe part en sortie : il faut ' + e + ' billets enfant, pas un de plus. Prépare les billets en payant le moins cher possible !';
      var m = M.panierMin(d);
      d.savoir = 'Oui ! Un carnet et ' + pl(e - 10, 'billet') + ' : ' + m.cout + ' € au lieu de ' + e * t.enfant + ' €.';
    }
    d.tarif = t;
    return finir(d);
  };

  /* ───────── 7 ans : construire sa ligne ───────── */
  var LIEUX = [{ id: 'ecole', le: 'l’école' }, { id: 'parc', le: 'le parc' }, { id: 'piscine', le: 'la piscine' }, { id: 'marche', le: 'le marché' }, { id: 'zoo', le: 'le zoo' }];
  M.LIEUX = LIEUX;
  // le plus court chemin simple (sans repasser par une case) qui part du dépôt et touche tous les lieux : recherche en profondeur, longueur croissante
  M.batirMin = function (d) {
    var W = d.W, H = d.H, mur = {}, lieu = {}, tout = (1 << d.lieux.length) - 1, vu = {}, sol = null, L;
    d.lacs.forEach(function (c) { mur[c[0] + ',' + c[1]] = 1; });
    d.lieux.forEach(function (l, i) { lieu[l.x + ',' + l.y] = 1 << i; });
    function loin(x, y, m) { var r = 0; d.lieux.forEach(function (l, i) { if (!(m & (1 << i))) r = Math.max(r, Math.abs(l.x - x) + Math.abs(l.y - y)); }); return r; }
    function va(x, y, m, ch) {
      if (m === tout) { sol = ch.slice(); return true; }
      if (ch.length - 1 + loin(x, y, m) > L) return false;
      var D = [[1, 0], [0, 1], [-1, 0], [0, -1]], i, nx, ny, k;
      for (i = 0; i < 4; i++) {
        nx = x + D[i][0]; ny = y + D[i][1]; k = nx + ',' + ny;
        if (nx < 0 || ny < 0 || nx >= W || ny >= H || mur[k] || vu[k]) continue;
        vu[k] = 1; ch.push([nx, ny]);
        if (va(nx, ny, m | (lieu[k] || 0), ch)) return true;
        ch.pop(); vu[k] = 0;
      }
      return false;
    }
    for (L = 1; L <= 16; L++) { vu = {}; vu[d.depot[0] + ',' + d.depot[1]] = 1; if (va(d.depot[0], d.depot[1], 0, [d.depot])) return { rails: L, ch: sol }; }
    return null;
  };
  // le plus court parcours si l'on avait le droit de repasser par une case (parcours en largeur sur case + lieux déjà reliés)
  M.batirBorne = function (d) {
    var mur = {}, lieu = {}, tout = (1 << d.lieux.length) - 1, vu = {}, f = [[d.depot[0], d.depot[1], 0, 0]], e, i, x, y, m, D = [[1, 0], [0, 1], [-1, 0], [0, -1]];
    d.lacs.forEach(function (c) { mur[c[0] + ',' + c[1]] = 1; });
    d.lieux.forEach(function (l, k) { lieu[l.x + ',' + l.y] = 1 << k; });
    vu[d.depot[0] + ',' + d.depot[1] + ',0'] = 1;
    while (f.length) {
      e = f.shift(); if (e[2] === tout) return e[3];
      for (i = 0; i < 4; i++) {
        x = e[0] + D[i][0]; y = e[1] + D[i][1];
        if (x < 0 || y < 0 || x >= d.W || y >= d.H || mur[x + ',' + y]) continue;
        m = e[2] | (lieu[x + ',' + y] || 0);
        if (vu[x + ',' + y + ',' + m]) continue;
        vu[x + ',' + y + ',' + m] = 1; f.push([x, y, m, e[3] + 1]);
      }
    }
    return Infinity;
  };
  M.jugeBatir = function (d, ch) {
    var vu = {}, ok = ch.length > 0 && ch[0][0] === d.depot[0] && ch[0][1] === d.depot[1], i, manque;
    for (i = 0; i < ch.length; i++) {
      var k = ch[i][0] + ',' + ch[i][1];
      if (vu[k] || ch[i][0] < 0 || ch[i][1] < 0 || ch[i][0] >= d.W || ch[i][1] >= d.H) ok = false;
      if (d.lacs.some(function (c) { return c[0] === ch[i][0] && c[1] === ch[i][1]; })) ok = false;
      if (i && Math.abs(ch[i][0] - ch[i - 1][0]) + Math.abs(ch[i][1] - ch[i - 1][1]) !== 1) ok = false;
      vu[k] = 1;
    }
    manque = d.lieux.filter(function (l) { return !vu[l.x + ',' + l.y]; });
    return { valide: ok, rails: ch.length - 1, manque: manque, ok: ok && !manque.length && ch.length - 1 <= d.budget };
  };
  M.GEN.batir = function (rnd, vus, p) {
    for (var essai = 0; essai < 200; essai++) {
      var W = 6, H = 4, cases = [], x, y;
      for (x = 0; x < W; x++) for (y = 0; y < H; y++) cases.push([x, y]);
      cases = melange(cases, rnd);
      var lieux = melange(LIEUX, rnd).slice(0, p.lieux).map(function (l, i) { return { id: l.id, le: l.le, x: cases[i + 1][0], y: cases[i + 1][1] }; });
      var d = { t: 'batir', W: W, H: H, depot: cases[0], lieux: lieux, lacs: cases.slice(p.lieux + 1, p.lieux + 1 + (p.lacs || 0)), budget: 0 };
      var borne = M.batirBorne(d); if (borne < p.min || borne > p.max) continue;
      var m = M.batirMin(d);
      if (!m || m.rails !== borne) continue;      // pas de défi où il faudrait un cul-de-sac : la ligne se trace d'un seul trait
      d.min = m.rails; d.budget = m.rails + (p.marge || 0); d.sol = m.ch;
      var noms = lieux.map(function (l) { return l.le; });
      d.txt = 'Construis ta ligne ! Pars du dépôt et relie ' + noms.slice(0, -1).join(', ') + ' et ' + noms[noms.length - 1] + '. Tu as ' + d.budget + ' rails' + (d.lacs.length ? ' et il faut contourner l’eau.' : '.');
      d.savoir = 'Bravo ! Ta ligne relie tous les lieux avec ' + (p.marge ? 'ton budget de ' + d.budget + ' rails.' : 'seulement ' + d.budget + ' rails : pas un de trop.');
      return finir(d);
    }
    throw new Error('ligne introuvable');
  };

  /* ───────── 7 ans : le régulateur ───────── */
  // Une ligne en boucle de N stations, K rames qui avancent d'une station par tour. Une rame retenue reste en station.
  // Une rame en arrêt prolongé (beaucoup de voyageurs) ne bouge pas. Deux rames à moins de 2 stations : elles se rattrapent, c'est perdu.
  // Gagné quand toutes les rames sont à la même distance (N / K) pendant « tenir » tours de suite.
  M.regulDebut = function (d) { return { pos: d.pos.slice(), t: 0, calme: 0 }; };
  M.regulArret = function (d, i, t) { return d.arrets.some(function (a) { return a.r === i && t >= a.debut && (t - a.debut) % a.periode < a.dur; }); };
  M.regulEcarts = function (d, S) { return S.pos.map(function (p, i) { return ((S.pos[(i + 1) % d.K] - p) % d.N + d.N) % d.N; }); };
  M.regulTour = function (d, S, retenues) {
    var pos = S.pos.map(function (p, i) { return retenues[i] || M.regulArret(d, i, S.t) ? p : p + 1; });
    var N = { pos: pos, t: S.t + 1, calme: 0 }, e = M.regulEcarts(d, N), cible = d.N / d.K;
    N.faute = e.some(function (x) { return x < 2; });
    N.calme = e.every(function (x) { return x === cible; }) ? S.calme + 1 : 0;
    N.gagne = !N.faute && N.calme >= d.tenir;
    return N;
  };
  // le bon réflexe : retenir toute rame trop proche de celle qui la précède
  M.regulConseil = function (d, S) { var cible = d.N / d.K; return M.regulEcarts(d, S).map(function (e) { return e < cible; }); };
  M.GEN.regul = function (rnd, vus, p) {
    var d = { t: 'regul', N: p.N, K: p.K, tenir: 3, pos: [], arrets: [], couls: melange(COULS, rnd).slice(0, p.K) }, i, depart = ent(0, p.N - 1, rnd);
    for (i = 0; i < p.K; i++) d.pos.push(depart + i * 2);
    if (p.arrets) for (var essai = 0; essai < 30; essai++) {
      d.arrets = []; for (i = 0; i < p.arrets; i++) d.arrets.push({ r: p.K - 1 - i, debut: 1 + i * 5, dur: 2, periode: 12 + ent(0, 2, rnd) + i });
      var S = M.regulDebut(d); while (S.t < 60 && !S.gagne && !S.faute) S = M.regulTour(d, S, M.regulConseil(d, S));      // on garde un tirage où le bon réflexe gagne en moins de soixante tours
      if (S.gagne) break;
    }
    d.txt = p.arrets ? 'Attention, certaines rames s’arrêtent longtemps : beaucoup de voyageurs montent ! Retiens les rames qui suivent pour qu’elles ne se rattrapent pas, et espace-les bien.'
      : 'Les rames se suivent de trop près ! Touche une rame pour la retenir en station, touche-la encore pour la laisser repartir. Espace-les : la même distance entre toutes.';
    d.savoir = 'Bravo, régulateur ! Les rames sont bien espacées : personne n’attend trop longtemps sur le quai.';
    return finir(d);
  };

  /* ───────── 4 ans ───────── */
  var TRANSPORTS = [{ id: 'bus', le: 'le bus', bruit: 'Le bus klaxonne : pouet pouet !' }, { id: 'metro', le: 'le métro', bruit: 'Le métro file dans le tunnel et sonne avant de fermer ses portes.' }, { id: 'tram', le: 'le tramway', bruit: 'Le tramway fait ding ding avec sa cloche.' },
    { id: 'velo', le: 'le vélo', bruit: 'Le vélo fait dring dring avec sa sonnette.' }, { id: 'bateau', le: 'le bateau', bruit: 'Le bateau fait tuuut avec sa corne.' }];
  var DEVINETTES = [{ q: 'Lequel flotte sur l’eau ?', ok: 'bateau', su: 'Oui ! Le bateau flotte sur l’eau.' }, { q: 'Lequel avance quand on pédale ?', ok: 'velo', su: 'Oui ! Sur le vélo, on pédale pour avancer.' },
    { q: 'Lequel roule sous la terre, dans un tunnel ?', ok: 'metro', su: 'Oui ! Le métro roule presque toujours sous la terre, dans des tunnels.' }, { q: 'Lequel roule sur la route, avec de gros pneus et plein de voyageurs ?', ok: 'bus', su: 'Oui ! Le bus roule sur la route avec ses gros pneus.' },
    { q: 'Lequel roule dans la rue, sur des rails, accroché à un fil ?', ok: 'tram', su: 'Oui ! Le tramway roule dans la rue, sur ses rails.' }];
  M.TRANSPORTS = TRANSPORTS; M.DEVINETTES = DEVINETTES;
  function transport(id) { return TRANSPORTS.filter(function (t) { return t.id === id; })[0]; }
  M.GEN.transport = function (rnd, vus, p) {
    vus.tr = vus.tr || {};
    var d = { t: 'choix' }, libres, bon, autres;
    if (p.q === 'devinette') {
      libres = DEVINETTES.filter(function (x) { return !vus.tr['d' + x.ok]; }); var dv = pris(libres, rnd); vus.tr['d' + dv.ok] = 1;
      bon = transport(dv.ok); d.txt = dv.q; d.savoir = dv.su;
    } else {
      libres = TRANSPORTS.filter(function (x) { return !vus.tr[p.q + x.id]; }); bon = pris(libres, rnd); vus.tr[p.q + bon.id] = 1;
      if (p.q === 'son') { d.son = bon.id; d.vue = { sorte: 'son', son: bon.id }; d.txt = 'Écoute bien. Qui fait ce bruit ?'; d.savoir = 'Oui ! ' + bon.bruit; }
      else { d.txt = 'Touche ' + bon.le + '.'; d.savoir = 'Oui ! Voilà ' + bon.le + '.'; }
    }
    autres = melange(TRANSPORTS.filter(function (x) { return x.id !== bon.id; }), rnd).slice(0, p.n ? p.n - 1 : 2);
    d.rep = melange([bon].concat(autres), rnd).map(function (t) { return { img: t.id, mot: t.le.replace(/^l[ea] /, ''), ok: t.id === bon.id, aide: 'Ça, c’est ' + t.le + '. ' + (p.q === 'son' ? 'Écoute encore !' : 'Cherche encore !') }; });
    return finir(d);
  };

  // suivre une ligne du doigt : n lignes qui se croisent, de la gauche vers la droite, cinq arrêts chacune
  M.GEN.suivre = function (rnd, vus, p) {
    var n = p.n, C = 5, couls = melange(COULS4, rnd).slice(0, n), icones = melange(ICONES, rnd).slice(0, n), d, essai, i, c;
    for (essai = 0; essai < 100; essai++) {
      var rang = melange(couls.map(function (x, k) { return k; }), rnd), lignes = couls.map(function (x, k) { return { coul: x, icone: icones[k], rangs: [rang[k]] }; }), croix = 0;
      for (c = 1; c < C; c++) {
        if (c < C - 1 && rnd() < 0.75) { var r = ent(0, n - 2, rnd), a = rang.indexOf(r), b = rang.indexOf(r + 1); rang[a] = r + 1; rang[b] = r; croix++; }
        for (i = 0; i < n; i++) lignes[i].rangs.push(rang[i]);
      }
      var cible = ent(0, n - 1, rnd), bouge = sansDoublon(lignes[cible].rangs).length;
      if (croix < p.croix || bouge < 2) continue;
      d = { t: 'suivre', lignes: lignes, cible: cible };
      d.txt = 'Suis la ligne ' + couls[cible].id + ' avec ton doigt, d’arrêt en arrêt, jusqu’au bout.';
      d.savoir = 'Bravo ! La ligne ' + couls[cible].id + ' arrive à la station ' + icones[cible].de + '.';
      return finir(d);
    }
    throw new Error('lignes introuvables');
  };

  // monter dans la bonne rame : par sa couleur, puis par l'image de sa destination
  M.GEN.rame = function (rnd, vus, p) {
    var n = p.n || 3, couls = melange(COULS4, rnd).slice(0, n), icones = melange(ICONES, rnd).slice(0, n), k = ent(0, n - 1, rnd), d = { t: 'choix' };
    if (p.q === 'icone') {
      d.vue = { sorte: 'panneau', icone: icones[k].id };
      d.txt = 'Pistache va à la station ' + icones[k].de + '. Touche la rame qui porte la même image.';
      d.savoir = 'Oui ! Cette rame va à la station ' + icones[k].de + '.';
      d.rep = couls.map(function (c, i) { return { img: 'rame', coul: c.c, icone: icones[i].id, mot: 'Station ' + icones[i].de, sansMot: true, ok: i === k, aide: 'Cette rame va à la station ' + icones[i].de + '. Cherche l’image de la station ' + icones[k].de + '.' }; });
    } else {
      d.vue = { sorte: 'panneau', coul: couls[k].c };
      d.txt = 'Pistache prend la ligne ' + couls[k].id + '. Touche la rame ' + couls[k].id + ' pour monter.';
      d.savoir = 'Oui ! La rame ' + couls[k].id + ' roule sur la ligne ' + couls[k].id + '.';
      d.rep = couls.map(function (c, i) { return { img: 'rame', coul: c.c, mot: 'Rame ' + c.id, sansMot: true, ok: i === k, aide: 'Cette rame est ' + c.id + '. Cherche la rame ' + couls[k].id + '.' }; });
    }
    return finir(d);
  };

  // compter les arrêts
  M.GEN.arrets = function (rnd, vus, p) {
    var total = p.total || 6, n = pris(p.n.filter(function (x) { return x !== vus.arret; }), rnd), icones = melange(ICONES, rnd).slice(0, total), d;
    vus.arret = n;
    d = { t: 'arrets', n: n, total: total, icones: icones, coul: pris(COULS4, rnd), voix: !!p.voix };
    d.txt = 'Descends au ' + M.ORD[n] + ' arrêt. Appuie sur la flèche pour rouler et compte les arrêts. Puis appuie sur la porte pour descendre.';
    d.savoir = 'Bravo ! ' + ['', 'Un', 'Un, deux', 'Un, deux, trois', 'Un, deux, trois, quatre', 'Un, deux, trois, quatre, cinq'][n] + ' : tu descends à la station ' + icones[n - 1].de + '.';
    return finir(d);
  };

  // les voyageurs : un par siège, autant que de sièges
  M.GEN.wagons = function (rnd, vus, p) {
    var s = pris(p.sieges.filter(function (x) { return x !== vus.sieges; }), rnd), deja = p.deja ? ent(1, s - 2, rnd) : 0, libre = s - deja, q = libre + ent(1, 2, rnd), tous = [], i, d;
    vus.sieges = s;
    tous = melange(melange(ANIMAUX, rnd).concat(melange(ANIMAUX, rnd)).slice(0, deja + q), rnd);
    d = { t: 'wagons', sieges: s, deja: tous.slice(0, deja), quai: tous.slice(deja), coul: pris(COULS4, rnd) };
    d.txt = deja ? 'Il reste des sièges vides dans le wagon. Touche les voyageurs pour les faire monter : un par siège ! Puis appuie sur Départ.' : 'Le wagon a ' + s + ' sièges. Touche les voyageurs pour les faire monter : un par siège ! Puis appuie sur Départ.';
    d.savoir = 'Bravo ! ' + s + ' sièges, ' + s + ' voyageurs : autant de voyageurs que de sièges.';
    return finir(d);
  };

  // le ticket et les bons gestes
  var GESTES = [{ img: 'gPorte', mot: 'Je laisse descendre les voyageurs avant de monter.', bac: 'oui' }, { img: 'gBarre', mot: 'Je me tiens bien à la barre.', bac: 'oui' }, { img: 'gCoeur', mot: 'Je laisse mon siège à une personne fatiguée.', bac: 'oui' },
    { img: 'ticket', mot: 'Je composte mon ticket.', bac: 'oui' }, { img: 'gChut', mot: 'Je parle doucement.', bac: 'oui' }, { img: 'gMain', mot: 'Je donne la main à un adulte sur le quai.', bac: 'oui' },
    { img: 'gPousse', mot: 'Je pousse tout le monde pour monter le premier.', bac: 'non' }, { img: 'gCourir', mot: 'Je cours sur le quai.', bac: 'non' }, { img: 'gPieds', mot: 'Je mets mes pieds sur le siège.', bac: 'non' },
    { img: 'gCri', mot: 'Je crie très fort dans le wagon.', bac: 'non' }, { img: 'gBord', mot: 'Je m’approche tout au bord du quai.', bac: 'non' }, { img: 'gPapier', mot: 'Je jette mon papier par terre.', bac: 'non' }];
  M.GESTES = GESTES;
  M.GEN.geste = function (rnd, vus, p) {
    var d;
    if (p.q === 'composter') {
      d = { t: 'choix', vue: { sorte: 'image', img: 'ticket' }, txt: 'Avant de monter, on composte son ticket. Touche la machine où l’on glisse son ticket.', savoir: 'Oui ! Le ticket va dans le composteur : bip, tu peux voyager !' };
      d.rep = melange([{ img: 'composteur', mot: 'composteur', ok: true }, { img: 'poubelle', mot: 'poubelle', aide: 'Non, pas à la poubelle : tu en as besoin pour voyager !' }, { img: 'boite', mot: 'boîte aux lettres', aide: 'La boîte aux lettres, c’est pour le courrier. Cherche la machine à tickets.' }], rnd);
    } else if (p.q === 'quai') {
      d = { t: 'choix', txt: 'Le métro arrive. Où Pistache doit-elle attendre ? Touche la bonne image.', savoir: 'Oui ! On attend derrière la bande jaune, loin du bord du quai, en donnant la main à un adulte.' };
      d.rep = melange([{ img: 'quaiBon', mot: 'derrière la bande', ok: true }, { img: 'quaiBord', mot: 'au bord', aide: 'Trop près du bord, c’est dangereux ! On reste derrière la bande jaune.' }], rnd);
    } else {
      vus.gestes = vus.gestes || {};
      var libres = GESTES.filter(function (g) { return !vus.gestes[g.img]; }), oui = melange(libres.filter(function (g) { return g.bac === 'oui'; }), rnd), non = melange(libres.filter(function (g) { return g.bac === 'non'; }), rnd);
      var cartes = melange(oui.slice(0, 2).concat(non.slice(0, 2)), rnd);
      cartes.forEach(function (c) { vus.gestes[c.img] = 1; });
      d = { t: 'tri', cartes: cartes, bacs: [{ id: 'oui', img: 'oui', mot: 'Bon geste' }, { id: 'non', img: 'non', mot: 'Pas bien' }], txt: 'Est-ce un bon geste dans le métro ? Si oui, touche la coche verte. Sinon, touche la croix rouge.', aide: 'Réfléchis : est-ce gentil et prudent pour tout le monde ?', savoir: 'Bravo ! Avec de bons gestes, tout le monde voyage bien.' };
    }
    return finir(d);
  };

  // les pictogrammes de la station
  var PICTOS = [{ id: 'pSortie', q: 'Pistache veut sortir de la station. Touche le panneau de la sortie.', le: 'le panneau de la sortie' }, { id: 'pToilettes', q: 'Pistache a envie de faire pipi. Touche le panneau des toilettes.', le: 'le panneau des toilettes' },
    { id: 'pAscenseur', q: 'Un papa arrive avec une poussette. Touche le panneau de l’ascenseur.', le: 'le panneau de l’ascenseur' }, { id: 'pEscalier', q: 'Pistache veut monter à pied. Touche le panneau de l’escalier.', le: 'le panneau de l’escalier' },
    { id: 'pBillets', q: 'Pistache n’a plus de ticket. Touche le panneau du guichet des billets.', le: 'le panneau des billets' }, { id: 'pInfo', q: 'Pistache est perdue, elle veut demander son chemin. Touche le panneau des renseignements.', le: 'le panneau des renseignements' },
    { id: 'pPoubelle', q: 'Pistache a fini son goûter. Touche le panneau de la poubelle.', le: 'le panneau de la poubelle' }];
  M.PICTOS = PICTOS;
  M.GEN.picto = function (rnd, vus, p) {
    vus.pictos = vus.pictos || {};
    var libres = PICTOS.filter(function (x) { return !vus.pictos[x.id] && (!p.id || x.id === p.id); }), bon = pris(libres, rnd), d = { t: 'choix', txt: bon.q };
    vus.pictos[bon.id] = 1;
    d.rep = melange([bon].concat(melange(PICTOS.filter(function (x) { return x.id !== bon.id; }), rnd).slice(0, (p.n || 3) - 1)), rnd).map(function (x) {
      return { img: x.id, mot: x.le.replace(/^le panneau (de la |de l’|des |du )/, ''), sansMot: true, ok: x.id === bon.id, aide: 'Ça, c’est ' + x.le + '. Cherche encore !' };
    });
    d.savoir = 'Oui ! Voilà ' + bon.le + '.';
    return finir(d);
  };

  function finir(d) {
    ['txt', 'savoir', 'aide'].forEach(function (k) { if (d[k]) d[k] = typo(d[k]); });
    (d.rep || []).forEach(function (r) { r.ok = !!r.ok; r.mot = typo(r.mot); if (r.aide) r.aide = typo(r.aide); });
    (d.cartes || []).forEach(function (c) { c.mot = typo(c.mot); });
    return d;
  }
  M.concret = function (manche, rnd, vus) { var d = M.GEN[manche.gen](rnd, vus, manche.p || {}); d.gen = manche.gen; d.q = (manche.p && manche.p.q) || ''; return d; };

  /* ───────── les voyages ───────── */
  function g(gen, p) { return { gen: gen, p: p || {} }; }
  M.outils = { ent: ent, pris: pris, melange: melange, finir: finir, g: g, nouveauReseau: nouveauReseau };
  M.MISSIONS[4] = [
    { id: 'transports', nom: 'Les transports', ico: 'bus', teinte: '#ffd166', retenir: 'En ville, on se déplace en bus, en métro, en tramway, à vélo ou en bateau.',
      manches: [g('transport', { q: 'nomme' }), g('transport', { q: 'nomme' }), g('transport', { q: 'devinette' }), g('transport', { q: 'son' }), g('transport', { q: 'devinette', n: 4 }), g('transport', { q: 'son', n: 4 })] },
    { id: 'suivre', nom: 'Suis la ligne', ico: 'icoLigne', teinte: '#f7a8b8', retenir: 'Chaque ligne a sa couleur : on la suit du doigt jusqu’à sa station.',
      manches: [g('suivre', { n: 2, croix: 1 }), g('suivre', { n: 3, croix: 2 }), g('suivre', { n: 3, croix: 3 }), g('suivre', { n: 4, croix: 3 })] },
    { id: 'rame', nom: 'La bonne rame', ico: 'rame', teinte: '#9ad0f5', retenir: 'Avant de monter, on regarde la couleur de la ligne et la destination de la rame.',
      manches: [g('rame', { q: 'couleur', n: 3 }), g('rame', { q: 'couleur', n: 4 }), g('rame', { q: 'icone', n: 3 }), g('rame', { q: 'icone', n: 4 })] },
    { id: 'arrets', nom: 'Compte les arrêts', ico: 'icoArrets', teinte: '#b5e3a1', retenir: 'Pour descendre au bon endroit, on compte les arrêts : un, deux, trois…',
      manches: [g('arrets', { n: [2, 3], voix: true }), g('arrets', { n: [3, 4], voix: true }), g('arrets', { n: [2, 4, 5] }), g('arrets', { n: [3, 4, 5] })] },
    { id: 'wagons', nom: 'Les voyageurs', ico: 'icoSiege', teinte: '#d6c1f2', retenir: 'Un voyageur par siège : autant de voyageurs que de places.',
      manches: [g('wagons', { sieges: [3] }), g('wagons', { sieges: [4, 5] }), g('wagons', { sieges: [5, 6], deja: true }), g('wagons', { sieges: [4, 6], deja: true })] },
    { id: 'gestes', nom: 'Ticket et bons gestes', ico: 'ticket', teinte: '#ffc29e', retenir: 'On composte son ticket, on laisse descendre, on se tient bien et on laisse sa place.',
      manches: [g('geste', { q: 'composter' }), g('geste', { q: 'tri' }), g('geste', { q: 'quai' }), g('geste', { q: 'tri' })] },
    { id: 'sortie', nom: 'La sortie', ico: 'pSortie', teinte: '#a8e0c8', retenir: 'Dans la station, les panneaux montrent la sortie, l’ascenseur, les toilettes…',
      manches: [g('picto', { id: 'pSortie' }), g('picto'), g('picto'), g('picto', { n: 4 }), g('picto', { n: 4 })] },
    { id: 'voyage', nom: 'Le grand voyage', ico: 'metro', teinte: '#ffe08a', retenir: 'Ticket, bonne rame, compter les arrêts, trouver la sortie : tu sais voyager !',
      manches: [g('geste', { q: 'composter' }), g('rame', { q: 'couleur', n: 4 }), g('wagons', { sieges: [4, 5], deja: true }), g('arrets', { n: [3, 4, 5] }), g('suivre', { n: 3, croix: 2 }), g('picto', { id: 'pSortie', n: 4 })] }
  ];
  M.MISSIONS[7] = [
    { id: 'plan', nom: 'Lire le plan', ico: 'icoPlan', teinte: '#9ad0f5', retenir: 'Une ligne va d’un terminus à l’autre ; la direction, c’est le nom du terminus.',
      manches: [g('plan', { q: 'terminus' }), g('plan', { q: 'compte' }), g('plan', { q: 'corr' }), g('plan', { q: 'direction' }), g('plan', { q: 'nieme' })] },
    { id: 'corr1', nom: 'Une correspondance', ico: 'icoCorr', teinte: '#ffd166', retenir: 'Une correspondance, c’est changer de ligne dans une station où deux lignes se croisent.',
      manches: [g('trajet', { but: 'chg', chg: 0 }), g('trajet', { but: 'chg', chg: 1 }), g('trajet', { but: 'chg', chg: 1, minPas: 4 })] },
    { id: 'corr2', nom: 'Deux correspondances', ico: 'icoCorr2', teinte: '#f7a8b8', retenir: 'Avant de partir, on prépare son itinéraire : quelles lignes, et où changer.',
      manches: [g('trajet', { but: 'chg', chg: 1, minPas: 4 }), g('trajet', { but: 'chg', chg: 2 }), g('trajet', { but: 'chg', chg: 2, minPas: 5 })] },
    { id: 'court', nom: 'Le plus court', ico: 'icoCourt', teinte: '#b5e3a1', retenir: 'Ici, le chemin le plus court est celui qui a le moins d’arrêts, même s’il faut changer de ligne.',
      manches: [g('trajet', { but: 'pas' }), g('trajet', { but: 'pas' }), g('trajet', { but: 'pas' })] },
    { id: 'rapide', nom: 'Le plus rapide', ico: 'icoChrono', teinte: '#d6c1f2', retenir: 'Le chemin le plus rapide n’est pas toujours le plus court : on additionne les minutes.',
      manches: [g('trajet', { but: 'min' }), g('trajet', { but: 'min' }), g('trajet', { but: 'min' })] },
    { id: 'fiche', nom: 'La fiche horaire', ico: 'icoFiche', teinte: '#ffc29e', retenir: 'Sur la fiche horaire, le prochain métro est le premier horaire après l’heure qu’il est.',
      manches: [g('fiche', { q: 'prochain' }), g('fiche', { q: 'attente' }), g('fiche', { q: 'frequence' }), g('fiche', { q: 'avant' }), g('fiche', { q: 'attente' })] },
    { id: 'duree', nom: 'Durée et arrivée', ico: 'icoHorloge', teinte: '#a8e0c8', retenir: 'Heure de départ + durée du trajet = heure d’arrivée. Après 59 minutes, on change d’heure.',
      manches: [g('duree', { q: 'duree' }), g('duree', { q: 'arrivee' }), g('duree', { q: 'ruban' }), g('duree', { q: 'arrivee', passe: true }), g('duree', { q: 'rubanArr' })] },
    { id: 'guichet', nom: 'Au guichet', ico: 'icoBillets', teinte: '#ffe08a', retenir: 'On choisit le bon tarif, on additionne les prix et on vérifie la monnaie rendue.',
      manches: [g('guichet', { q: 'panier' }), g('guichet', { q: 'prix' }), g('guichet', { q: 'rendu' }), g('guichet', { q: 'carnet' }), g('guichet', { q: 'classe' })] },
    { id: 'coupe', nom: 'Ligne coupée', ico: 'travaux', teinte: '#ffb3a7', retenir: 'Quand une voie est coupée, on cherche un détour par une autre ligne.',
      manches: [g('trajet', { coupe: true }), g('trajet', { coupe: true }), g('trajet', { coupe: true, minPas: 4 })] },
    { id: 'batir', nom: 'Ma ligne', ico: 'icoRails', teinte: '#c9e4a6', retenir: 'Pour relier tous les lieux avec peu de rails, on cherche le tracé le plus malin.',
      manches: [g('batir', { lieux: 3, min: 6, max: 9, marge: 1 }), g('batir', { lieux: 3, min: 7, max: 10, lacs: 2 }), g('batir', { lieux: 4, min: 8, max: 12, lacs: 3 })] },
    { id: 'regul', nom: 'Régulateur', ico: 'icoRegul', teinte: '#b9d7f7', retenir: 'Le régulateur espace les rames : ainsi, personne n’attend trop longtemps.',
      manches: [g('regul', { N: 12, K: 3 }), g('regul', { N: 12, K: 3, arrets: 1 }), g('regul', { N: 16, K: 4, arrets: 2 })] }
  ];

  if (typeof module !== 'undefined' && module.exports) module.exports = M; else window.Metro = M;
})();
