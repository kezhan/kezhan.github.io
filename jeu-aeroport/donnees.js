// L'aéroport des petits pilotes : les activités, les défis, les règles et les petites lois de la physique du jeu.
// Rien ici ne touche à l'écran : ce fichier est lu par le jeu (jeu.js) et par le vérificateur (node verifier.js).
// Chaque sorte de défi a trois fonctions : debut(d) (l'état de départ), juge(d, S) (est-ce réussi ?), solution(d) (un état réussi).
(function (racine) {
  'use strict';
  var A = {};

  /* ───────── petits outils ───────── */
  // apostrophes courbes et espaces insécables avant ! ? : ; (on écrit les textes simplement, ceci les met en forme)
  function fr(s) { return String(s).replace(/'/g, '\u2019').replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) h (\d)/g, '$1\u00a0h\u00a0$2').replace(/(\d) (minutes|mètres|m\b|km\b)/g, '$1\u00a0$2'); }
  function alea(g) {                         // un hasard qui se répète : même graine, mêmes défis
    var a = (g >>> 0) + 0x9e3779b9;
    return function () { a |= 0; a = a + 0x6d2b79f5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
  }
  function melange(t, r) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function pris(t, r) { return t[Math.floor(r() * t.length)]; }
  function entre(a, b, r) { return a + Math.floor(r() * (b - a + 1)); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function melangePasTrie(t, r, cle) {        // mélangé, et jamais déjà dans le bon ordre (ni à l'envers)
    for (var k = 0; k < 30; k++) {
      var m = melange(t, r), croit = true, decroit = true;
      for (var i = 1; i < m.length; i++) { if (cle(m[i]) < cle(m[i - 1])) croit = false; if (cle(m[i]) > cle(m[i - 1])) decroit = false; }
      if (!croit && !decroit) return m;
    }
    return [t[1], t[0]].concat(t.slice(2));
  }
  A.fr = fr; A.alea = alea; A.melange = melange;
  A.nombre = function (x, dec) { return (dec ? x.toFixed(dec) : String(Math.round(x))).replace('.', ','); };
  A.heure = function (m) { var h = Math.floor(m / 60), mn = m % 60; return h + ' h ' + (mn < 10 ? '0' : '') + mn; };

  /* ───────── les activités ───────── */
  A.ACT = {
    4: [
      { id: 'vole', nom: 'Ça vole ?' },
      { id: 'familles', nom: 'Oiseau, insecte ou machine ?' },
      { id: 'souffle', nom: 'Souffle le vent' },
      { id: 'chute', nom: 'Lourd ou léger ?' },
      { id: 'ballon', nom: 'La montgolfière' },
      { id: 'valises', nom: 'Les valises' },
      { id: 'piste', nom: 'En piste !' }
    ],
    7: [
      { id: 'air', nom: "L'air existe" },
      { id: 'aile', nom: "L'aile qui porte" },
      { id: 'forces', nom: 'Les quatre forces' },
      { id: 'papier', nom: "L'avion en papier" },
      { id: 'parachute', nom: 'Les parachutes' },
      { id: 'chaud', nom: "L'air chaud" },
      { id: 'departs', nom: 'Le tableau des départs' },
      { id: 'tour', nom: 'La tour de contrôle' }
    ]
  };
  [4, 7].forEach(function (a) { A.ACT[a].forEach(function (x) { x.nom = fr(x.nom); }); });

  /* ───────── ce qui vole, ce qui ne vole pas ───────── */
  // f : la famille (oiseau, insecte, machine) pour ce qui vole ; dit : la phrase de Pilou
  A.CHOSES = {
    hirondelle: { nom: "l'hirondelle", f: 'oiseau', dit: "L'hirondelle bat des ailes : elle vole." },
    mouette: { nom: 'la mouette', f: 'oiseau', dit: 'La mouette plane au-dessus de la mer : elle vole.' },
    hibou: { nom: 'le hibou', f: 'oiseau', dit: 'Le hibou vole la nuit, sans bruit.' },
    canard: { nom: 'le canard', f: 'oiseau', dit: 'Le canard nage, et il vole aussi !' },
    perroquet: { nom: 'le perroquet', f: 'oiseau', dit: 'Le perroquet vole dans la forêt.' },
    abeille: { nom: "l'abeille", f: 'insecte', dit: "L'abeille vole de fleur en fleur." },
    papillon: { nom: 'le papillon', f: 'insecte', dit: 'Le papillon vole avec ses grandes ailes.' },
    coccinelle: { nom: 'la coccinelle', f: 'insecte', dit: 'La coccinelle ouvre ses ailes : elle vole.' },
    libellule: { nom: 'la libellule', f: 'insecte', dit: 'La libellule vole très vite.' },
    avion: { nom: "l'avion", f: 'machine', dit: "L'avion vole avec ses ailes et ses moteurs." },
    helico: { nom: "l'hélicoptère", f: 'machine', dit: "L'hélicoptère vole avec son hélice qui tourne." },
    montgolfiere: { nom: 'la montgolfière', f: 'machine', dit: "La montgolfière monte dans le ciel avec de l'air chaud." },
    fusee: { nom: 'la fusée', f: 'machine', dit: "La fusée s'envole jusque dans l'espace." },
    chat: { nom: 'le chat', dit: "Le chat n'a pas d'ailes : il marche et il saute." },
    poisson: { nom: 'le poisson', dit: "Le poisson nage dans l'eau : il ne vole pas." },
    voiture: { nom: 'la voiture', dit: 'La voiture roule sur la route : elle ne vole pas.' },
    tortue: { nom: 'la tortue', dit: 'La tortue marche tout doucement : elle ne vole pas.' },
    bateau: { nom: 'le bateau', dit: "Le bateau flotte sur l'eau : il ne vole pas." },
    escargot: { nom: "l'escargot", dit: "L'escargot glisse sur le sol : il ne vole pas." },
    manchot: { nom: 'le manchot', dit: 'Le manchot est un oiseau, mais ses ailes sont trop petites : il ne vole pas, il nage !' }
  };
  var FAMILLE = {
    oiseau: function (c) { return maj(c.nom) + ' a des plumes et un bec : c\'est un oiseau.'; },
    insecte: function (c) { return maj(c.nom) + ' a six pattes : c\'est un insecte.'; },
    machine: function (c) { return maj(c.nom) + ' est une machine : des gens l\'ont fabriquée.'; }
  };
  function chosesDe(f) { return Object.keys(A.CHOSES).filter(function (k) { return f === 'non' ? !A.CHOSES[k].f : f === 'oui' ? !!A.CHOSES[k].f : A.CHOSES[k].f === f; }); }

  /* ───────── les sortes de défis ───────── */
  var R = A.REGLES = {};

  // trier : poser chaque objet dans son bac
  R.tri = {
    debut: function () { return { place: {} }; },
    juge: function (d, S) { return { ok: d.objets.every(function (o) { return S.place[o.id] === o.bac; }) }; },
    solution: function (d) { var p = {}; d.objets.forEach(function (o) { p[o.id] = o.bac; }); return { place: p }; }
  };
  A.bonBac = function (d, id, bac) { return d.objets.some(function (o) { return o.id === id && o.bac === bac; }); };

  // ranger : mettre les objets dans l'ordre, du plus petit au plus grand (sens 1) ou l'inverse (sens -1)
  R.ranger = {
    debut: function (d) { return { cases: d.objets.map(function () { return null; }) }; },
    juge: function (d, S) {
      if (S.cases.some(function (c) { return c === null; })) return { ok: false, aide: fr(d.vide || 'Il reste des places vides.') };
      for (var i = 1; i < S.cases.length; i++) if ((d.objets[S.cases[i]].v - d.objets[S.cases[i - 1]].v) * d.sens <= 0) return { ok: false, aide: d.aide, faute: i };
      return { ok: true };
    },
    solution: function (d) { return { cases: d.objets.map(function (o, i) { return i; }).sort(function (a, b) { return (d.objets[a].v - d.objets[b].v) * d.sens; }) }; }
  };

  // souffler : le vent pousse l'objet ; quand on arrête, l'air et l'eau le freinent
  var SOUFFLE_F = 62, SOUFFLE_K = 1.7;
  A.soufflePas = function (d, S, on, dt) {
    S.v += ((on ? SOUFFLE_F / d.m : 0) - SOUFFLE_K * S.v) * dt;
    S.x += S.v * dt;
    if (d.mur && S.x >= d.zone[1]) { S.x = d.zone[1]; S.v = 0; }
    if (S.x > d.zone[1] + 3) return 'trop';
    if (S.x >= d.zone[0] && Math.abs(S.v) < 2) { S.calme = (S.calme || 0) + dt; if (S.calme > 0.5) return 'bon'; } else S.calme = 0;
    return null;
  };
  A.soufflePilote = function (d, S) { return S.x + S.v / SOUFFLE_K < (d.mur ? d.zone[1] + 2 : (d.zone[0] + d.zone[1]) / 2); };
  R.souffle = {
    debut: function (d) { return { x: d.de, v: 0, calme: 0 }; },
    juge: function (d, S) { return { ok: S.x >= d.zone[0] && S.x <= d.zone[1] + 3 && Math.abs(S.v) < 2 }; },
    solution: function (d) {            // on joue pour de vrai avec le pilote
      var S = R.souffle.debut(d), r = null, t = 0;
      while (!r && t < 60) { r = A.soufflePas(d, S, A.soufflePilote(d, S), 1 / 60); t += 1 / 60; }
      S.resultat = r; S.duree = t; return S;
    }
  };

  // la chute : on lâche, on regarde, on répond
  A.OBJETS = {
    caillou: { nom: 'le caillou', t: 0.75 }, pomme: { nom: 'la pomme', t: 0.75 }, bille: { nom: 'la bille', t: 0.75 }, boule: { nom: 'la boule de papier', t: 0.9 },
    plume: { nom: 'la plume', t: 3.4 }, feuille: { nom: "la feuille d'arbre", t: 2.5 }, papier: { nom: 'la feuille de papier', t: 2.3 }, ballon: { nom: 'le ballon', t: 2 },
    helium: { nom: 'le ballon gonflé au gaz léger', t: -2.2 }
  };
  R.chute = {
    debut: function () { return { rep: -1, laches: 0 }; },
    juge: function (d, S) { return { ok: S.rep === d.rep, aide: d.aide }; },
    solution: function (d) { return { rep: d.rep, laches: 1 }; }
  };

  // la montgolfière : la flamme chauffe l'air du ballon, l'air chaud est plus léger que l'air froid autour, le ballon monte
  var B = A.BALLON = { Tmin: 45, Tmax: 105, Tneutre: 70, chauffe: 30, refroidit: 0.16, soupape: 45, pousse: 1.4, frein: 1, haut: 500 };
  A.ventA = function (d, y) { var v = 0; (d.vents || []).forEach(function (k) { if (y >= k.de && y < k.a) v = k.v; }); return v; };
  A.dansMontagne = function (d, x, y) { var m = d.montagne; return !!m && Math.abs(x - m.x) < m.l && y < m.h * (1 - Math.abs(x - m.x) / m.l); };
  A.ballonPas = function (d, S, cmd, dt) {
    var e = d.etapes[S.etape], evt = null, auSol = S.y <= 0;
    S.T += (cmd === 'feu' ? B.chauffe : 0) * dt - (cmd === 'soupape' ? B.soupape : 0) * dt - B.refroidit * (S.T - 15) * dt;
    S.T = Math.max(B.Tmin, Math.min(B.Tmax, S.T));
    S.vy += (B.pousse * (S.T - B.Tneutre) - B.frein * S.vy) * dt;
    S.y += S.vy * dt;
    if (S.y >= B.haut) { S.y = B.haut; if (S.vy > 0) S.vy = 0; }
    if (S.y > 0) S.x = Math.max(2, Math.min(98, S.x + A.ventA(d, S.y) * dt));
    if (A.dansMontagne(d, S.x, S.y)) { S.x = d.x0; S.y = 0; S.vy = 0; S.T = B.Tneutre - 8; S.dans = 0; return 'montagne'; }
    if (S.y <= 0) {
      var choc = -S.vy; S.y = 0; S.vy = 0;
      if (!auSol && S.vole) {                 // on vient de toucher le sol
        S.vole = false;
        if (e.poser) {
          if (choc > e.vmax) evt = 'dur';
          else if (e.x && (S.x < e.x[0] || S.x > e.x[1])) evt = 'cote';
          else { S.etape++; evt = S.etape >= d.etapes.length ? 'gagne' : 'etape'; }
        } else if (choc > 30) evt = 'dur';
      }
      return evt;
    }
    S.vole = true;
    if (!e.poser) {
      var dedans = S.y >= e.y[0] && S.y <= e.y[1] && (!e.x || (S.x >= e.x[0] && S.x <= e.x[1]));
      S.dans = !dedans ? 0 : Math.abs(S.vy) < 32 ? S.dans + dt : S.dans;      // traverser la bande à toute vitesse ne compte pas : il faut y rester
      if (S.dans >= e.tenir) { S.dans = 0; S.etape++; evt = S.etape >= d.etapes.length ? 'gagne' : 'etape'; }
    }
    return evt;
  };
  // le pilote automatique : il prouve que chaque défi est faisable, et il joue pendant les essais
  A.ballonPilote = function (d, S) {
    var e = d.etapes[S.etape]; if (!e) return null;
    var cy, vd = 22, cx = e.x ? (e.x[0] + e.x[1]) / 2 : S.x, but = e.poser ? 0 : (e.y[0] + e.y[1]) / 2;
    var bas = Math.max(but, 0), calme = A.ventA(d, Math.max(1, S.y)) === 0 && S.y <= bas + 90;
    if (e.x && S.voyage == null && (S.x < e.x[0] + 3 || S.x > e.x[1] - 3) && calme) S.voyage = S.x < cx ? 1 : -1;
    if (S.voyage) {
      var c = (d.vents || []).filter(function (k) { return k.v * S.voyage > 0; })[0];
      var haut = c.de + Math.min(70, (Math.min(c.a, B.haut) - c.de) / 2), derive = c.v * ((haut - c.de) / vd + 1.2);
      (d.vents || []).forEach(function (k) { if (k !== c && k.de < c.de && k.de >= bas) derive += k.v * (Math.min(k.a, c.de) - k.de) / vd; });
      if ((S.x + derive - cx) * S.voyage >= 0) S.voyage = null;
      else cy = Math.min(B.haut - 30, haut);
    }
    if (cy == null) {
      if (e.poser) { var veut = -Math.max(e.vmax * 0.4, Math.min(26, S.y * 0.3)); return S.vy < veut ? 'feu' : (d.soupape && S.vy > veut + 14 && S.y > 60 ? 'soupape' : null); }
      cy = but;
    }
    var prevu = S.y + S.vy * 0.9;
    if (prevu < cy) return 'feu';
    if (d.soupape && prevu > cy + 45) return 'soupape';
    return null;
  };
  R.ballon = {
    debut: function (d) { return { x: d.x0, y: 0, vy: 0, T: B.Tneutre - 8, etape: 0, dans: 0, vole: false, voyage: null }; },
    juge: function (d, S) { return { ok: S.etape >= d.etapes.length }; },
    solution: function (d) {
      var S = R.ballon.debut(d), t = 0, r = null, chocs = 0;
      while (r !== 'gagne' && t < 150) { r = A.ballonPas(d, S, A.ballonPilote(d, S), 1 / 60); if (r === 'dur' || r === 'cote' || r === 'montagne') chocs++; t += 1 / 60; }
      S.duree = t; S.chocs = chocs; return S;
    }
  };

  // la grille : rouler de case en case jusqu'à la bonne piste
  function cle(c, r) { return c + ',' + r; }
  A.grilleLibre = function (d, c, r) { return c >= 0 && r >= 0 && c < d.cols && r < d.rows && d.murs.indexOf(cle(c, r)) < 0; };
  A.grilleVa = function (d, S, dc, dr) {
    var c = S.c + dc, r = S.r + dr;
    if (Math.abs(dc) + Math.abs(dr) !== 1 || !A.grilleLibre(d, c, r)) return 'mur';
    S.c = c; S.r = r; S.pas++;
    var p = d.pistes.filter(function (k) { return k.c === c && k.r === r; })[0];
    if (!p) return 'ok';
    if (p.coul === d.coul) return 'bon';
    S.c = d.depart[0]; S.r = d.depart[1]; return 'faux';
  };
  A.chemin = function (d) {                  // le plus court chemin (en évitant les mauvaises pistes), ou null
    var but = d.pistes.filter(function (k) { return k.coul === d.coul; })[0], vus = {}, file = [[d.depart[0], d.depart[1], []]];
    var interdit = d.pistes.filter(function (k) { return k.coul !== d.coul; }).map(function (k) { return cle(k.c, k.r); });
    vus[cle(d.depart[0], d.depart[1])] = 1;
    while (file.length) {
      var q = file.shift();
      if (q[0] === but.c && q[1] === but.r) return q[2];
      [[1, 0], [0, 1], [0, -1], [-1, 0]].forEach(function (k) {
        var c = q[0] + k[0], r = q[1] + k[1];
        if (!A.grilleLibre(d, c, r) || vus[cle(c, r)] || interdit.indexOf(cle(c, r)) >= 0) return;
        vus[cle(c, r)] = 1; file.push([c, r, q[2].concat([k])]);
      });
    }
    return null;
  };
  R.grille = {
    debut: function (d) { return { c: d.depart[0], r: d.depart[1], pas: 0 }; },
    juge: function (d, S) { return { ok: d.pistes.some(function (k) { return k.coul === d.coul && k.c === S.c && k.r === S.r; }) }; },
    solution: function (d) { var S = R.grille.debut(d), r = null; (A.chemin(d) || []).forEach(function (k) { r = A.grilleVa(d, S, k[0], k[1]); }); S.resultat = r; return S; }
  };

  // les expériences sur l'air, le tableau des départs, le vent : on choisit une réponse
  R.exp = R.tableau = R.vent = {
    debut: function () { return { choix: -1, p: 0, vu: false }; },
    juge: function (d, S) { return { ok: S.choix === d.rep, aide: d.aides ? d.aides[S.choix] || d.aide : d.aide }; },
    solution: function (d) { return { choix: d.rep, p: 1, vu: true }; }
  };

  // l'aile dans la soufflerie. Vitesse du vent de 0 à 10, inclinaison de 0 à 25 degrés, aile plate ou bombée.
  // L'aile dévie l'air vers le bas, l'air la pousse vers le haut : plus elle est inclinée (jusqu'à 15 degrés) ou bombée,
  // plus elle dévie d'air ; au-delà, l'air décolle du dessus de l'aile : elle décroche et porte beaucoup moins.
  A.AILE = { vmax: 10, angles: [0, 5, 10, 15, 20, 25], formes: ['plate', 'bombee'], decroche: 15 };
  A.portance = function (v, angle, forme) {
    var c = (forme === 'bombee' ? 0.3 : 0) + 0.1 * Math.min(angle, A.AILE.decroche);
    if (angle > A.AILE.decroche) c *= 0.4;
    return Math.round(c * v * v * 10) / 10;
  };
  function reglagesAile(d) {
    var t = [], vs = [], i;
    for (i = 0; i <= A.AILE.vmax; i++) vs.push(i);
    (d.libre.v ? vs : [d.v]).forEach(function (v) {
      (d.libre.angle ? A.AILE.angles : [d.angle]).forEach(function (a) {
        (d.libre.forme ? A.AILE.formes : [d.forme]).forEach(function (f) { t.push({ v: v, angle: a, forme: f }); });
      });
    });
    return t;
  }
  A.reglagesAile = reglagesAile;
  R.aile = {
    debut: function (d) { return { v: d.v, angle: d.angle, forme: d.forme }; },
    juge: function (d, S) {
      var L = A.portance(S.v, S.angle, S.forme);
      if (d.but === 'max') {
        var m = Math.max.apply(null, reglagesAile(d).map(function (k) { return A.portance(k.v, k.angle, k.forme); }));
        if (L >= m) return { ok: true };
        return { ok: false, aide: fr(S.angle > A.AILE.decroche ? "Trop inclinée, l'aile décroche : l'air ne la suit plus et la portance s'effondre. Incline-la moins." : "La flèche verte peut encore grandir. Incline un peu plus l'aile.") };
      }
      if (L > d.poids) return { ok: true };
      if (S.angle > A.AILE.decroche) return { ok: false, aide: fr("L'aile est trop inclinée : l'air ne la suit plus, elle décroche. Incline-la un peu moins.") };
      return { ok: false, aide: fr('La portance (flèche verte) est encore plus petite que le poids (flèche rouge). ' + (d.libre.v && S.v < A.AILE.vmax ? 'Fais souffler le vent plus fort.' : d.libre.angle && S.angle < A.AILE.decroche ? "Incline un peu plus l'aile." : d.libre.forme ? "Essaie l'autre forme d'aile." : 'Change les réglages.')) };
    },
    solution: function (d) {
      var t = reglagesAile(d), m = -1, best = null;
      t.forEach(function (k) { var L = A.portance(k.v, k.angle, k.forme); if (L > m) { m = L; best = k; } });
      return best;
    }
  };

  // les quatre forces : portance contre poids, poussée contre traînée
  function compare(a, b) { return a > b ? '>' : a < b ? '<' : '='; }
  R.forces = {
    debut: function (d) { return { L: d.L0, T: d.T0 }; },
    juge: function (d, S) {
      var v = compare(S.L, d.W), h = compare(S.T, d.D), a = [];
      if (v === d.but.v && h === d.but.h) return { ok: true };
      if (v !== d.but.v) a.push(v === '>' ? "L'avion se met à monter : la portance est plus grande que le poids." : v === '<' ? "L'avion se met à descendre : la portance est plus petite que le poids." : "L'avion reste à la même hauteur : portance et poids sont égaux.");
      if (h !== d.but.h) a.push(h === '>' ? "Il accélère : la poussée est plus grande que la traînée." : h === '<' ? "Il ralentit : la poussée est plus petite que la traînée." : 'Sa vitesse ne change pas : poussée et traînée sont égales.');
      return { ok: false, aide: fr(a.join(' ')) };
    },
    solution: function (d) { var f = function (s, x) { return s === '>' ? x + 1 : s === '<' ? x - 1 : x; }; return { L: f(d.but.v, d.W), T: f(d.but.h, d.D) }; }
  };

  // l'avion en papier : un petit planeur. La portance et la traînée grandissent avec le carré de la vitesse.
  A.PAPIER = {
    angles: [0, 10, 20, 30, 40, 50, 60], forces: [1, 2, 3, 4, 5], h0: 1.5,
    modeles: { fleche: { nom: 'la flèche', kL: 0.2, kD: 0.045 }, planeur: { nom: 'le planeur', kL: 0.42, kD: 0.1 } }
  };
  var VOLS = {};
  A.vol = function (modele, angle, force) {
    var id = modele + '/' + angle + '/' + force; if (VOLS[id]) return VOLS[id];
    var m = A.PAPIER.modeles[modele], v0 = 2.6 + force * 1.25, a = angle * Math.PI / 180, x = 0, y = A.PAPIER.h0, vx = v0 * Math.cos(a), vy = v0 * Math.sin(a), dt = 0.005, t = 0, pts = [[0, y]], k = 0, haut = y;
    while (y > 0 && t < 14) {
      var v = Math.sqrt(vx * vx + vy * vy), ax = -m.kD * v * vx - m.kL * v * vy, ay = -9.81 - m.kD * v * vy + m.kL * v * vx;
      vx += ax * dt; vy += ay * dt; x += vx * dt; y += vy * dt; t += dt; haut = Math.max(haut, y);
      if (++k % 8 === 0) pts.push([x, Math.max(0, y)]);
    }
    pts.push([x, 0]);
    return (VOLS[id] = { pts: pts, dist: Math.max(0, Math.round(x * 10) / 10), duree: t, haut: haut });
  };
  A.tousVols = function (modele) { var t = []; A.PAPIER.angles.forEach(function (a) { A.PAPIER.forces.forEach(function (f) { t.push({ angle: a, force: f, dist: A.vol(modele, a, f).dist }); }); }); return t; };
  A.optionsDistance = function (dist) { var c = Math.round(dist), t = [c, c + 3, c - 3 >= 1 ? c - 3 : c + 6]; return { options: t.slice().sort(function (a, b) { return a - b; }), bon: c }; };
  R.lancer = {
    debut: function (d) { return { angle: d.angle0, force: d.force0, vol: null, choix: null }; },
    juge: function (d, S) {
      var x = A.vol(d.modele, S.angle, S.force).dist;
      if (d.lire) return { ok: S.choix === Math.round(x), aide: fr("Regarde où est posé le nez de l'avion, et lis le nombre le plus proche sur la règle.") };
      if (x >= d.zone[0] && x <= d.zone[1]) return { ok: true };
      return { ok: false, aide: fr(A.nombre(x, 1) + ' m : ' + (x < d.zone[0] ? 'trop court. ' : 'trop long. ') + (S.angle >= 40 && x < d.zone[0] ? "Lancé trop vers le haut, l'avion monte, s'arrête et retombe. Vise moins haut." : x < d.zone[0] ? 'Change la force ou l\'angle, et relance.' : 'Lance un peu moins fort.')) };
    },
    solution: function (d) {
      if (d.lire) { var x = A.vol(d.modele, d.angle0, d.force0).dist; return { angle: d.angle0, force: d.force0, choix: Math.round(x) }; }
      var t = A.tousVols(d.modele).filter(function (k) { return k.dist >= d.zone[0] && k.dist <= d.zone[1]; });
      return t.length ? { angle: t[0].angle, force: t[0].force } : null;
    }
  };

  // les parachutes : la toile retient l'air. Vitesse d'arrivée = 4 x racine(charge / taille de la toile), en mètres par seconde.
  A.PARA = { tailles: [1, 2, 3, 4, 5, 6], haut: 20 };
  A.vitesseChute = function (charge, taille) { return 4 * Math.sqrt(charge / taille); };
  A.tempsChute = function (charge, taille) { return A.PARA.haut / A.vitesseChute(charge, taille); };
  R.para = {
    debut: function (d) { return { t: d.t0, rep: -1 }; },
    juge: function (d, S) {
      if (d.mode === 'pari') return { ok: S.rep === d.rep, aide: d.aide };
      var v = A.vitesseChute(d.c, S.t), T = A.tempsChute(d.c, S.t), b = d.but;
      if (b.vmax != null) return v <= b.vmax + 1e-9 ? { ok: true } : { ok: false, aide: fr('Arrivée à ' + A.nombre(v, 1) + ' mètres par seconde : c\'est trop vite, ' + d.casse + ' Il faut une toile plus grande pour retenir plus d\'air.') };
      if (b.tmin != null) return T >= b.tmin && T <= b.tmax ? { ok: true } : { ok: false, aide: fr(A.nombre(T, 1) + ' secondes : ' + (T < b.tmin ? 'la descente est trop courte. Agrandis la toile.' : 'la descente est trop longue. Rétrécis la toile.')) };
      var vr = A.vitesseChute(d.ref.c, d.ref.t);
      return Math.abs(v - vr) < 0.01 ? { ok: true } : { ok: false, aide: fr(v > vr ? 'Ton parachute arrive avant l\'autre : agrandis sa toile.' : 'Ton parachute arrive après l\'autre : rétrécis sa toile.') };
    },
    solution: function (d) {
      if (d.mode === 'pari') return { t: d.t0, rep: d.rep };
      var bon = A.PARA.tailles.filter(function (t) { return R.para.juge(d, { t: t }).ok; });
      return bon.length ? { t: bon[0] } : null;
    }
  };

  /* ───────── la fabrique des défis ───────── */
  var F = {};
  function objetTri(k, bac, dit) { var c = A.CHOSES[k]; return { id: k, img: k, nom: fr(c.nom), bac: bac, dit: fr(dit || c.dit) }; }

  F.vole = function (r) {
    var oui = melange(chosesDe('oui'), r), non = melange(chosesDe('non').filter(function (k) { return k !== 'manchot'; }), r), t = [];
    for (var k = 0; k < 5; k++) {
      var deux = k % 2 === 0, lot = deux ? [oui.pop(), oui.pop(), non.pop()] : [oui.pop(), non.pop(), non.pop()];
      if (k === 4) lot[2] = 'manchot';
      t.push({
        type: 'tri', decor: 'ciel', dit: fr(k === 0 ? 'Qui vole ? Glisse dans le ciel ce qui vole, et pose par terre ce qui ne vole pas.' : k === 4 ? 'Encore trois ! Attention, il y a un piège…' : 'Dans le ciel, ou par terre ?'),
        bacs: [{ id: 'ciel', nom: fr('Dans le ciel : ça vole'), img: 'bacCiel' }, { id: 'sol', nom: fr('Par terre : ça ne vole pas'), img: 'bacSol' }],
        objets: melange(lot, r).map(function (c) { return objetTri(c, A.CHOSES[c].f ? 'ciel' : 'sol'); })
      });
    }
    return t;
  };
  F.familles = function (r) {
    var fam = { oiseau: melange(chosesDe('oiseau'), r), insecte: melange(chosesDe('insecte'), r), machine: melange(chosesDe('machine'), r) }, t = [], noms = ['oiseau', 'insecte', 'machine'];
    function tire(f) { if (!fam[f].length) fam[f] = melange(chosesDe(f), r); return fam[f].pop(); }
    for (var k = 0; k < 5; k++) {
      var lot = noms.map(tire);
      if (k >= 2) { var f; do { f = tire(pris(noms, r)); } while (lot.indexOf(f) >= 0); lot.push(f); }
      t.push({
        type: 'tri', decor: 'familles', dit: fr(k === 0 ? 'Ils volent tous ! Mais qui est un oiseau, qui est un insecte, qui est une machine ? Range-les.' : 'Oiseau, insecte ou machine ?'),
        bacs: [{ id: 'oiseau', nom: 'Les oiseaux', img: 'bacNid', titre: 'Oiseaux' }, { id: 'insecte', nom: 'Les insectes', img: 'bacFleur', titre: 'Insectes' }, { id: 'machine', nom: 'Les machines', img: 'bacHangar', titre: 'Machines' }],
        objets: melange(lot, r).map(function (c) { return objetTri(c, A.CHOSES[c].f, FAMILLE[A.CHOSES[c].f](A.CHOSES[c])); })
      });
    }
    return t;
  };
  F.souffle = function (r) {
    var j = function () { return entre(-3, 3, r); };
    return [
      { objet: 'plume', m: 0.8, de: 10, zone: [80, 92], mur: true, but: 'nid', dit: "Le vent pousse ! Garde le doigt sur le bouton pour souffler la plume jusqu'au nid.", mot: "Ton souffle, c'est de l'air qui bouge : il pousse la plume." },
      { objet: 'voilier', m: 1.6, de: 10, zone: [78 + j(), 92], mur: true, but: 'port', dit: 'Souffle dans la voile pour ramener le bateau au port.', mot: 'Le vent pousse la voile, et le bateau avance.' },
      { objet: 'ballon', m: 1, de: 10, zone: [56 + j(), 84], but: 'enfant', dit: "Pousse le ballon jusqu'à l'enfant. Pas trop loin ! Arrête de souffler avant.", mot: 'Quand tu arrêtes de souffler, le ballon ralentit tout seul.' },
      { objet: 'nuage', m: 2.2, de: 10, zone: [58 + j(), 80], but: 'soleil', dit: 'Pousse le nuage juste devant le soleil pour faire de l\'ombre.', mot: 'Dans le ciel aussi, c\'est le vent qui pousse les nuages.' },
      { objet: 'voilier', m: 1.4, de: 10, zone: [60 + j(), 76], but: 'bouees', dit: 'Arrête le bateau entre les deux bouées. Souffle par petits coups !', mot: 'Bravo, capitaine : tu sais doser le vent.' }
    ].map(function (d) { d.type = 'souffle'; d.dit = fr(d.dit); d.mot = fr(d.mot); return d; });
  };
  F.chute = function (r) {
    var o = function (k) { return { id: k, nom: fr(A.OBJETS[k].nom), t: A.OBJETS[k].t }; };
    var lourd = pris(['caillou', 'bille'], r), t = [
      { a: lourd, b: 'plume', q: 'premier', mot: maj(A.OBJETS[lourd].nom) + " tombe tout droit. La plume est légère et large : l'air la retient." },
      { a: 'pomme', b: 'feuille', q: 'dernier', mot: "La feuille est légère et plate : l'air la freine, elle se balance en tombant." },
      { a: 'helium', b: pris(['caillou', 'pomme'], r), q: 'monte', mot: "Ce ballon est rempli d'un gaz plus léger que l'air : il monte !" },
      { a: 'boule', b: 'papier', q: 'premier', mot: "C'est le même papier ! Mais la feuille plate est large : l'air la freine plus." },
      { a: 'plume', b: 'bille', c: 'ballon', q: 'dernier', mot: "La plume arrive la dernière : c'est elle que l'air retient le plus." }
    ];
    return t.map(function (x, k) {
      var noms = melange([x.a, x.b].concat(x.c ? [x.c] : []), r), obj = noms.map(o), rep = 0;
      obj.forEach(function (y, i) { if (x.q === 'premier' ? y.t > 0 && y.t < obj[rep].t : x.q === 'dernier' ? y.t > obj[rep].t : y.t < 0) rep = i; });
      var Q = { premier: 'Lequel est arrivé par terre le premier ?', dernier: 'Lequel est arrivé par terre le dernier ?', monte: 'Lequel monte au lieu de tomber ?' }[x.q];
      return { type: 'chute', objets: obj, q: x.q, rep: rep, question: fr(Q + ' Touche-le.'), dit: fr((k === 0 ? 'Pilou tient deux choses. ' : '') + 'Touche le bouton pour tout lâcher, et regarde bien.'), mot: fr(x.mot), aide: fr("Ce n'est pas celui-là. Lâche encore, et regarde bien.") };
    });
  };
  F.ballon = function (r) {
    var j = function () { return entre(-2, 2, r) * 10; }, a = j(), b = j(), c = j();
    return [
      { etapes: [{ y: [150 + a, 270 + a], tenir: 1.5 }], dit: "Appuie sur la flamme pour chauffer l'air du ballon : il monte ! Reste dans la bande jaune." },
      { etapes: [{ y: [310 + b, 430 + b], tenir: 1.5 }], dit: "Plus haut ! Monte jusqu'à la bande jaune, et restes-y." },
      { etapes: [{ y: [50, 150], tenir: 1.8 }], dit: "Tout doucement : reste juste au-dessus des arbres. Lâche la flamme pour redescendre." },
      { etapes: [{ y: [330 + c, 440 + c], tenir: 1.2 }, { y: [90, 190], tenir: 1.2 }], dit: "Monte dans la bande du haut, puis redescends dans celle du bas." },
      { etapes: [{ y: [280 + a, 400 + a], tenir: 1 }, { poser: true, vmax: 28 }], dit: "Monte jusqu'à la bande jaune, puis pose-toi tout doucement sur l'herbe. Un peu de flamme freine la descente." }
    ].map(function (d) { d.type = 'ballon'; d.x0 = 50; d.dit = fr(d.dit); d.mot = fr("La flamme chauffe l'air du ballon. L'air chaud est plus léger que l'air froid : il monte !"); return d; });
  };
  var VALISES = ['#e8574a', '#3d8fd1', '#58b368', '#f2a33a', '#9a6bd1'];
  F.valises = function (r) {
    var plan = [[3, 1], [3, -1], [4, 1], [4, -1], [5, 1]], tailles = [0.46, 0.58, 0.72, 0.86, 1];
    return plan.map(function (p, k) {
      var n = p[0], ech = n === 3 ? [tailles[0], tailles[2], tailles[4]] : n === 4 ? [tailles[0], tailles[1], tailles[3], tailles[4]] : tailles, coul = melange(VALISES, r);
      var obj = ech.map(function (e, i) { return { id: 'v' + i, v: e, ech: e, img: 'valise', coul: coul[i], nom: 'une valise' }; });
      return {
        type: 'ranger', decor: 'tapis', sens: p[1], objets: melangePasTrie(obj, r, function (o) { return o.v; }), bouts: p[1] > 0 ? ['petit', 'grand'] : ['grand', 'petit'],
        dit: fr((k === 0 ? 'Les valises partent en voyage ! ' : '') + (p[1] > 0 ? 'Range-les de la plus petite à la plus grande.' + (k === 0 ? ' Quand tu as fini, touche la coche.' : '') : 'Cette fois, de la plus grande à la plus petite.')),
        aide: fr(p[1] > 0 ? 'Regarde bien : chaque valise doit être plus grande que celle d\'avant.' : 'Regarde bien : chaque valise doit être plus petite que celle d\'avant.'), vide: 'Il reste des valises à poser sur le tapis.', mot: ''
      };
    });
  };
  A.COULEURS = { rouge: '#e8574a', bleu: '#3d8fd1', jaune: '#f6b92b' };
  F.piste = function (r) {
    var plan = [[4, 3, 0, 1], [4, 3, 2, 1], [5, 3, 3, 2], [5, 4, 4, 2], [5, 4, 5, 3]], noms = ['rouge', 'bleu', 'jaune'];
    return plan.map(function (p, k) {
      for (var essai = 0; essai < 200; essai++) {
        var cols = p[0], rows = p[1], lignes = melange([0, 1, 2, 3].slice(0, rows), r), coul = melange(noms, r);
        var d = { type: 'grille', cols: cols, rows: rows, depart: [0, entre(0, rows - 1, r)], murs: [], pistes: [], coul: coul[0] };
        for (var i = 0; i < p[3]; i++) d.pistes.push({ c: cols - 1, r: lignes[i], coul: coul[i] });
        var libres = [];
        for (var c = 0; c < cols; c++) for (var l = 0; l < rows; l++) if (!(c === 0 && l === d.depart[1]) && c < cols - 1) libres.push(cle(c, l));
        d.murs = melange(libres, r).slice(0, p[2]);
        var ch = A.chemin(d);
        if (!ch || (p[2] >= 2 && ch.length < cols)) continue;          // il faut un chemin, et (avec des camions) au moins un détour
        d.coulF = d.coul === 'bleu' ? 'bleue' : d.coul;
        d.dit = fr(k === 0 ? "L'avion doit rouler jusqu'à sa piste. Touche la case d'à côté pour le faire avancer." : p[3] > 1 ? "Emmène l'avion " + d.coul + " jusqu'à la piste " + d.coulF + '.' + (k === 2 ? ' Pas sur une autre !' : '') : "Attention aux camions ! Trouve le chemin jusqu'à la piste.");
        d.mot = fr(pris(['Prêt à décoller !', 'Décollage autorisé !', 'Bon vol !'], r));
        return d;
      }
      throw new Error('piste : pas de grille possible');
    });
  };

  // ── 7 ans ──
  F.air = function (r) {
    var t = [
      { exp: 'verre', dit: "Un papier est coincé au fond du verre. Garde le doigt sur le bouton pour enfoncer le verre dans l'eau, bien droit.", question: "Le papier reste sec ! Pourquoi l'eau n'entre-t-elle pas dans le verre ?", bon: "Le verre est déjà plein d'air", faux: ['Le verre est fermé par un couvercle', "L'eau a peur du papier"], mot: "Le verre n'est pas vide : il est plein d'air, et l'air prend de la place. L'eau ne peut pas entrer." },
      { exp: 'seringue', dit: 'Le bout de la seringue est bouché. Appuie sur le piston… puis lâche-le.', question: "Le piston revient tout seul ! Que fait l'air enfermé ?", bon: 'Il se serre, puis il repousse le piston', faux: ['Il disparaît', "Il se change en eau"], mot: "On peut serrer l'air : on le comprime. Mais il pousse pour reprendre sa place, comme un ressort." },
      { exp: 'fusee', dit: 'Le ballon est accroché à une paille, sur un fil. Gonfle-le en gardant le doigt sur le bouton, puis lâche !', question: 'Pourquoi le ballon file-t-il le long du fil ?', bon: "L'air sort vers l'arrière et pousse le ballon vers l'avant", faux: ['Le fil tire le ballon', 'Le ballon est attiré par un aimant'], mot: "L'air part d'un côté, le ballon part de l'autre. Les avions à réaction et les fusées avancent ainsi." },
      { exp: 'balance', dit: 'Deux ballons vides, pareils, sont en équilibre. Gonfle celui de droite.', question: 'La balance penche du côté du ballon gonflé. Que montre-t-elle ?', bon: "L'air a un poids", faux: ["L'air ne pèse rien du tout", 'Le ballon vide est le plus lourd'], mot: "L'air pèse un peu : un litre d'air pèse à peu près un gramme. Le ballon gonflé contient de l'air serré, il est plus lourd." },
      { exp: 'feuille', dit: 'Deux feuilles de papier pareilles : une à plat, une froissée en boule. Lâche-les en même temps.', question: 'Elles ont le même poids. Pourquoi la feuille à plat tombe-t-elle moins vite ?', bon: "Elle est large : l'air la freine davantage", faux: ['Elle est devenue plus légère', "Elle est plus vieille que l'autre"], mot: "L'air résiste à ce qui le traverse. Plus un objet est large, plus l'air le freine : c'est le secret du parachute." }
    ];
    return t.map(function (x) {
      var o = melange([x.bon].concat(x.faux), r);
      return { type: 'exp', exp: x.exp, dit: fr(x.dit), question: fr(x.question), options: o.map(fr), rep: o.indexOf(x.bon), mot: fr(x.mot), aide: fr('Pas tout à fait. Refais l\'expérience et regarde bien ce que fait l\'air.') };
    });
  };
  F.aile = function (r) {
    var p3 = pris([30, 32, 34], r), p5 = pris([110, 120, 130], r);
    return [
      { v: 2, angle: 5, forme: 'bombee', libre: { v: true }, poids: pris([40, 45, 50], r), but: 'porte', dit: "Voici une aile dans la soufflerie. Fais souffler le vent de plus en plus vite, jusqu'à ce que l'aile se soulève. Puis valide.", mot: "Plus l'air passe vite, plus il pousse l'aile vers le haut : cette force s'appelle la portance." },
      { v: 6, angle: 0, forme: 'plate', libre: { angle: true }, poids: 40, but: 'porte', dit: "Le vent ne peut pas souffler plus fort. Incline l'aile pour qu'elle porte… mais pas trop !", mot: "L'aile inclinée dévie l'air vers le bas. En retour, l'air pousse l'aile vers le haut." },
      { v: 7, angle: 5, forme: 'plate', libre: { forme: true }, poids: p3, but: 'porte', dit: "Même vent, même inclinaison. Change la forme de l'aile pour qu'elle se soulève.", mot: "L'aile bombée dévie mieux l'air vers le bas : elle porte plus. C'est la forme des ailes d'avion… et d'oiseau !" },
      { v: 8, angle: 5, forme: 'bombee', libre: { angle: true }, poids: 0, but: 'max', dit: "Cherche l'inclinaison qui donne la plus grande portance : la flèche verte la plus longue. Essaie toutes les positions.", mot: "Au-delà de 15 degrés environ, l'air ne suit plus le dessus de l'aile : elle décroche. Les pilotes font très attention à cela." },
      { v: 4, angle: 0, forme: 'plate', libre: { v: true, angle: true, forme: true }, poids: p5, but: 'porte', dit: "Un gros avion, très lourd ! Règle le vent, l'inclinaison et la forme pour que l'aile le soulève.", mot: "Vitesse, inclinaison, forme : voilà les trois secrets de l'aile. C'est pour cela qu'un avion doit rouler vite avant de décoller." }
    ].map(function (d) { d.type = 'aile'; d.libre = { v: !!d.libre.v, angle: !!d.libre.angle, forme: !!d.libre.forme }; d.dit = fr(d.dit); d.mot = fr(d.mot); return d; });
  };
  A.FORCES = {
    portance: { nom: 'la portance', dit: "La portance pousse l'avion vers le haut : c'est l'air dévié par les ailes qui le porte." },
    poids: { nom: 'le poids', dit: "Le poids tire l'avion vers le bas : c'est la Terre qui l'attire." },
    poussee: { nom: 'la poussée', dit: "La poussée fait avancer l'avion : elle vient des moteurs." },
    trainee: { nom: 'la traînée', dit: "La traînée retient l'avion vers l'arrière : c'est l'air qui le freine." }
  };
  F.forces = function (r) {
    var t = [{
      type: 'tri', decor: 'forces', dit: fr("Quatre forces agissent sur un avion en vol. Pose chaque nom sur sa flèche."), mot: fr('Portance, poids, poussée, traînée : les quatre forces du vol.'),
      bacs: [{ id: 'portance', nom: 'la flèche vers le haut', un: true }, { id: 'poids', nom: 'la flèche vers le bas', un: true }, { id: 'poussee', nom: "la flèche vers l'avant", un: true }, { id: 'trainee', nom: "la flèche vers l'arrière", un: true }].map(function (b) { b.nom = fr(b.nom); return b; }),
      objets: melange(Object.keys(A.FORCES), r).map(function (k) { return { id: k, texte: fr(maj(A.FORCES[k].nom.replace(/^(la |le )/, ''))), nom: fr(A.FORCES[k].nom), bac: k, dit: fr(A.FORCES[k].dit) }; })
    }];
    [
      { but: { v: '>', h: '=' }, dit: "L'avion doit se mettre à monter, sans changer de vitesse. Règle la portance et la poussée, puis valide.", mot: "Quand la portance devient plus grande que le poids, l'avion se met à monter." },
      { but: { v: '=', h: '=' }, dit: "Vol tout droit, à vitesse constante : équilibre les quatre forces.", mot: "Quand les forces s'équilibrent deux à deux, l'avion vole tout droit sans changer de vitesse." },
      { but: { v: '=', h: '>' }, dit: "Fais accélérer l'avion, sans monter ni descendre.", mot: "Poussée plus grande que la traînée : l'avion accélère." },
      { but: { v: '<', h: '<' }, dit: "On arrive ! L'avion doit se mettre à descendre et ralentir en même temps.", mot: "Moins de portance que de poids, moins de poussée que de traînée : l'avion se met à descendre et ralentit." }
    ].forEach(function (x) {
      var d = { type: 'forces', W: entre(3, 7, r), D: entre(3, 7, r), but: x.but, dit: fr(x.dit), mot: fr(x.mot) }, k = 0;
      do { d.L0 = entre(2, 8, r); d.T0 = entre(2, 8, r); k++; } while (R.forces.juge(d, { L: d.L0, T: d.T0 }).ok || (k < 40 && (d.L0 === d.W || d.T0 === d.D)));
      t.push(d);
    });
    return t;
  };
  F.papier = function (r) {
    var etapes = [['pli1', 'la feuille'], ['pli2', 'le pli du milieu'], ['pli3', 'les deux coins rabattus'], ['pli4', "les ailes pliées : l'avion est prêt"]];
    var t = [{
      type: 'ranger', decor: 'table', sens: 1, bouts: ['debut', 'fin'], objets: melangePasTrie(etapes.map(function (e, i) { return { id: e[0], v: i, img: e[0], ech: 1, nom: fr(e[1]) }; }), r, function (o) { return o.v; }),
      dit: fr("Pour plier un avion en papier, il faut suivre les étapes. Remets les quatre images dans l'ordre."), aide: fr("Ce n'est pas le bon ordre. On part de la feuille à plat, et chaque étape a un pli de plus."), vide: 'Il reste des images à placer.', mot: fr('Feuille, pli du milieu, coins, ailes : ton avion est plié !')
    }];
    function zone(modele, large, filtre) {                // une zone d'arrivée que seuls quelques réglages atteignent
      var vols = melange(A.tousVols(modele).filter(filtre), r);
      for (var i = 0; i < vols.length; i++) {
        var a = Math.floor(vols[i].dist * 2) / 2 - (large - 0.5) / 2; a = Math.round(a * 2) / 2; var z = [a, a + large];
        var n = A.tousVols(modele).filter(function (k) { return k.dist >= z[0] && k.dist <= z[1]; }).length;
        if (n >= 2 && n <= 9) return z;
      }
      throw new Error('papier : pas de zone');
    }
    var loin = A.tousVols('fleche').map(function (k) { return k.dist; }).sort(function (a, b) { return b - a; });
    t.push({ type: 'lancer', modele: 'fleche', zone: [Math.floor(loin[7]), 99], angle0: 60, force0: 1, dit: fr("Voici la flèche. Choisis l'angle et la force, puis lance ! Il faut dépasser le drapeau."), mot: fr('Beau lancer ! Pas trop vers le haut, et avec de l\'élan : l\'avion va loin.') });
    t.push({ type: 'lancer', modele: 'planeur', zone: zone('planeur', 1.5, function (k) { return k.dist >= 4; }), angle0: 60, force0: 5, dit: fr("Voici le planeur, aux ailes larges : il porte bien, mais l'air le freine plus. Fais-le atterrir dans la zone verte."), mot: fr("Les ailes larges du planeur le portent bien, mais l'air le freine davantage.") });
    t.push({ type: 'lancer', modele: 'fleche', zone: zone('fleche', 1, function (k) { return k.dist >= 3 && k.dist <= loin[4]; }), angle0: 0, force0: 1, dit: fr("Lancer de précision avec la flèche : la zone verte est toute petite. Essaie, observe, et recommence."), mot: fr('En plein dans la zone ! Un pilote règle, essaie et corrige.') });
    var a0 = pris([10, 20, 30], r), f0 = pris([3, 4, 5], r);
    t.push({ type: 'lancer', modele: pris(['fleche', 'planeur'], r), lire: true, zone: [0, 99], angle0: a0, force0: f0, dit: fr("Lance l'avion, puis mesure : à combien de mètres s'est-il posé ? Lis le nombre le plus proche sur la règle."), mot: fr('Bien mesuré ! On mesure depuis les pieds du lanceur jusqu\'au nez de l\'avion.') });
    return t;
  };
  F.parachute = function (r) {
    var gros = entre(4, 6, r), petit = entre(1, 2, r), gauche = r() < 0.5, cible = pris([2, 3, 4], r), T = A.tempsChute(1, cible);
    var lourd = pris([2, 3], r);
    return [
      { mode: 'pari', c: 1, t0: gauche ? gros : petit, ref: { c: 1, t: gauche ? petit : gros }, rep: gauche ? 1 : 0, dit: "Deux parachutes portent le même œuf. L'un a une grande toile, l'autre une petite. Lequel arrivera le dernier ? Touche-le.", aide: 'Regarde encore la descente : lequel touche le sol en dernier ?', mot: "La grande toile retient plus d'air : elle freine mieux, et la descente est plus lente." },
      { mode: 'regle', c: 1, t0: 1, but: { vmax: 2 }, casse: "l'œuf se casse !", dit: "L'œuf doit arriver doucement : pas plus de 2 mètres par seconde. Choisis la taille de la toile, puis lâche.", mot: "Avec une toile assez grande, l'air freine la chute et l'œuf arrive entier." },
      { mode: 'regle', c: 2, t0: 3, charge: 'caisse', but: { vmax: 2.4 }, casse: 'la caisse se cabosse !', dit: "Cette caisse pèse deux fois plus lourd que l'œuf. Elle doit arriver à 2,4 mètres par seconde au plus.", mot: "Plus la charge est lourde, plus il faut une grande toile pour la freiner." },
      { mode: 'regle', c: 1, t0: cible === 2 ? 6 : 1, but: { tmin: Math.round((T - 0.6) * 2) / 2, tmax: Math.round((T - 0.6) * 2) / 2 + 1 }, dit: '', mot: "Tu as trouvé la bonne toile : ni trop grande, ni trop petite." },
      { mode: 'regle', c: lourd, t0: 1, charge: 'caisse', ref: { c: 1, t: lourd === 2 ? pris([2, 3], r) : 2 }, but: { egal: true }, dit: 'La caisse de droite pèse ' + (lourd === 2 ? 'deux' : 'trois') + " fois plus lourd que l'œuf de gauche. Règle sa toile pour que les deux arrivent en même temps.", mot: (lourd === 2 ? 'Deux' : 'Trois') + ' fois plus lourd, il faut une toile ' + (lourd === 2 ? 'deux' : 'trois') + ' fois plus grande pour tomber à la même vitesse.' }
    ].map(function (d) {
      d.type = 'para';
      if (d.but && d.but.tmin != null) d.dit = 'La descente doit durer entre ' + A.nombre(d.but.tmin, d.but.tmin % 1 ? 1 : 0) + ' et ' + A.nombre(d.but.tmax, d.but.tmax % 1 ? 1 : 0) + ' secondes. Essaie des toiles et regarde le chronomètre.';
      d.dit = fr(d.dit); d.mot = fr(d.mot); if (d.aide) d.aide = fr(d.aide); if (d.casse) d.casse = fr(d.casse); return d;
    });
  };
  F.chaud = function (r) {
    var j = function () { return entre(-1, 1, r) * 10; }, a = j(), gauche = r() < 0.5;
    var t = [
      { x0: 50, etapes: [{ y: [210 + a, 300 + a], tenir: 2 }], dit: "Le brûleur chauffe l'air du ballon : regarde le thermomètre. Monte entre les deux lignes et restes-y 2 secondes.", mot: "L'air chaud prend plus de place : il est plus léger que l'air froid qui l'entoure, alors le ballon monte." },
      { x0: 50, soupape: true, etapes: [{ y: [340, 430], tenir: 1 }, { poser: true, vmax: 14 }], dit: "Monte dans la bande du haut, puis pose-toi en douceur. La soupape laisse sortir l'air chaud pour descendre ; un peu de flamme freine la descente.", mot: "Quand l'air du ballon refroidit, il redevient plus lourd et le ballon descend." },
      { x0: 12, soupape: true, vents: [{ de: 220, a: 999, v: 9 }], montagne: { x: 48, l: 17, h: 170 + a }, etapes: [{ poser: true, vmax: 16, x: [72, 92] }], dit: "Une montgolfière n'a pas de volant ! Monte chercher le vent, là-haut, pour passer la montagne, puis pose-toi sur la cible.", mot: "Le pilote ne peut que monter ou descendre : c'est le vent qui emporte le ballon." },
      { x0: 55, soupape: true, vents: [{ de: 150, a: 220, v: 6 }, { de: 220, a: 999, v: -10 }], etapes: [{ poser: true, vmax: 16, x: [12, 34] }], dit: "Le vent ne souffle pas dans le même sens à toutes les hauteurs. Regarde les flèches, choisis ta hauteur, et pose-toi sur la cible.", mot: "Les vrais pilotes font ainsi : ils changent de hauteur pour trouver un vent qui va du bon côté." },
      { x0: 50, soupape: true, vents: [{ de: 150, a: 230, v: gauche ? -6 : 6 }, { de: 230, a: 999, v: gauche ? 10 : -10 }], etapes: [{ x: gauche ? [8, 30] : [70, 92], y: [30, 120], tenir: 0.6 }, { poser: true, vmax: 16, x: gauche ? [68, 90] : [10, 32] }], dit: "Grand voyage : va d'abord toucher l'étoile, puis pose-toi sur la cible, de l'autre côté.", mot: 'Quel pilote ! Tu sais lire le vent.' }
    ];
    return t.map(function (d) { d.type = 'ballon'; d.savant = true; d.dit = fr(d.dit); d.mot = fr(d.mot); return d; });
  };
  var VILLES = ['Rome', 'Lisbonne', 'Oslo', 'Dakar', 'Montréal', 'Tokyo', 'Madrid', 'Athènes', 'Berlin', 'Tunis', 'Nice', 'Genève', 'Dublin', 'Le Caire'];
  function tableau(r, n) {
    var villes = melange(VILLES, r), portes = melange(['A1', 'A2', 'A3', 'B1', 'B2', 'B4', 'C1', 'C3', 'C5'], r), h = 8 * 60 + entre(1, 6, r) * 5, vols = [];
    for (var i = 0; i < n; i++) { vols.push({ h: h, ville: villes[i], porte: portes[i], retard: 0, vol: pris(['AF', 'PP', 'KZ', 'TO'], r) + entre(101, 989, r) }); h += entre(3, 9, r) * 5; }
    return vols;
  }
  A.deVille = function (v) { return v === 'Le Caire' ? 'du Caire' : (/^[AO]/.test(v) ? "d'" : 'de ') + v; };
  A.vraiDepart = function (v) { return v.h + v.retard; };
  F.departs = function (r) {
    var t = [], v, k, x, o;
    // 1. lire une porte
    v = tableau(r, 4); k = entre(0, 3, r);
    o = melange(v.map(function (y) { return y.porte; }), r).filter(function (p) { return p !== v[k].porte; }).slice(0, 2).concat([v[k].porte]).sort();
    t.push({ verif: ['porte', k], vols: v, mode: 'options', options: o.map(function (p) { return 'Porte ' + p; }), rep: o.indexOf(v[k].porte), dit: "Voici le tableau des départs. À quelle porte faut-il aller pour prendre l'avion " + A.deVille(v[k].ville) + ' ?', aide: 'Cherche la ligne ' + A.deVille(v[k].ville) + ', puis suis-la jusqu\'à la colonne « Porte ».', mot: 'Porte ' + v[k].porte + ' : bon voyage !' });
    // 2. retrouver un vol par son heure
    v = tableau(r, 5); k = entre(0, 4, r);
    t.push({ verif: ['heure', k], vols: v, mode: 'ligne', rep: k, dit: 'Quel avion part à ' + A.heure(v[k].h) + ' ? Touche sa ligne.', aide: 'Regarde la colonne des heures, à gauche, et cherche ' + A.heure(v[k].h) + '.', mot: "C'est l'avion pour " + v[k].ville + '.' });
    // 3. ajouter un retard (on passe l'heure)
    do {
      v = tableau(r, 5); k = entre(1, 3, r); v[k].h = Math.floor(v[k].h / 60) * 60 + pris([40, 45, 50, 55], r); v[k].retard = pris([20, 25, 30], r);
      v.sort(function (a, b) { return a.h - b.h; });
    } while (v.some(function (y, i) { return i && y.h === v[i - 1].h; })); k = v.reduce(function (s, y, i) { return y.retard ? i : s; }, 0); x = A.vraiDepart(v[k]);
    o = [x, x - 10, v[k].h + v[k].retard - 60 + 100 > x ? x + 15 : x + 20].sort(function (a, b) { return a - b; });
    t.push({ verif: ['retard', k], vols: v, mode: 'options', options: o.map(A.heure), rep: o.indexOf(x), dit: "L'avion pour " + v[k].ville + ' était prévu à ' + A.heure(v[k].h) + ', mais il a ' + v[k].retard + ' minutes de retard. À quelle heure partira-t-il ?', aide: 'De ' + A.heure(v[k].h) + ', il faut ' + (60 - v[k].h % 60) + ' minutes pour arriver à ' + (Math.floor(v[k].h / 60) + 1) + ' heures pile. Il en reste ' + (v[k].retard - (60 - v[k].h % 60)) + ' à ajouter.', mot: A.heure(v[k].h) + ' plus ' + v[k].retard + ' minutes, cela fait ' + A.heure(x) + '.' });
    // 4. combien de minutes à attendre
    v = tableau(r, 5); k = entre(1, 4, r); var att = pris([20, 25, 35, 40], r), ici = v[k].h - att;
    o = [att, att + 10, att - 10].sort(function (a, b) { return a - b; });
    t.push({ verif: ['attente', k], vols: v, heure: ici, mode: 'options', options: o.map(function (m) { return m + ' minutes'; }), rep: o.indexOf(att), dit: "L'horloge de l'aéroport indique " + A.heure(ici) + ". Dans combien de minutes part l'avion pour " + v[k].ville + ' ?', aide: 'Compte de 5 en 5, de ' + A.heure(ici) + ' jusqu\'à ' + A.heure(v[k].h) + '.', mot: 'De ' + A.heure(ici) + ' à ' + A.heure(v[k].h) + ', il y a ' + att + ' minutes.' });
    // 5. avec les retards, qui part le dernier ?
    v = tableau(r, 5); k = entre(1, 3, r); v[k].retard = v[4].h - v[k].h + pris([10, 15, 20], r); var autre = k === 1 ? 3 : 0; v[autre].retard = 10;
    if (A.vraiDepart(v[autre]) === A.vraiDepart(v[autre + 1])) v[autre].retard = 5;
    t.push({ verif: ['dernier', k], vols: v, mode: 'ligne', rep: k, dit: 'Deux avions sont en retard. En comptant les retards, quel avion décollera le dernier ? Touche sa ligne.', aide: "Ajoute le retard à l'heure prévue des avions en retard, puis compare avec les autres.", mot: "L'avion pour " + v[k].ville + ' partira à ' + A.heure(A.vraiDepart(v[k])) + ' : après tous les autres.' });
    return t.map(function (d) { d.type = 'tableau'; d.dit = fr(d.dit); d.aide = fr(d.aide); d.mot = fr(d.mot); if (d.options) d.options = d.options.map(fr); return d; });
  };
  A.ecartCap = function (a, b) { var e = Math.abs(a - b) % 360; return e > 180 ? 360 - e : e; };
  F.tour = function (r) {
    function avions(n, urgent) {
      var dist = melange([6, 9, 12, 15, 18, 22, 26, 30, 35], r).slice(0, n).sort(function (a, b) { return a - b; }), coul = melange(['#e8574a', '#3d8fd1', '#58b368', '#f2a33a', '#9a6bd1'], r);
      var obj = dist.map(function (km, i) { return { id: 'a' + i, v: km, ech: 1, img: 'avionHaut', coul: coul[i], nom: fr("l'avion à " + km + ' kilomètres'), label: km + ' km' }; });
      if (urgent) { var u = obj[entre(1, n - 1, r)]; u.v = -1; u.alerte = true; u.nom = fr(u.nom + ', presque sans carburant'); }
      return melangePasTrie(obj, r, function (o) { return o.v; });
    }
    function vent(pistes) {
      var caps = []; pistes.forEach(function (p) { caps.push(p, p + 180); });
      var k = entre(0, caps.length - 1, r), d = { type: 'vent', pistes: pistes, caps: caps, rep: k, vent: (caps[k] + pris([-15, 0, 15], r) + 360) % 360 };
      return d;
    }
    var t = [], d;
    t.push({ type: 'ranger', decor: 'radar', sens: 1, bouts: ['un', 'fin'], objets: avions(3), dit: "Trois avions veulent se poser, mais un seul à la fois ! Le plus proche de l'aéroport passe en premier. Range-les dans l'ordre d'atterrissage.", aide: "Regarde les distances : le plus petit nombre de kilomètres d'abord.", vide: 'Il reste des avions à placer.', mot: "Chacun son tour : c'est le contrôleur qui donne l'ordre d'atterrissage." });
    d = vent([pris([0, 45, 90, 135], r)]); d.dit = "Regarde la manche à air : le vent entre par le grand bout et ressort par le petit. Un avion décolle face au vent. Touche l'avion bien placé."; d.mot = "Face au vent, l'air passe plus vite sur les ailes : l'avion décolle sur une plus courte distance."; t.push(d);
    d = vent(pris([[0, 90], [45, 135]], r)); d.dit = "Deux pistes se croisent. Quel avion décollera face au vent ? Touche-le."; d.mot = "On atterrit aussi face au vent : l'avion touche le sol moins vite et freine plus court."; t.push(d);
    t.push({ type: 'ranger', decor: 'radar', sens: 1, bouts: ['un', 'fin'], objets: avions(4, true), dit: "Alerte ! Un avion n'a presque plus de carburant : il passe avant tout le monde. Ensuite, du plus proche au plus loin.", aide: "D'abord l'avion au voyant rouge, puis du plus petit nombre de kilomètres au plus grand.", vide: 'Il reste des avions à placer.', mot: "Un avion en difficulté est toujours prioritaire." });
    var besoins = melange([[500, 'petit'], [800, 'petit'], [1000, 'petit'], [1800, 'gros'], [2400, 'gros'], [2800, 'gros']], r).slice(0, 4);
    if (besoins.every(function (b) { return b[1] === besoins[0][1]; })) besoins[0] = besoins[0][1] === 'gros' ? [800, 'petit'] : [2400, 'gros'];
    t.push({
      type: 'tri', decor: 'pistes', dit: "Chaque avion annonce la longueur de piste qu'il lui faut. Envoie-le sur la piste courte si elle suffit, sinon sur la longue.", mot: "Plus un avion est lourd, plus il doit rouler longtemps pour atteindre la vitesse où ses ailes le portent.",
      bacs: [{ id: 'courte', nom: 'la piste courte, 1 200 mètres', titre: '1 200 m', img: 'bacPisteCourte' }, { id: 'longue', nom: 'la piste longue, 3 000 mètres', titre: '3 000 m', img: 'bacPisteLongue' }],
      objets: besoins.map(function (b, i) { return { id: 'b' + i, img: b[1] === 'gros' ? 'avionGros' : 'avionPetit', label: A.nombre(b[0]).replace(/(\d)(\d{3})$/, '$1 $2') + ' m', nom: "l'avion qui a besoin de " + b[0] + ' mètres', bac: b[0] <= 1200 ? 'courte' : 'longue', besoin: b[0], dit: b[0] <= 1200 ? b[0] + ' mètres, c\'est moins que 1 200 : la piste courte suffit.' : b[0] + ' mètres, c\'est plus que 1 200 : il lui faut la piste longue.' }; })
    });
    return t.map(function (x) { x.dit = fr(x.dit); if (x.aide) x.aide = fr(x.aide); if (x.mot) x.mot = fr(x.mot); if (x.vide) x.vide = fr(x.vide); if (x.type === 'vent') x.aide = fr("Pas celui-là. L'avion doit rouler vers l'endroit d'où vient le vent, pour l'avoir de face."); if (x.objets) x.objets.forEach(function (o) { o.nom = fr(o.nom); if (o.dit) o.dit = fr(o.dit); if (o.label) o.label = o.label.replace(/ /g, '\u00a0'); }); if (x.bacs) x.bacs.forEach(function (b) { b.nom = fr(b.nom); if (b.titre) b.titre = b.titre.replace(/ /g, '\u00a0'); }); return x; });
  };

  A.defis = function (age, id, graine) {
    if (!F[id] || !A.ACT[age].some(function (a) { return a.id === id; })) throw new Error('activité inconnue : ' + id);
    return F[id](alea((graine || 0) * 7919 + id.length * 131 + id.charCodeAt(0)));
  };
  A.debut = function (d) { return R[d.type].debut(d); };
  A.juge = function (d, S) { return R[d.type].juge(d, S); };
  A.solution = function (d) { return R[d.type].solution(d); };

  A.FABRIQUE = F; A.outils = { pris: pris, entre: entre, maj: maj, tableau: tableau };      // pour la série difficile (grands.js)

  racine.Aero = A;
  if (typeof module !== 'undefined' && module.exports) module.exports = A;
})(typeof window !== 'undefined' ? window : globalThis);
