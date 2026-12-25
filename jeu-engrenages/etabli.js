// L’atelier des engrenages : l'établi des roues dentées. Trois scènes s'en servent :
//   roues  — poser (ou enlever) des roues sur des axes pour faire tourner les machines ;
//   quiz   — prévoir un sens, un nombre de tours, la roue la plus rapide ou un blocage, puis regarder le moteur démarrer ;
//            à 4 ans, toucher la roue qui tourne le plus vite (ou le plus lentement) pendant que la machine tourne ;
//   libre  — l'atelier libre : les roues se collent d'elles-mêmes à la bonne distance de leurs voisines.
// Le calcul vient de sim.js ; ici on dessine, on anime (angle = phase + vitesse × tours du moteur) et on écoute les gestes.
(function () {
  'use strict';
  var S = window.Sim, D = window.Defis, G = window.Dessin, Scenes = window.Scenes = window.Scenes || {};
  var ALLURE = 5;                                        // dents par seconde au point de contact
  var NOMS4 = { 10: 'Petite roue', 20: 'Roue moyenne', 30: 'Grande roue', 40: 'Très grande roue' };
  var MACHINES = { manege: 'le manège', helice: 'le moulin', musique: 'la boîte à musique', fleur: 'la fleur' };
  function Maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function nomRoue(z, age, machine) { return (machine ? Maj(MACHINES[machine]) + ', ' : '') + (age === '4' ? NOMS4[z].toLowerCase() : 'roue de ' + z + ' dents'); }
  function tours(n) { return String(n).replace('.', ',') + (n > 1 ? '\u00a0tours' : '\u00a0tour'); }

  // une roue pour le tiroir : dessinée à une échelle « tassée » pour que les petites restent attrapables
  function piece(z, age, zmax, o) {
    var ra = S.rayon(z) + 8, k = Math.pow(ra / (S.rayon(zmax) + 8), 0.55), v = ra / k;
    return { z: z, machine: o && o.machine, html: G.roue(z, o) + G.moyeu(z, { machine: o && o.machine }), vb: [-v, -v, 2 * v, 2 * v].map(G.f).join(' '), r: ra,
      nom: Maj(nomRoue(z, age, o && o.machine)), txt: age === '7' ? String(z) : '', ou: null };
  }
  function fantomeDe(p, age) { var ra = S.rayon(p.z) + 8; return { html: G.roue(p.z, { machine: p.machine }) + G.moyeu(p.z, { label: age === '7', machine: p.machine }), vb: [-ra, -ra, 2 * ra, 2 * ra].join(' '), r: ra }; }

  // le train de roues : calcul, dessin et animation
  function Train(K) {
    var T = { sc: [], res: null, tourne: [], t: 0, t0: 0, marche: true, allure: 1, zm: 20, secousse: 0, noteVue: {} };
    T.calcule = function (sc) {
      T.sc = sc; T.res = S.engrenages(sc); T.t0 = T.t; T.noteVue = {};
      sc.forEach(function (r) { if (r.moteur) T.zm = r.z; });
      return T.res;
    };
    // o.piece(k) : numéro de la pièce du tiroir (ou null), o.label, o.cible : la roue marquée « ? »
    T.svg = function (o) {
      var s = '', couche, age = K.age();
      for (couche = 0; couche < 2; couche++) T.sc.forEach(function (r, k) {
        if ((r.c || 0) !== couche) return;
        var n = o.piece ? o.piece(k) : null, ra = S.rayon(r.z) + 5, e = T.res.roues[k];
        s += '<g class="roue' + (n != null ? ' mienne' : '') + (r.moteur ? ' moteur' : '') + (o.touche ? ' a-toucher' : '') + '" data-k="' + k + '"' +
          (o.touche ? ' data-touche="' + k + '" tabindex="0" role="button" aria-label="' + Maj(nomRoue(r.z, age, r.machine)) + '"' : '') +
          (n != null ? ' data-piece="' + n + '" tabindex="0" role="button" aria-label="' + Maj(nomRoue(r.z, age, r.machine)) + (o.nomPlus || ', touche pour l’enlever') + '"' : '') +
          ' transform="translate(' + r.x + ' ' + r.y + ')">' + (r.moteur ? '<circle class="socle" r="' + (ra + 9) + '"/>' : '') +
          (n != null || o.touche ? '<circle class="prise" r="' + Math.max(34, ra + 2) + '"/>' : '') +
          '<g class="tourne" transform="rotate(' + G.f(e.phase * 180 / Math.PI) + ')">' + G.roue(r.z, { machine: r.machine, c: r.c }) + '</g>' +
          '<g class="moyeu">' + (o.cible === k ? '<g class="quoi"><circle r="16"/><text y="7.5">?</text></g>' : G.moyeu(r.z, { moteur: r.moteur, label: o.label, machine: r.machine })) + '</g></g>';
      });
      return s;
    };
    T.attache = function () { T.tourne = []; K.$$('.roue', K.plateau).forEach(function (g) { T.tourne[+g.getAttribute('data-k')] = K.$('.tourne', g); }); };
    // les flèches de sens : mode 'toutes' (les roues qui tournent), 'moteur' (celle du moteur seulement), '' (aucune)
    T.fleches = function (mode) {
      var el = K.$('#fleches', K.plateau), s = ''; if (!el) return;
      T.sc.forEach(function (r, k) {
        var e = T.res.roues[k], sens = e.sens || (mode === 'moteur' && r.moteur ? (r.moteur > 0 ? 1 : -1) : 0);
        if (!sens || !mode || (mode === 'moteur' && !r.moteur)) return;
        var sx = 0, sy = 0, ra = S.rayon(r.z) + 5;
        T.sc.forEach(function (q, j) {
          if (j === k) return;
          var d = S.dist(r, q); if (d < 1 || d > ra + S.rayon(q.z) + 50) return;
          sx += (q.x - r.x) / d; sy += (q.y - r.y) / d;
        });
        var mid = Math.sqrt(sx * sx + sy * sy) > 0.4 ? Math.atan2(-sy, -sx) : -Math.PI / 2;
        s += '<g class="fl ' + (sens > 0 ? 'h' : 'a') + '" transform="translate(' + r.x + ' ' + r.y + ')">' + G.fleche(ra + 12, sens, mid, Math.min(0.75, 34 / (ra + 12) + 0.25)) + '</g>';
      });
      el.innerHTML = s;
    };
    T.toursDe = function (k) { return Math.abs(T.res.roues[k].v) * (T.t - T.t0); };
    T.maj = function (dt, t) {
      if (T.marche && !T.res.bloque) T.t += dt * ALLURE * T.allure / T.zm;
      var tremble = T.marche && T.res.bloque ? Math.sin(t * 42) * 0.035 : 0;
      T.sc.forEach(function (r, k) {
        var e = T.res.roues[k], el = T.tourne[k]; if (!el) return;
        var a = e.phase + S.TAU * e.v * T.t + (e.bloque ? tremble * e.voulu : 0);
        el.setAttribute('transform', 'rotate(' + (a * 180 / Math.PI % 360).toFixed(2) + ')');
        if (r.machine === 'musique' && e.v && T.marche) {            // la boîte à musique égrène son air en tournant
          var n = Math.floor(Math.abs(e.v) * T.t * (Math.abs(e.v) > 1.5 ? 3 : 6));
          if (T.noteVue[k] == null) T.noteVue[k] = n;
          else if (n !== T.noteVue[k]) { T.noteVue[k] = n; K.son('note', n); var p = K.versEcran(r.x, r.y - S.rayon(r.z)); K.eclats(p[0], p[1], 1, ['#ffd24d', '#ff9ad5', '#6fa8ff'][n % 3], 'note'); }
        }
      });
    };
    T.cadre = function (extra, marge) {
      var x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9, m = marge || 30;
      T.sc.concat(extra || []).forEach(function (r) { var ra = S.rayon(r.z || 10) + 5; x0 = Math.min(x0, r.x - ra); y0 = Math.min(y0, r.y - ra); x1 = Math.max(x1, r.x + ra); y1 = Math.max(y1, r.y + ra); });
      return [x0 - m, y0 - m, x1 - x0 + 2 * m, y1 - y0 + 2 * m];
    };
    return T;
  }
  function vite(b) { return b.vite[1] === 1 ? '×' + b.vite[0] : b.vite[0] === 1 ? '÷' + b.vite[1] : b.vite[0] + '/' + b.vite[1]; }
  function vignette(machine) { return '<svg viewBox="-56 -56 112 112" aria-hidden="true">' + G.machine(machine, 50) + '</svg>'; }
  var ECLAIR = '<svg viewBox="-16 -16 32 32" aria-hidden="true"><circle r="14" fill="#22304f"/><path d="M2.5 -9.5L-5.5 1.5h4.5L-2.5 9.5 5.5 -1.5H1z" fill="#ffd24d"/></svg>';
  var COCHE = '<svg class="coche" viewBox="0 0 16 16" aria-hidden="true"><path d="M3.5 8.5l3 3 6-7"/></svg>';

  /* ------------------------------------------------------------------ poser des roues */
  Scenes.roues = function (K, defi) {
    var age = K.age(), T = Train(K), axes = defi.axes, zs = D.tiroir(defi), zmax = Math.max.apply(null, zs.concat([20]));
    var pieces = zs.map(function (z) { return piece(z, age, zmax); }), surAxe = axes.map(function () { return -1; }), n0 = 0, j = null, tGagne = 0, etaitBloque = false, compteurs = [];
    axes.forEach(function (a, i) { if (a.depart) { surAxe[i] = n0; pieces[n0].ou = i; n0++; } });
    function pose() { return surAxe.map(function (n) { return n < 0 ? 0 : pieces[n].z; }); }
    var cadre = (function () {
      var t = Train(K); t.sc = D.scene(defi, defi.solution);
      return t.cadre(axes.map(function (a) { return { x: a.x, y: a.y, z: 10 }; }).concat(D.scene(defi, D.depart(defi))));
    })();
    K.vue(cadre[0], cadre[1], cadre[2], cadre[3], 2.1);

    function dessine() {
      j = D.juge(defi, pose());
      T.calcule(j.scene);
      var s = '<g id="axes">';
      axes.forEach(function (a, i) {
        if (surAxe[i] >= 0) return;
        s += '<g class="axe" data-cible="' + i + '" tabindex="0" role="button" aria-label="Axe libre' + (a.machine ? ' : ' + MACHINES[a.machine] : a.moteur ? ' : le moteur' : '') + '" transform="translate(' + a.x + ' ' + a.y + ')">' +
          '<circle class="touche" r="30"/>' + (a.moteur ? '<circle class="socle" r="34"/>' : '') + '<circle class="trou" r="22"/>' +
          (a.machine ? '<g class="ombre-machine" transform="scale(.36)">' + G.machine(a.machine, 50) + '</g>' : a.moteur ? '<g class="moyeu">' + G.moyeu(10, { moteur: 1 }) + '</g>' : '<circle class="tige" r="6.5"/>') + '</g>';
      });
      s += '</g>' + T.svg({ label: age === '7', piece: function (k) { var a = j.scene[k].axeLibre; return a == null ? null : surAxe[a]; } }) + '<g id="fleches"></g><g id="aides"></g>';
      K.plateau.innerHTML = s; T.attache(); T.fleches('toutes');
      objectif();
    }
    function objectif() {
      var s = '';
      compteurs = [];
      if (defi.compte) s += '<span class="but" title="Le moteur">' + ECLAIR + '<b data-c="m">0 tour</b></span>';
      j.machines.forEach(function (m, i) {
        var txt = '';
        if (age === '7' && m.but) txt = (m.but.sens ? G.iconeSens(m.but.sens) : '') + (m.but.vite ? '<em>' + vite(m.but) + '</em>' : '');
        s += '<span class="but' + (m.ok ? ' ok' : '') + '" title="' + Maj(MACHINES[m.machine]) + '">' + vignette(m.machine) + txt + (defi.compte ? '<b data-c="' + i + '">0 tour</b>' : '') + COCHE + '</span>';
      });
      K.objectif(s);
      if (defi.compte) {
        var mot = -1; j.scene.forEach(function (r, k) { if (r.moteur) mot = k; });
        compteurs.push({ el: K.$('[data-c="m"]'), k: mot, n: -1 });
        j.machines.forEach(function (m, i) { compteurs.push({ el: K.$('[data-c="' + i + '"]'), k: m.i, n: -1 }); });
      }
    }
    var nbAides = 0;
    function scenAvec(n, i) {                             // la scène si la pièce n allait sur l'axe i
      var p = surAxe.map(function (m) { return m === n ? 0 : m < 0 ? 0 : pieces[m].z; }); p[i] = pieces[n].z;
      return D.scene(defi, p);
    }
    function rentre(n, i) {
      var sc = scenAvec(n, i), moi = null;
      sc.forEach(function (r) { if (r.axeLibre === i) moi = r; });
      return !sc.some(function (r) { return r !== moi && S.contact(r, moi) === 'chevauche'; });
    }
    function apres(i) {
      var res = j.res, k = -1, seule;
      K.coup();
      j.scene.forEach(function (r, m) { if (r.axeLibre === i) k = m; });
      if (res.bloque && !etaitBloque) { K.son('bloc'); K.message(age === '4' ? 'Oh ! Tout est coincé. Enlève une roue.' : 'Bloqué ! Des roues qui se touchent en triangle se coincent. Enlève-en une.', 'dit'); }
      else if (k >= 0) {
        seule = !res.contacts.some(function (c) { return c[0] === k || c[1] === k; }) && j.scene.length > 1;
        var rate = j.machines.filter(function (m) { return m.i >= 0 && res.roues[m.i].v && !m.ok; })[0];
        if (seule && pieces[surAxe[i]].z === defi.solution[i]) { /* la bonne roue, posée avant ses voisines : rien à reprocher */ }
        else if (seule) K.message(age === '4' ? 'Cette roue ne touche pas les autres : il en faut une plus grande.' : 'Les dents de cette roue ne touchent aucune autre roue.', 'dit');
        else if (rate && !j.gagne) {
          var e = res.roues[rate.i], nom = Maj(MACHINES[rate.machine]);
          K.message(rate.but.sens && e.sens !== rate.but.sens ? nom + ' tourne, mais pas dans le bon sens : une roue de plus ou de moins sur le chemin change le sens.' : nom + ' tourne, mais pas à la bonne vitesse : compare les nombres de dents.', 'dit');
        }
      }
      etaitBloque = res.bloque; tGagne = 0;
    }
    var sc = {
      cibleSous: function (pt, n) {
        var z = pieces[n].z, mieux = null, dm = Math.max(52, S.rayon(z) * 0.9);
        axes.forEach(function (a, i) { var d = S.dist(a, pt); if (d < dm) { dm = d; mieux = i; } });
        return mieux;
      },
      vise: function (i) {
        K.$$('.vise', K.plateau).forEach(function (g) { g.classList.remove('vise'); });
        if (i == null) return;
        var g = K.$('.axe[data-cible="' + i + '"]', K.plateau) || (surAxe[i] >= 0 ? K.$('.roue[data-piece="' + surAxe[i] + '"]', K.plateau) : null);
        if (g) g.classList.add('vise');
      },
      pose: function (n, i) {
        if (pieces[n].ou === i) return;
        if (!rentre(n, i)) {
          var a = axes[i];
          K.son('non'); K.erreur();
          K.message(age === '4' ? 'Cette roue est trop grande : elle ne rentre pas ici.' : 'Trop grande pour cet axe : elle cognerait sa voisine.', 'dit');
          K.$('#aides', K.plateau).innerHTML = '<g class="refuse" transform="translate(' + a.x + ' ' + a.y + ')"><path d="' + G.dents(pieces[n].z) + '"/></g>';
          K.plusTard(function () { var g = K.$('.refuse', K.plateau); if (g) g.remove(); }, 700);
          return;
        }
        if (surAxe[i] >= 0) pieces[surAxe[i]].ou = null;
        if (pieces[n].ou != null) surAxe[pieces[n].ou] = -1;
        surAxe[i] = n; pieces[n].ou = i;
        K.majTiroir(); dessine(); K.son('pose');
        var g = K.$('.roue[data-piece="' + n + '"]', K.plateau); if (g) g.classList.add('arrive');
        apres(i);
      },
      retire: function (n) {
        if (pieces[n].ou == null) return;
        surAxe[pieces[n].ou] = -1; pieces[n].ou = null;
        K.majTiroir(); dessine(); K.son('pop'); apres(-1);
      },
      tapePiece: function (n) { var c = K.choix(); if (c != null && c !== n) { K.choisit(null); sc.pose(c, pieces[n].ou); } else sc.retire(n); },
      fantome: function (n) { return fantomeDe(pieces[n], age); },
      aide: function () {
        var p = pose(), i, k;
        // le premier coup de pouce explique ; les suivants montrent la place et la roue
        if (age === '7' && defi.indice && !nbAides++) { K.message(defi.indice, 'dit'); return; }
        for (i = 0; i < axes.length; i++) if (p[i] && p[i] !== defi.solution[i]) {      // d'abord, enlever ce qui gêne
          K.anneau(axes[i].x, axes[i].y, S.rayon(p[i]) + 14); K.message('Cette roue n’est pas à sa place. Touche-la pour l’enlever.', 'dit'); return;
        }
        for (i = 0; i < axes.length; i++) if (!p[i] && defi.solution[i]) {
          if (age === '4' && !defi.montre && !nbAides++) {
            K.anneau(axes[i].x, axes[i].y, 34); K.message('Ici, il faut une roue qui touche ses voisines, sans les cogner. Regarde bien la place qu’il y a !', 'dit'); return;
          }
          K.anneau(axes[i].x, axes[i].y, S.rayon(defi.solution[i]) + 14, '<g class="spectre" transform="translate(' + axes[i].x + ' ' + axes[i].y + ')"><path d="' + G.dents(defi.solution[i]) + '"/></g>');
          for (k = 0; k < pieces.length; k++) if (pieces[k].ou == null && pieces[k].z === defi.solution[i]) { K.clin(k); break; }
          return;
        }
      },
      maj: function (dt, t) {
        T.maj(dt, t);
        compteurs.forEach(function (c) {
          if (!c.el || c.k < 0) return;
          var n = Math.floor(T.toursDe(c.k) + 0.02);
          if (n !== c.n) { c.n = n; c.el.textContent = tours(n); }
        });
        if (j.gagne && !K.fini()) {                          // avec les compteurs, on attend que chaque roue comptée ait fait un tour entier
          tGagne += dt;
          var pret = !defi.compte || tGagne > 5.5 || compteurs.every(function (c) { return !c.el || c.k < 0 || c.n >= 1; });
          if (tGagne > 1.7 && pret) K.reussi(200);
        }
      }
    };
    K.pieces(pieces); dessine(); etaitBloque = j.res.bloque;
    return sc;
  };

  /* ------------------------------------------------------------------ prévoir, puis regarder */
  var INDICES = {
    sens: 'Deux roues qui se touchent tournent en sens contraire. Suis le mouvement, roue après roue.',
    tours: 'Compte les dents : quand une roue avance d’une dent, sa voisine avance d’une dent aussi.',
    moteur: 'Compte les dents que doit faire passer la dernière roue, puis cherche combien de tours du moteur les fournissent.',
    repere: 'Chaque roue doit avoir fait un nombre entier de tours.',
    vite: 'Pour faire passer autant de dents, la roue qui en a le moins doit faire plus de tours.',
    bloque: 'Imagine le sens de chaque roue. La troisième peut-elle tourner à l’envers de ses deux voisines ?',
    rapide: 'Regarde le point blanc de chaque roue. Lequel fait ses tours le plus vite ?',
    lente: 'Regarde le point blanc de chaque roue. Lequel met le plus de temps à faire un tour ?'
  };
  Scenes.quiz = function (K, defi) {
    var age = K.age(), T = Train(K), q = defi.question, bonne = D.reponse(defi), aTours = q === 'tours' || q === 'moteur' || q === 'repere', but = defi.toursMoteur, demo = null, mot = 0, compteurs = [];
    var aToucher = q === 'rapide' || q === 'lente';
    T.calcule(D.scene(defi)); T.marche = aToucher;
    T.sc.forEach(function (r, k) { if (r.moteur) mot = k; });
    var c = T.cadre(); K.vue(c[0], c[1], c[2], c[3], 2.1);
    K.plateau.innerHTML = T.svg({ label: age === '7', cible: q === 'sens' || q === 'tours' ? defi.cible : -1, touche: aToucher }) + '<g id="fleches"></g><g id="aides"></g>';
    T.attache(); T.fleches(aTours ? '' : aToucher ? 'toutes' : 'moteur');
    if (aToucher) {                                       // pas de pari : la machine tourne, l'enfant observe et touche une roue
      T.allure = 1.5;
      return {
        aideParle: true,
        touche: function (v, el) {
          if (+v === bonne) { el.classList.add('choisie'); K.son('oui'); var r = T.sc[bonne]; K.anneau(r.x, r.y, S.rayon(r.z) + 14); K.reussi(700); return; }
          K.erreur(); K.son('non'); el.classList.remove('refus'); el.getBoundingClientRect(); el.classList.add('refus');
          K.message((q === 'rapide' ? 'Non, celle-ci tourne moins vite. ' : 'Non, celle-ci tourne plus vite. ') + defi.explique, 'dit');
        },
        aide: function () { K.message(INDICES[q], 'dit'); var r = T.sc[bonne]; if (K.erreurs() > 1) K.anneau(r.x, r.y, S.rayon(r.z) + 16); },
        maj: function (dt, t) { T.maj(dt, t); }
      };
    }

    var choix;
    if (q === 'sens') choix = [1, -1].map(function (v) {
      var comme = v === T.sc[mot].moteur;
      return { v: v, h: G.iconeSens(v) + (age === '7' ? '<span>' + (comme ? 'Comme le moteur' : 'À l’envers du moteur') + '</span>' : ''), nom: v > 0 ? 'Dans le sens des aiguilles d’une montre' : 'Dans l’autre sens' };
    });
    else if (aTours) choix = defi.choix.map(function (v) { return { v: v, h: '<span>' + tours(v) + '</span>' }; });
    else if (q === 'vite') {
      var za = T.sc[defi.paire[0]].z, zb = T.sc[defi.paire[1]].z;
      choix = [{ v: 0, h: '<span>' + (za < zb ? 'La petite' : 'La grande') + '</span>' }, { v: 1, h: '<span>' + (zb < za ? 'La petite' : 'La grande') + '</span>' }, { v: -1, h: '<span>Pareil</span>' }];
    } else choix = [{ v: true, h: '<span>Oui, ça tourne</span>' }, { v: false, h: '<span>Non, c’est bloqué</span>' }];
    K.commandes(choix.map(function (o) { return '<button type="button" class="rep' + (q === 'sens' ? ' sens' : '') + '" data-cmd="' + o.v + '"' + (o.nom ? ' aria-label="' + o.nom + '"' : '') + '>' + o.h + '</button>'; }).join(''));

    function compte() {
      var l = q === 'tours' ? [[mot, 'Moteur'], [defi.cible, 'Roue « ? »']] : q === 'moteur' ? [[mot, 'Moteur'], [defi.cible, T.sc[defi.cible].z + '\u00a0dents']] : q === 'repere' ? T.sc.map(function (r, k) { return [k, r.z + '\u00a0dents']; }) : q === 'vite' ? defi.paire.map(function (k) { return [k, T.sc[k].z + '\u00a0dents']; }) : [];
      K.objectif(l.map(function (o, i) { return '<span class="but neutre"><em>' + o[1] + '</em><b data-c="' + i + '">0 tour</b></span>'; }).join(''));
      compteurs = l.map(function (o, i) { return { el: K.$('[data-c="' + i + '"]'), k: o[0], n: -1 }; });
    }
    function boutons(actifs) { K.$$('#commandes .rep').forEach(function (b) { b.disabled = !actifs || b.classList.contains('faux'); }); }
    function fin() {
      var d = demo; demo = null;
      if (d.juste) { if (aTours) T.marche = false; K.reussi(150); return; }
      T.marche = false; T.t = 0; T.t0 = 0; T.maj(0, 0); T.fleches(aTours ? '' : 'moteur'); K.objectif('');
      K.message('Regarde bien… ' + defi.explique + ' Essaie encore !', 'dit');
      boutons(true);
    }
    return {
      aideParle: true,
      commande: function (v, b) {
        if (demo) return;
        var juste = String(bonne) === v;
        demo = { juste: juste, t: 0, duree: aTours ? 0 : q === 'bloque' ? 1.6 : 3.2 };
        if (!juste) { K.erreur(); b.classList.add('faux'); } else b.classList.add('juste');
        boutons(false);
        T.t = 0; T.t0 = 0; T.marche = true; if (q === 'moteur' || q === 'repere') but = +v;       // on essaie la réponse choisie : l'autre roue tombe juste, ou pas
        T.allure = aTours ? Math.max(1, but * T.zm / (ALLURE * 4.5)) : q === 'vite' ? 1.6 : 1;
        T.fleches('toutes'); compte();
        if (T.res.bloque) { K.son('bloc'); K.$$('.roue', K.plateau).forEach(function (g) { g.classList.add('coince'); }); } else K.son(juste ? 'oui' : 'part');
      },
      aide: function () {
        K.message(defi.indice || INDICES[q], 'dit');
        var r = T.sc[q === 'sens' || q === 'tours' || q === 'moteur' ? defi.cible : mot]; K.anneau(r.x, r.y, S.rayon(r.z) + 16);
      },
      maj: function (dt, t) {
        T.maj(dt, t);
        compteurs.forEach(function (c) { var n = Math.floor(T.toursDe(c.k) + 0.02); if (n !== c.n) { c.n = n; c.el.textContent = tours(n); } });
        if (!demo) return;
        demo.t += dt;
        if (aTours) {
          if (T.t >= but) { T.t = but; T.marche = false; T.maj(0, t); compteurs.forEach(function (c) { c.el.textContent = tours(Math.round(T.toursDe(c.k) * 10) / 10); }); if (!demo.pause) { demo.pause = demo.t; } }
          if (demo.pause && demo.t > demo.pause + 1.1) fin();
        } else if (demo.t > demo.duree) { if (T.res.bloque) K.$$('.coince', K.plateau).forEach(function (g) { g.classList.remove('coince'); }); fin(); }
      }
    };
  };

  /* ------------------------------------------------------------------ l'atelier libre */
  Scenes.libre = function (K) {
    var age = K.age(), T = Train(K), W = 900, H = 520, roues = [], etaitBloque = false;
    var modeles = [[10], [20], [30], [40], [20, 'manege'], [10, 'helice'], [20, 'musique'], [10, 'fleur']];
    var pieces = modeles.map(function (m) { var p = piece(m[0], age, 40, { machine: m[1] }); p.infini = true; return p; });
    function taille() {
      var z = K.plateau.parentNode.getBoundingClientRect(), debout = z.height > z.width * 1.05;
      W = debout ? 560 : 900; H = debout ? Math.max(560, Math.min(900, Math.round(560 * z.height / Math.max(1, z.width)))) : Math.max(400, Math.min(620, Math.round(900 * z.height / Math.max(1, z.width))));
      K.vue(0, 0, W, H, 2);
      roues.forEach(function (r) { r.x = Math.min(W - 20, r.x); r.y = Math.min(H - 20, r.y); });
    }
    function dessine() {
      T.calcule(roues);
      var s = '<rect class="etabli" x="4" y="4" width="' + (W - 8) + '" height="' + (H - 8) + '" rx="26"/>', x, y;
      for (y = 40; y < H; y += 60) for (x = 40; x < W; x += 60) s += '<circle class="pt" cx="' + x + '" cy="' + y + '" r="3"/>';
      K.plateau.innerHTML = s + T.svg({ label: age === '7', piece: function (k) { return k; }, nomPlus: ', touche pour l’enlever, glisse pour la déplacer' }) + '<g id="fleches"></g><g id="aides"></g>';
      var m = K.$('.roue.moteur', K.plateau); if (m) m.setAttribute('aria-label', 'Le moteur : touche pour changer de sens');
      T.attache(); T.fleches('toutes');
      var n = T.res.roues.filter(function (e) { return e.v; }).length;
      K.objectif('<span class="but neutre"><b>' + n + (n > 1 ? ' roues tournent' : ' roue tourne') + '</b></span>');
      if (T.res.bloque && !etaitBloque) { K.son('bloc'); K.message('Bloqué ! Regarde les roues qui tremblent : enlève-en une.', 'dit'); }
      etaitBloque = T.res.bloque;
    }
    // la meilleure place près du doigt : collée à une ou deux roues voisines, sans en chevaucher aucune
    function accroche(pt, z, sauf) {
      var r = S.rayon(z), autres = roues.filter(function (_, k) { return k !== sauf; }), cands = [], i, k;
      function libre(p) {
        if (p.x < r * 0.5 || p.y < r * 0.5 || p.x > W - r * 0.5 || p.y > H - r * 0.5) return false;
        return autres.every(function (a) { var c = S.contact({ x: p.x, y: p.y, z: z }, a); return c === '' || c === 'touche'; });
      }
      autres.forEach(function (a) {
        var d = S.dist(a, pt) || 1, s = S.rayon(a.z) + r;
        cands.push({ x: a.x + (pt.x - a.x) * s / d, y: a.y + (pt.y - a.y) * s / d, k: 1 });
      });
      for (i = 0; i < autres.length; i++) for (k = i + 1; k < autres.length; k++) {
        var a = autres[i], b = autres[k], ra = S.rayon(a.z) + r, rb = S.rayon(b.z) + r, d = S.dist(a, b);
        if (d < 1 || d > ra + rb || d < Math.abs(ra - rb)) continue;
        var l = (ra * ra - rb * rb + d * d) / (2 * d), h = Math.sqrt(Math.max(0, ra * ra - l * l)), ux = (b.x - a.x) / d, uy = (b.y - a.y) / d;
        cands.push({ x: a.x + l * ux - h * uy, y: a.y + l * uy + h * ux, k: 0.7 }, { x: a.x + l * ux + h * uy, y: a.y + l * uy - h * ux, k: 0.7 });
      }
      cands.forEach(function (c) { c.d = S.dist(c, pt) * c.k; });
      cands.sort(function (u, v) { return u.d - v.d; });
      for (i = 0; i < cands.length; i++) if (cands[i].d < 60 && libre(cands[i])) return { x: G.f(cands[i].x), y: G.f(cands[i].y) };
      return libre(pt) ? { x: G.f(pt.x), y: G.f(pt.y) } : null;
    }
    var sc = {
      taille: function () { taille(); dessine(); },
      cibleSous: function (pt, n, src) { if (pt.x < -10 || pt.y < -10 || pt.x > W + 10 || pt.y > H + 10) return null; return accroche(pt, src === 'piece' ? roues[n].z : pieces[n].z, src === 'piece' ? n : -1); },
      vise: function (p, n, src) {
        var a = K.$('#aides', K.plateau); if (!a) return;
        a.innerHTML = p ? '<g class="spectre" transform="translate(' + p.x + ' ' + p.y + ')"><path d="' + G.dents(src === 'piece' ? roues[n].z : pieces[n].z) + '"/></g>' : '';
      },
      pose: function (n, p, src) {
        if (src === 'piece') { roues[n].x = p.x; roues[n].y = p.y; }
        else {
          if (roues.length >= 16) { K.son('non'); K.message('L’établi est plein ! Enlève d’abord une roue.', 'dit'); return; }
          roues.push({ x: p.x, y: p.y, z: pieces[n].z, machine: pieces[n].machine });
        }
        K.son('pose'); dessine();
      },
      retire: function (n) { if (roues[n].moteur) { dessine(); return; } roues.splice(n, 1); K.son('pop'); dessine(); },
      tapePiece: function (n) {
        if (roues[n].moteur) { roues[n].moteur = -roues[n].moteur; K.son('tic'); dessine(); return; }
        sc.retire(n);
      },
      tapeFond: function (pt) {
        var c = K.choix(); if (c == null || !pt) return;
        var p = accroche(pt, pieces[c].z, -1);
        if (p) sc.pose(c, p, 'tiroir'); else K.son('non');
      },
      fantome: function (n, src) { return fantomeDe(src === 'piece' ? roues[n] : pieces[n], age); },
      maj: function (dt, t) { T.maj(dt, t); }
    };
    taille();
    roues.push({ x: Math.round(W * 0.3), y: Math.round(H * 0.5), z: 20, moteur: 1 }, { x: Math.round(W * 0.3) + 120, y: Math.round(H * 0.5), z: 20 }, { x: Math.round(W * 0.3) + 210, y: Math.round(H * 0.5), z: 10, machine: 'helice' });
    K.pieces(pieces); dessine();
    return sc;
  };
})();
