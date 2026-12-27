// L’atelier des engrenages : les scènes sans roues dentées.
//   lourd, bascule — la bascule des robots (4 ans) et le levier gradué (7 ans) : poids × distance de chaque côté ;
//   pente          — la bille sur la planche : plus elle part de haut, plus elle roule loin ;
//   poulie         — la poulie simple et le palan : tirer vers le bas, deux fois plus facile mais deux fois plus de corde ;
//   plan           — le plan incliné : pousser un chariot sur une planche, moins fort mais plus longtemps.
// Les règles (qui gagne, qui penche, jusqu'où roule la bille) viennent de sim.js et defis.js.
(function () {
  'use strict';
  var S = window.Sim, D = window.Defis, G = window.Dessin, Scenes = window.Scenes = window.Scenes || {};
  var ENCRE = G.ENCRE;
  function virgule(v) { return v.toFixed(1).replace('.', ','); }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }

  /* ------------------------------------------------------------------ la bascule et le levier */
  function bascule(K, defi, lourd) {
    var age = K.age(), bras = defi.bras || 3, P = bras === 3 ? 76 : 62, demi = bras * P + 36, CX = 360, CY = 250, SOL = 322, AMAX = Math.asin((SOL - CY - 12) / demi);
    var petit = age === '4', a = 0, va = 0, tCalme = 0, juge = false, mystere = defi.mode === 'inconnu', essai = null, bouton = null, pose = (defi.pieces || []).map(function () { return 0; }), places = lourd || mystere ? [] : D.places(defi), poutre;
    var fixes = lourd ? [{ d: -2, p: defi.caisses[0] }, { d: 2, p: defi.caisses[1] }] : defi.fixes;
    K.vue(CX - demi - 16, 74, 2 * demi + 32, 276, 2);

    function objet(p, c) { return c.caisse ? G.caisse(50, '#d99a5b', c.inconnu && essai == null ? '?' : String(c.inconnu ? essai : p)) : petit ? G.robotPoids(p) : G.poids(p); }
    function etat() { return lourd ? { levier: S.levier(fixes), gagne: false, complet: false } : mystere ? (function () { var l = D.suppose(defi, essai); return { levier: l, gagne: essai != null && !l.penche, complet: essai != null, charges: fixes }; })() : D.pese(defi, pose); }
    function monde(d, h) { var x = d * P, y = -9 - (h || 0); return { x: CX + x * Math.cos(a) - y * Math.sin(a), y: CY + x * Math.sin(a) + y * Math.cos(a) }; }
    function dessine() {
      var s = '<path class="sol" d="M' + (CX - demi - 12) + ' ' + SOL + 'H' + (CX + demi + 12) + '"/><path d="M' + CX + ' ' + (CY + 2) + 'L' + (CX - 36) + ' ' + SOL + 'H' + (CX + 36) + 'Z" fill="#ff6b5e" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
        '<g id="poutre"><rect x="' + -demi + '" y="-9" width="' + 2 * demi + '" height="18" rx="8" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/><circle r="6" fill="' + ENCRE + '"/>', d, k;
      for (d = -bras; d <= bras; d++) {
        if (!d) continue;
        if (petit) s += '<rect x="' + (d * P - 25) + '" y="-15" width="50" height="9" rx="4.5" fill="' + (d < 0 ? '#6fa8ff' : '#ff9ad5') + '" stroke="' + ENCRE + '" stroke-width="2.5"/>';
        else s += '<path d="M' + d * P + ' -9v6" stroke="' + ENCRE + '" stroke-width="2.5"/><text class="grad" x="' + d * P + '" y="7">' + Math.abs(d) + '</text>';
      }
      fixes.forEach(function (c, i) {
        if (lourd) s += '<g class="caisse-choix" data-touche="' + i + '" tabindex="0" role="button" aria-label="La caisse ' + (i ? 'rose, à droite' : 'bleue, à gauche') + '" transform="translate(' + c.d * P + ' -9)"><rect class="touche" x="-36" y="-66" width="72" height="72"/><g class="corps">' +
          G.caisse(54, i ? '#ff9ad5' : '#6fa8ff') + '</g></g>';
        else s += '<g transform="translate(' + c.d * P + ' -9)">' + objet(c.p, c) + '</g>';
      });
      places.forEach(function (d2) {
        var n = pose.indexOf(d2);
        if (n >= 0) s += '<g class="mienne" data-piece="' + n + '" tabindex="0" role="button" aria-label="' + nom(defi.pieces[n]) + ', à la place ' + d2 + ' : touche pour l’enlever" transform="translate(' + d2 * P + ' -9)">' +
          '<rect class="touche" x="' + -P / 2 + '" y="-96" width="' + P + '" height="110"/>' + objet(defi.pieces[n], {}) + '</g>';
        else s += '<g class="place" data-cible="' + d2 + '" tabindex="0" role="button" aria-label="Place libre numéro ' + d2 + ' en partant du milieu" transform="translate(' + d2 * P + ' -9)">' +
          '<rect class="touche" x="' + -P / 2 + '" y="-96" width="' + P + '" height="110"/><rect class="creux" x="' + (-P / 2 + 5) + '" y="-62" width="' + (P - 10) + '" height="60" rx="12"/><path class="vers" d="M0 -44v22M-8 -30l8 9 8-9"/></g>';
      });
      K.plateau.innerHTML = s + '</g><g id="aides"></g>';
      poutre = K.$('#poutre', K.plateau); tourne();
      if (!petit && !lourd) compte();
    }
    function tourne() { poutre.setAttribute('transform', 'translate(' + CX + ' ' + CY + ') rotate(' + (a * 180 / Math.PI).toFixed(2) + ')'); }
    function nom(p) { return petit ? ['', 'Le petit robot', 'Le robot moyen', 'Le gros robot'][p] : 'Le poids de ' + p; }
    function compte() {
      var e = etat(), g = [], dr = [];
      e.charges.forEach(function (c) { (c.d < 0 ? g : dr).push((c.inconnu ? essai == null ? '?' : essai : c.p) + ' × ' + Math.abs(c.d)); });
      var ok = defi.but === 'soulever' ? e.levier.droite > e.levier.gauche : e.levier.droite === e.levier.gauche;
      K.objectif('<span class="but neutre"><em>Gauche</em><b>' + g.join(' + ') + (mystere && essai == null ? '' : ' = ' + e.levier.gauche) + '</b></span><span class="but neutre' + (ok && e.complet ? ' ok' : '') + '"><em>Droite</em><b>' + (dr.length ? dr.join(' + ') + ' = ' + e.levier.droite : '0') + '</b></span>');
    }
    function conseil(e) {
      var l = e.levier, g = l.gauche, dr = l.droite;
      if (mystere) return 'Si la caisse pesait ' + essai + ', il y aurait ' + g + ' à gauche et ' + dr + ' à droite : le levier pencherait.';
      if (petit) return dr > g ? 'Trop lourd du côté rose ! Rapproche un robot du milieu.' : 'Pas assez lourd du côté rose ! Éloigne un robot du milieu.';
      if (defi.unSeul) return 'À gauche ' + g + ', à droite ' + dr + ' : il faut un poids plus ' + (dr > g ? 'léger.' : 'lourd.');
      if (defi.but === 'soulever') return dr === g ? 'Égalité, ' + g + ' contre ' + dr + ' : la caisse ne décolle pas encore. Éloigne le poids du pivot.' : 'À gauche ' + g + ', à droite ' + dr + ' : pas assez. Éloigne le poids du pivot.';
      return 'À gauche ' + g + ', à droite ' + dr + ' : ' + (dr > g ? 'rapproche un poids du pivot.' : 'éloigne un poids du pivot.');
    }
    var nbAides = 0;
    var sc = {
      aideParle: lourd,
      cibleSous: function (pt) {
        var mieux = null, dm = P * 0.75 + 30;
        places.forEach(function (d) { var m = monde(d, 34), dd = Math.abs(pt.x - m.x) + Math.max(0, Math.abs(pt.y - m.y) - 50) * 0.6; if (dd < dm) { dm = dd; mieux = d; } });
        return mieux;
      },
      vise: function (d) {
        K.$$('.vise', K.plateau).forEach(function (g) { g.classList.remove('vise'); });
        var g = d == null ? null : K.$('[data-cible="' + d + '"]', K.plateau); if (g) g.classList.add('vise');
      },
      pose: function (n, d) {
        if (pose[n] === d) return;
        var m = pose.indexOf(d); if (m >= 0) pose[m] = 0;
        if (defi.unSeul) pose = pose.map(function () { return 0; });
        pose[n] = d; sc.range(); K.son('toc');
      },
      retire: function (n) { if (!pose[n]) return; pose[n] = 0; sc.range(); K.son('pop'); },
      tapePiece: function (n) { var c = K.choix(); if (c != null && c !== n) { K.choisit(null); sc.pose(c, pose[n]); } else sc.retire(n); },
      range: function () { K.pieces(pieces.map(function (p, n) { p.ou = pose[n] || null; return p; })); dessine(); juge = false; tCalme = 0; K.coup(); },
      touche: function (v, el) {
        if (+v === defi.reponse) { el.classList.add('saute'); K.son('oui'); K.reussi(600); return; }
        K.erreur(); K.son('non'); el.classList.remove('refus'); el.getBoundingClientRect(); el.classList.add('refus');
        K.message('Non : cette caisse monte, elle est plus légère. La plus lourde descend.', 'dit');
      },
      commande: function (v, b) {
        if (essai != null) return;
        essai = +v; bouton = b; K.$$('#commandes .rep').forEach(function (x) { x.disabled = true; }); dessine(); juge = false; tCalme = 0; K.son('toc');
      },
      aide: function () {
        if (mystere) {
          var c0 = fixes.filter(function (c) { return c.inconnu; })[0], m0 = monde(c0.d, 27); K.anneau(m0.x, m0.y, 42);
          K.message(!nbAides++ ? 'À l’équilibre, les deux côtés ont le même total de poids × distance.' : 'Calcule le total de droite, enlève ce que tu connais à gauche, puis divise par ' + -c0.d + ', la distance de la caisse.', 'dit'); return;
        }
        if (lourd) { var m = monde(fixes[defi.reponse].d, 27); if (K.erreurs()) K.anneau(m.x, m.y, 46); K.message('Le côté le plus lourd descend. Quelle caisse est en bas ?', 'dit'); return; }
        // le premier coup de pouce explique ; les suivants montrent la place
        if (!nbAides++ && !(petit && defi.montre) && !K.erreurs()) {
          K.message(petit ? 'Plus un robot est loin du milieu, plus il fait pencher la bascule. Essaie une place !' :
            defi.but === 'soulever' ? 'Multiplie chaque poids par sa distance au pivot : à droite, il faut un total plus grand qu’à gauche.' :
              'Multiplie chaque poids par sa distance au pivot : il faut le même total des deux côtés.', 'dit');
          return;
        }
        for (var n = 0; n < pose.length; n++) {
          var d = defi.solution[n]; if (!d || pose[n] === d) continue;
          if (defi.pieces.some(function (p, k) { return k !== n && p === defi.pieces[n] && pose[k] === d; })) continue;     // un jumeau y est déjà
          var m2 = monde(d, 30); K.anneau(m2.x, m2.y, 40); if (!pose[n]) K.clin(n); return;
        }
      },
      maj: function (dt) {
        var e = etat(), cible = e.levier.penche * AMAX;
        va += ((cible - a) * 34 - va * 5.2) * dt; a += va * dt;
        if (Math.abs(a) > AMAX) { a = AMAX * (a > 0 ? 1 : -1); if (Math.abs(va) > 0.5) K.son('toc'); va = -va * 0.22; }
        tourne();
        if (lourd || K.fini()) return;
        if (Math.abs(a - cible) < 0.012 && Math.abs(va) < 0.03) tCalme += dt; else tCalme = 0;
        if (tCalme > 0.45 && !juge && e.complet) {
          juge = true;
          if (e.gagne) K.reussi(300); else { K.erreur(); K.son('non'); K.message(conseil(e), 'dit'); if (K.erreurs() > 1) K.aideBientot(); if (mystere) K.plusTard(function () { bouton.classList.add('faux'); essai = null; K.$$('#commandes .rep').forEach(function (x) { x.disabled = x.classList.contains('faux'); }); dessine(); }, 1500); }
        }
      }
    };
    var pieces = (defi.pieces || []).map(function (p) {
      return petit ? { html: '<g transform="translate(0 44)">' + G.robotPoids(p) + '</g>', vb: '-50 -50 100 100', r: 50, nom: nom(p), ou: null } :
        { html: '<g transform="translate(0 24)">' + G.poids(p) + '</g>', vb: '-32 -32 64 64', r: 32, nom: nom(p), ou: null };
    });
    K.pieces(pieces); dessine();
    if (mystere) K.commandes(defi.choix.map(function (p) { return '<button type="button" class="rep" data-cmd="' + p + '" aria-label="La caisse pèse ' + p + '"><span>' + p + '</span></button>'; }).join(''));
    return sc;
  }
  Scenes.bascule = function (K, defi) { return bascule(K, defi, false); };
  Scenes.lourd = function (K, defi) { return bascule(K, defi, true); };

  /* ------------------------------------------------------------------ la bille sur la pente */
  Scenes.pente = function (K, defi) {
    var SOL = 320, XP = 70, XF = 250, R = 14, cran = defi.depart, etat = 'pret', anim = null, rate = 0, el = {};
    var bons = []; for (var c = 1; c <= D.CRANS; c++) if (D.roule(defi, c) === 'gagne') bons.push(c);
    // écran debout : de près quand la cloche arrête la bille, et l'on voit le parquet jusqu'à nos pieds
    var haute = innerHeight > innerWidth * 1.3, LARG = haute && defi.but === 'cloche' ? Math.min(790, XF + defi.a * S.CASE + 90) : 790, HAUT = haute ? LARG * 1.12 : 286, DEB = haute ? SOL - HAUT * .62 : 96;
    K.vue(0, DEB, LARG, HAUT, 2);
    function geo() { var h = cran * S.CRAN, L = Math.sqrt(S.BASE * S.BASE + h * h); return { h: h, L: L, sin: h / L, cos: S.BASE / L }; }
    function dessine() {
      var s = '', k, xa = XF + defi.a * S.CASE;
      // le sol : parquet lisse ou tapis qui gratte
      s += '<rect x="0" y="' + SOL + '" width="' + LARG + '" height="' + (DEB + HAUT - SOL) + '" fill="#d99a5b"/>' + (haute ? '<path d="M0 ' + (SOL + 70) + 'H' + LARG + 'M0 ' + (SOL + 150) + 'H' + LARG + 'M' + LARG * .2 + ' ' + (SOL + 70) + 'v80M' + LARG * .65 + ' ' + (SOL + 70) + 'v80M' + LARG * .42 + ' ' + (SOL + 150) + 'V' + (DEB + HAUT) + '" stroke="#c07f41" stroke-width="3"/>' : '') + '<path d="M0 ' + SOL + 'H' + LARG + '" stroke="' + ENCRE + '" stroke-width="3"/>';
      if (defi.rugueux) {
        s += '<rect x="' + (XF + 24) + '" y="' + (SOL - 5) + '" width="' + (790 - XF - 24) + '" height="67" fill="#63b376"/><path d="M' + (XF + 24) + ' ' + (SOL - 5) + 'H790" stroke="' + ENCRE + '" stroke-width="3"/>';
        for (k = XF + 30; k < 790; k += 9) s += '<path d="M' + k + ' ' + (SOL - 5) + 'l' + (k % 2 ? 2 : -2) + ' -6" stroke="#3f8f55" stroke-width="2.5" stroke-linecap="round"/>';
      }
      for (k = 1; k <= 6 && XF + k * S.CASE < LARG; k++) s += '<path d="M' + (XF + k * S.CASE) + ' ' + (SOL + 8) + 'v10" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round" opacity=".35"/>';
      // le poteau à crans
      s += '<rect x="' + (XP - 9) + '" y="' + (SOL - 5.6 * S.CRAN) + '" width="18" height="' + 5.6 * S.CRAN + '" rx="6" fill="#8fa3b5" stroke="' + ENCRE + '" stroke-width="3"/>';
      for (k = 1; k <= D.CRANS; k++) s += '<circle class="cran-trou" cx="' + XP + '" cy="' + (SOL - k * S.CRAN) + '" r="5"/>';
      // le but
      if (defi.but === 'cloche') s += '<g transform="translate(' + (xa + R + 12) + ' ' + SOL + ')"><path d="M26 0V-86H2" fill="none" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><path d="M14 0H38" stroke="' + ENCRE + '" stroke-width="6" stroke-linecap="round"/>' +
        '<g id="cloche"><path d="M2 -86v10" stroke="' + ENCRE + '" stroke-width="3"/><path d="M2 -78C-14 -78 -15 -52 -19 -40H23C19 -52 18 -78 2 -78Z" fill="#ffd24d" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/><circle cx="2" cy="-36" r="5.5" fill="#ff6b5e" stroke="' + ENCRE + '" stroke-width="2.5"/></g></g>';
      else s += '<rect x="' + (xa - 36) + '" y="' + (SOL - (defi.rugueux ? 9 : 4)) + '" width="72" height="8" rx="4" fill="#ffd24d" stroke="' + ENCRE + '" stroke-width="3"/>' +
        '<path id="etoile" transform="translate(' + xa + ' ' + (SOL + 36) + ')" d="M0 -19l5.6 12 13 1.4-9.7 8.8 2.7 12.8L0 8.6-11.6 15l2.7-12.8-9.7-8.8 13-1.4z" fill="#ffd24d" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>';
      s += '<path id="planche" fill="#c98548" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
        '<g id="bille"><g id="roulis"><circle r="' + R + '" fill="#3d8bd9" stroke="' + ENCRE + '" stroke-width="3"/><path d="M-9.5 -9.5A13.5 13.5 0 0 1 9.5 -9.5" fill="none" stroke="#bfe0ff" stroke-width="4" stroke-linecap="round"/><circle cx="0" cy="6" r="3" fill="#1d5fa8"/></g></g>' +
        '<g id="poignee" data-saisie="rampe" tabindex="0" role="button" aria-label="Le haut de la planche : glisse pour la pencher, ou appuie sur Entrée pour la lever d’un cran"><circle class="touche" r="50"/><circle r="11" fill="#ff6b5e" stroke="' + ENCRE + '" stroke-width="3"/>' +
        '<path class="vers" d="M0 -19l-8-9M0 -19l8-9M0 19l-8 9M0 19l8 9" transform="rotate(0)"/></g><g id="aides"></g>';
      K.plateau.innerHTML = s;
      ['planche', 'bille', 'roulis', 'poignee', 'cloche', 'etoile'].forEach(function (i) { el[i] = K.$('#' + i, K.plateau); });
      place();
    }
    function place() {
      var g = geo(), px = XP, py = SOL - g.h, ux = -g.cos, uy = -g.sin, nx = g.sin, ny = -g.cos, ex = px + ux * 44, ey = py + uy * 44;
      el.planche.setAttribute('d', 'M' + G.f(ex) + ' ' + G.f(ey) + 'L' + XF + ' ' + SOL + 'L' + G.f(XF - nx * 9) + ' ' + G.f(SOL - ny * 9 + 0) + 'L' + G.f(ex - nx * 9) + ' ' + G.f(ey - ny * 9) + 'Z');
      el.poignee.setAttribute('transform', 'translate(' + G.f(ex - nx * 4.5) + ' ' + G.f(ey - ny * 4.5) + ')');
      if (etat === 'pret') billeA(0, 0);
    }
    // la bille après s pixels sur la planche, puis x pixels sur le sol
    function billeA(s, x) {
      var g = geo(), cx, cy;
      if (x <= 0) { cx = XP + g.cos * s + g.sin * R; cy = SOL - g.h + g.sin * s - g.cos * R; }
      else { cx = XF + g.sin * R + x; cy = SOL - R * (g.cos + (1 - g.cos) * Math.min(1, x / 18)) - (defi.rugueux && x > 20 ? 5 : 0); }
      el.bille.setAttribute('transform', 'translate(' + G.f(cx) + ' ' + G.f(cy) + ')');
      el.roulis.setAttribute('transform', 'rotate(' + G.f((s + Math.max(0, x)) / R * 180 / Math.PI) + ')');
      return cx;
    }
    function regle(n) {
      n = borne(n, 1, D.CRANS); if (n === cran || etat !== 'pret') return;
      cran = n; K.son('tic'); place(); K.coup(); boutons();
    }
    function boutons() {
      var b = K.$('[data-cmd="moins"]'), p = K.$('[data-cmd="plus"]'), l = K.$('[data-cmd="lache"]');
      if (!b) return;
      b.disabled = etat !== 'pret' || cran <= 1; p.disabled = etat !== 'pret' || cran >= D.CRANS; l.disabled = etat !== 'pret';
    }
    function lache() {
      if (etat !== 'pret') return;
      var b = S.bille(cran, defi.rugueux), g = geo(), plat = b.d - g.sin * R, arret = defi.but === 'cloche' && b.cases >= defi.a - 0.01 ? defi.a * S.CASE - g.sin * R : null;
      etat = 'roule'; boutons(); K.coup();
      anim = { t: 0, b: b, plat: plat, arret: arret, issue: D.roule(defi, cran) };
      K.son('roule', b.t1 + b.t2);
    }
    function fin() {
      var issue = anim.issue; anim = null;
      if (issue === 'gagne') {
        etat = 'fini';
        if (el.etoile) { el.etoile.classList.add('gagne'); var p = K.versEcran(XF + defi.a * S.CASE, SOL + 30); K.eclats(p[0], p[1], 18, '#ffd24d'); K.son('oui'); }
        K.reussi(500); return;
      }
      rate++; K.erreur(); K.son('non');
      K.message(issue === 'court' ? 'Pas assez loin ! Penche plus la planche.' : 'Trop loin ! Penche moins la planche.', 'dit');
      K.plusTard(function () { etat = 'pret'; place(); boutons(); K.aideBientot(); }, 1500);
    }
    var sc = {
      commande: function (v) { if (v === 'plus') regle(cran + 1); else if (v === 'moins') regle(cran - 1); else lache(); },
      saisit: function () { return etat === 'pret'; },
      glisse: function (pt) { regle(Math.round((SOL - pt.y - 26) / S.CRAN)); },
      lache: function () {},
      clavier: function () { regle(cran >= D.CRANS ? 1 : cran + 1); },
      aide: function () {
        if (etat !== 'pret') return;
        var mieux = bons.reduce(function (m, b) { return Math.abs(b - cran) < Math.abs(m - cran) ? b : m; }, bons[0]);
        if (mieux === cran) { K.clinCmd('lache'); return; }
        K.clinCmd(mieux > cran ? 'plus' : 'moins');
        if (rate > 1 || K.age() === '7') K.anneau(XP, SOL - mieux * S.CRAN, 17);
      },
      maj: function (dt) {
        if (!anim) return;
        var b = anim.b, x; anim.t += dt;
        if (anim.t < b.t1) { billeA(0.5 * b.a1 * anim.t * anim.t, 0); return; }
        var u = Math.min(1, (anim.t - b.t1) / b.t2); x = anim.plat * (1 - (1 - u) * (1 - u));
        if (anim.arret != null && x >= anim.arret) {
          billeA(b.longueur, anim.arret); K.son('ding');
          if (el.cloche) el.cloche.classList.add('sonne');
          fin(); return;
        }
        billeA(b.longueur, Math.max(0.01, x));
        if (u >= 1) { K.son('toc'); fin(); }
      }
    };
    K.commandes('<button type="button" class="rond" data-cmd="moins" aria-label="Moins penché"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 9l7 8 7-8"/></svg></button>' +
      '<button type="button" class="rond" data-cmd="plus" aria-label="Plus penché"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 15l7-8 7 8"/></svg></button>' +
      '<button type="button" class="action" data-cmd="lache"><svg viewBox="0 0 34 24" aria-hidden="true"><circle cx="9" cy="12" r="7.5" fill="#3d8bd9" stroke-width="2.5"/><path d="M20 12h11M26 7l5 5-5 5" fill="none"/></svg><span>Lâcher la bille</span></button>');
    dessine(); boutons();
    return sc;
  };

  /* ------------------------------------------------------------------ la poulie et le palan */
  Scenes.poulie = function (K, defi) {
    var SOL = 400, M = 56, H = defi.hauteur * M, XC = 250, XH = 330, T = 64, brins = defi.brins || 0, s = 0, robot = defi.mode === 'systeme' ? defi.robot : null, accroche = false;
    var anim = null, glisse = 0, prise = null, el = {}, cric = 0, occupe = false;
    K.vue(30, 8, 456, 410, 1.9);
    function h0() { return brins >= 2 ? 96 : 170; }
    function max() { return brins * H; }
    // un palan à 3 ou 4 brins : les poulies fixes, les poulies mobiles et les x des brins qui portent la caisse
    function plusieurs() {
      var fixes = [255, 315], mob = brins === 4 ? [225, 285] : [285], x = brins === 4 ? [210, 240, 270, 300] : [240, 270, 300], P = G.poulie(13), o = '';
      fixes.forEach(function (c) { o += '<path d="M' + c + ' 42V84" stroke="' + ENCRE + '" stroke-width="5"/>'; });
      x.forEach(function (v, i) { o += '<line class="corde brin" x1="' + v + '" x2="' + v + '" y1="' + (brins === 4 && !i ? 42 : 84) + '"/>'; });
      fixes.forEach(function (c) { o += '<path class="corde" d="M' + (c - 15) + ' 84A15 15 0 0 1 ' + (c + 15) + ' 84"/><g transform="translate(' + c + ' 84)"><g class="po">' + P + '</g></g>'; });
      o += '<line class="corde" id="c3" x1="' + XH + '" x2="' + XH + '" y1="84"/><g id="mobile"><path d="M' + XC + ' 0V30" stroke="' + ENCRE + '" stroke-width="5"/><path d="M' + (brins === 4 ? 225 : 240) + ' 0H285" stroke="' + ENCRE + '" stroke-width="7" stroke-linecap="round"/>';
      mob.forEach(function (c) { o += '<path class="corde" d="M' + (c - 15) + ' 0A15 15 0 0 0 ' + (c + 15) + ' 0"/><g transform="translate(' + c + ' 0)"><g class="po">' + P + '</g></g>'; });
      return o + '</g>';
    }
    function dessine() {
      var o = '', k;
      XC = brins === 4 ? 255 : brins === 3 ? 270 : 250;
      o += '<rect x="40" y="18" width="436" height="24" rx="8" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/><rect x="40" y="42" width="14" height="' + (SOL - 42) + '" fill="#8fa3b5" stroke="' + ENCRE + '" stroke-width="3"/>' +
        '<path class="sol" d="M34 ' + SOL + 'H482"/>';
      // l'étagère et la règle des hauteurs
      o += '<rect x="54" y="' + (SOL - H) + '" width="130" height="11" rx="4" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/><path d="M60 ' + (SOL - H + 11) + 'l22 26M60 ' + (SOL - H + 40) + 'v-29" fill="none" stroke="' + ENCRE + '" stroke-width="3"/>';
      for (k = 0; k <= defi.hauteur; k++) o += '<path d="M190 ' + (SOL - k * M) + 'h14" stroke="' + ENCRE + '" stroke-width="2.5"/><text class="regle" x="193" y="' + (SOL - k * M - 5) + '">' + k + '\u00a0m</text>';
      o += '<path d="M197 ' + SOL + 'V' + (SOL - H) + '" stroke="' + ENCRE + '" stroke-width="2.5"/>';
      if (!brins) o += '<path d="M290 42v14" stroke="' + ENCRE + '" stroke-width="5"/><circle cx="290" cy="64" r="8" fill="none" stroke="' + ENCRE + '" stroke-width="4"/><g class="quoi" transform="translate(290 106)"><circle r="16"/><text y="7.5">?</text></g>';
      else if (brins === 1) o += '<path d="M290 42V84" stroke="' + ENCRE + '" stroke-width="6"/><g id="brin-g"><line class="corde" id="c1" x1="' + XC + '" x2="' + XC + '" y1="84"/></g><path class="corde" d="M250 84A40 40 0 0 1 330 84"/>' +
        '<g transform="translate(290 84)"><g id="pf">' + G.poulie(40 - 3) + '</g></g><line class="corde" id="c3" x1="' + XH + '" x2="' + XH + '" y1="84"/>';
      else if (brins > 2) o += plusieurs();
      else o += '<path d="M300 42V84" stroke="' + ENCRE + '" stroke-width="6"/><path d="M224 42h12" stroke="' + ENCRE + '" stroke-width="6" stroke-linecap="round"/><line class="corde" id="c0" x1="230" x2="230" y1="42"/><line class="corde" id="c1" x1="270" x2="270" y1="84"/>' +
        '<path class="corde" d="M270 84A30 30 0 0 1 330 84"/><g transform="translate(300 84)"><g id="pf">' + G.poulie(30 - 3) + '</g></g><line class="corde" id="c3" x1="' + XH + '" x2="' + XH + '" y1="84"/>' +
        '<g id="mobile"><path class="corde" d="M230 0A20 20 0 0 0 270 0"/><path d="M250 0V30" stroke="' + ENCRE + '" stroke-width="5"/><g transform="translate(250 0)"><g id="pm">' + G.poulie(20 - 3) + '</g></g></g>';
      o += '<g id="charge">' + (brins === 1 ? '<path d="M0 ' + -(T + 8) + 'v8" stroke="' + ENCRE + '" stroke-width="4"/>' : '') + G.caisse(T, '#d99a5b', defi.charge + '\u00a0kg') + '</g>';
      if (brins) o += '<g id="poignee"' + (defi.mode === 'tirer' ? ' data-saisie="corde" tabindex="0" role="button" aria-label="La poignée de la corde : glisse-la vers le bas, ou appuie sur Entrée pour tirer"' : '') + '><circle class="touche" cy="12" r="36"/>' +
        '<circle cy="12" r="12" fill="none" stroke="#ff6b5e" stroke-width="6"/><circle cy="12" r="12" fill="none" stroke="' + ENCRE + '" stroke-width="1.5"/>' + (defi.mode === 'tirer' ? '<path class="vers" d="M30 4v22M22 18l8 9 8-9"/>' : '') +
        '<g id="pendu"></g></g>';
      if (robot != null && !accroche) o += '<g transform="translate(' + (XH + 96) + ' ' + SOL + ')">' + G.robot({ k: 0.8, coul: G.ROBOT[3], txt: robot + '\u00a0kg' }) + '</g>';
      K.plateau.innerHTML = o + '<g id="aides"></g>';
      ['c0', 'c1', 'c3', 'pf', 'pm', 'mobile', 'charge', 'poignee', 'pendu', 'brin-g'].forEach(function (i) { el[i] = K.$('#' + i, K.plateau); });
      if (el.pendu && accroche) el.pendu.innerHTML = '<g transform="translate(0 ' + (12 + 74 * 0.8) + ')">' + G.robot({ k: 0.8, coul: G.ROBOT[3], txt: robot + '\u00a0kg', pend: true }) + '</g>';
      place();
    }
    function place(balance) {
      var lift = brins ? s / brins : 0, bas = SOL - lift, haut = bas - T;
      el.charge.setAttribute('transform', 'translate(' + G.f(XC + glisse) + ' ' + G.f(bas) + ')');
      if (!brins) return;
      var hy = h0() + s;
      if (brins === 1) el.c1.setAttribute('y2', G.f(haut - 8));
      else if (brins > 2) {
        el.mobile.setAttribute('transform', 'translate(0 ' + G.f(haut - 30) + ')');
        K.$$('.brin', K.plateau).forEach(function (l) { l.setAttribute('y2', G.f(haut - 30)); });
        K.$$('.po', K.plateau).forEach(function (p) { p.setAttribute('transform', 'rotate(' + G.f(s / 15 * 57.3) + ')'); });
      }
      else { var py = haut - 30; el.mobile.setAttribute('transform', 'translate(0 ' + G.f(py) + ')'); el.c0.setAttribute('y2', G.f(py)); el.c1.setAttribute('y2', G.f(py)); el.pm.setAttribute('transform', 'rotate(' + G.f(-s / 2 / 20 * 57.3) + ')'); }
      el.c3.setAttribute('y2', G.f(hy));
      if (el.pf) el.pf.setAttribute('transform', 'rotate(' + G.f(s / (brins === 1 ? 40 : 30) * 57.3) + ')');
      el.poignee.setAttribute('transform', 'translate(' + XH + ' ' + G.f(hy) + ') rotate(' + G.f(balance || 0) + ')');
    }
    function compte() {
      if (defi.mode !== 'tirer') return;
      K.objectif('<span class="but neutre"><em>Corde tirée</em><b>' + virgule(s / M) + '\u00a0m</b></span><span class="but neutre"><em>Caisse montée</em><b>' + virgule(s / brins / M) + '\u00a0m</b></span>' +
        '<span class="but neutre"><em>Effort</em><b>' + S.palan(brins, defi.charge).effort + '\u00a0kg</b></span>');
    }
    function tire(v) {
      if (occupe || defi.mode !== 'tirer') return;
      v = borne(v, s, max());
      if (v === s) return;
      if (Math.floor(v / 12) !== cric) { cric = Math.floor(v / 12); K.son('cric'); }
      s = v; place(); compte();
      if (s >= max() - 0.5) { s = max(); place(); compte(); arrive(); }
    }
    function arrive() { occupe = true; anim = { type: 'range', t: 0 }; K.son('oui'); }
    function range() {
      var q = defi.question;
      if (!q) { K.reussi(300); return; }
      K.question({ texte: q.texte, choix: q.choix.map(function (c) { return { t: c + q.unite, v: c }; }), reponse: q.reponse, explique: q.explique }, function () { K.reussi(200); });
    }
    function essaie(p, b, bouton) {
      if (occupe) return;
      occupe = true; robot = p; brins = b; accroche = true; s = 0; dessine();
      var r = S.monte(brins, defi.charge, p), vaut = brins > 1 ? 'Avec le palan, ' + p + ' kg tirent comme ' + p * brins + ' kg' : p + ' kg contre ' + defi.charge + ' kg';
      K.son('boing');
      anim = { type: r > 0 ? 'monte' : r === 0 ? 'egal' : 'leger', t: 0, bouton: bouton, vaut: vaut };
    }
    function echec() {
      var a = anim; anim = null;
      K.erreur(); K.son('non');
      K.message(a.type === 'egal' ? a.vaut + ' : égalité, rien ne bouge. Il faut tirer plus fort que la caisse.' : a.vaut + ' : trop léger pour soulever ' + defi.charge + ' kg.', 'dit');
      if (a.bouton) { a.bouton.disabled = true; a.bouton.classList.add('faux'); }
      K.plusTard(function () { accroche = false; if (defi.mode === 'systeme') brins = 0; else robot = null; s = 0; dessine(); occupe = false; }, 1500);
    }
    var sc = {
      saisit: function (n, pt) { if (occupe) return false; prise = pt.y - (h0() + s); return true; },
      glisse: function (pt) { tire(pt.y - prise - h0()); },
      lache: function () { prise = null; },
      clavier: function () { tire(s + 28); },
      commande: function (v, b) {
        if (v === 'tire') tire(s + 28);
        else if (defi.mode === 'contrepoids') essaie(+v, defi.brins, b);
        else if (defi.mode === 'systeme') essaie(defi.robot, +v, b);
      },
      aide: function () {
        if (defi.mode === 'tirer') { K.anneau(XH, h0() + s + 12, 30); K.message('Attrape la poignée rouge et tire-la vers le bas, jusqu’à ce que la caisse arrive à l’étagère.', 'dit'); }
        else K.message(Math.max.apply(null, defi.choix.concat(brins)) > 2 && (brins > 2 || defi.mode === 'systeme') ? (brins > 2 ? 'Les ' + brins + ' brins se partagent le poids : divise ' + defi.charge + ' par ' + brins + '. Le robot doit tirer plus fort que cela.' : 'Les brins se partagent le poids : divise ' + defi.charge + ' par le nombre de brins, et compare avec ' + defi.robot + ' kg.') : defi.mode === 'systeme' ? 'Avec le palan, deux brins de corde portent la caisse : elle semble 2 fois moins lourde.' :
          defi.brins === 1 ? 'Pour faire monter la caisse, le robot doit peser plus lourd qu’elle.' : 'Le palan divise l’effort par 2 : il faut tirer plus fort que la moitié du poids de la caisse.', 'dit');
      },
      maj: function (dt) {
        if (!anim) return;
        anim.t += dt;
        var u;
        if (anim.type === 'range') {                       // la caisse glisse sur l'étagère
          u = Math.min(1, anim.t / 0.7); glisse = -(XC - 122) * u * u * (3 - 2 * u);
          if (el['brin-g']) el['brin-g'].style.opacity = 1 - u;
          if (el.mobile) el.mobile.style.opacity = 1; place();
          if (u >= 1) { anim = null; range(); }
        } else if (anim.type === 'monte') {
          u = Math.min(1, anim.t / 2.4); s = max() * u * u * (3 - 2 * u); place();
          if (Math.floor(s / 12) !== cric) { cric = Math.floor(s / 12); K.son('cric'); }
          if (u >= 1) arrive();
        } else if (anim.type === 'egal') {
          s = Math.max(0, 5 * Math.sin(anim.t * 7) * Math.exp(-anim.t * 1.4)); place();
          if (anim.t > 1.7) { s = 0; place(); echec(); }
        } else {
          place(7 * Math.sin(anim.t * 6) * Math.exp(-anim.t * 1.2));
          if (anim.t > 1.5) echec();
        }
      }
    };
    if (defi.mode === 'tirer') K.commandes('<button type="button" class="action" data-cmd="tire"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 4v15M5 12l7 8 7-8" fill="none"/></svg><span>Tirer la corde</span></button>');
    else if (defi.mode === 'contrepoids') K.commandes(defi.choix.map(function (p, i) {
      return '<button type="button" class="rep robot" data-cmd="' + p + '" aria-label="Le robot de ' + p + ' kg"><svg viewBox="-26 -64 52 66" aria-hidden="true">' + G.robot({ k: 0.8, coul: G.ROBOT[i + 1] }) + '</svg><span>' + p + '\u00a0kg</span></button>';
    }).join(''));
    else if (defi.choix.indexOf(1) < 0) K.commandes(defi.choix.map(function (n) {
      var s = '', k; for (k = 0; k < n; k++) s += '<path d="M' + (50 + (k - (n - 1) / 2) * 17) + ' 14V60" stroke="' + G.CREME + '" stroke-width="5"/>';
      return '<button type="button" class="rep" data-cmd="' + n + '"><svg viewBox="0 0 100 100" aria-hidden="true"><path d="M14 12H86" stroke="' + G.CREME + '" stroke-width="7" stroke-linecap="round"/>' + s + G.g(50, 94, 0.6, G.caisse(56)) + '</svg><span>' + n + '\u00a0brins</span></button>';
    }).join(''));
    else K.commandes('<button type="button" class="rep" data-cmd="1"><svg viewBox="0 0 100 100" aria-hidden="true">' + G.g(50, 40, 0.9, G.poulie(30)) + '<path d="M23 40V88M77 40V88" stroke="' + G.CREME + '" stroke-width="5"/></svg><span>Poulie simple</span></button>' +
      '<button type="button" class="rep" data-cmd="2"><svg viewBox="0 0 100 100" aria-hidden="true">' + G.g(62, 28, 0.6, G.poulie(30)) + G.g(32, 66, 0.6, G.poulie(30)) + '<path d="M14 8V66M50 66V28M80 28V92" stroke="' + G.CREME + '" stroke-width="5"/></svg><span>Palan</span></button>');
    dessine(); compte();
    return sc;
  };

  /* ------------------------------------------------------------------ le plan incliné */
  Scenes.plan = function (K, defi) {
    // sur un écran debout, la scène est resserrée (pente plus courte, estrade plus étroite) pour que le chariot reste lisible
    var zone = K.plateau.parentNode.getBoundingClientRect(), etroit = zone.height > zone.width, LB = etroit ? 200 : 300, LE = etroit ? 96 : 150;
    var SOL = 400, XE = 110 + LB, T = 46, h = defi.hauteur, lmax = defi.planche || Math.max.apply(null, defi.choix), M = Math.min(110, LB / S.plan(1, h, lmax).base), HAUT = SOL - h * M;
    var L = defi.planche || 0, robot = defi.mode === 'planche' ? defi.robot : null, u = -46, anim = null, occupe = false, prise = null, el = {}, cric = 0;
    K.vue(6, HAUT - 132, XE + LE + 40, h * M + 152, 1.9);
    function geo() { var b = S.plan(1, h, L).base; return { fx: XE - b * M, lm: L * M, c: b / L, s: h / L, ang: -Math.asin(h / L) * 180 / Math.PI }; }
    // le point du chemin à la distance v du pied de la planche : sol, planche, puis estrade
    function ou(v) {
      if (!L) return { x: XE - LB * 0.7 + v, y: SOL, a: 0 };
      var g = geo(), w = borne((v + 14) / 28, 0, 1) * borne((g.lm + 14 - v) / 28, 0, 1);
      if (v < 0) return { x: g.fx + v, y: SOL, a: g.ang * w };
      if (v <= g.lm) return { x: g.fx + v * g.c, y: SOL - v * g.s, a: g.ang * w };
      return { x: XE + v - g.lm, y: HAUT, a: g.ang * w };
    }
    function effort() { return S.plan(defi.charge, h, L).effort; }
    function dessine() {
      var o = '<path class="sol" d="M10 ' + SOL + 'H' + (XE + LE + 18) + '"/>', k, g;
      o += '<rect x="' + XE + '" y="' + G.f(HAUT) + '" width="' + LE + '" height="' + G.f(h * M) + '" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/>' +
        '<path d="M' + (XE + 14) + ' ' + G.f(HAUT + 12) + 'H' + (XE + LE - 14) + '" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round" opacity=".25"/>';
      for (k = 0; k <= h; k++) o += '<path d="M' + (XE + LE + 6) + ' ' + G.f(SOL - k * M) + 'h12" stroke="' + ENCRE + '" stroke-width="2.5"/><text class="regle" style="text-anchor:start" x="' + (XE + LE + 21) + '" y="' + G.f(SOL - k * M - 4) + '">' + k + '\u00a0m</text>';
      o += '<path d="M' + (XE + LE + 12) + ' ' + SOL + 'V' + G.f(HAUT) + '" stroke="' + ENCRE + '" stroke-width="2.5"/>';
      if (L) {
        g = geo();
        o += '<path d="M' + G.f(g.fx) + ' ' + SOL + 'L' + XE + ' ' + G.f(HAUT) + 'V' + G.f(HAUT + 12) + 'L' + G.f(g.fx + 12 * g.c / g.s) + ' ' + SOL + 'Z" fill="#c98548" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
          '<g transform="translate(' + G.f((g.fx + XE) / 2 + 26) + ' ' + G.f((SOL + HAUT) / 2 + 30) + ')"><rect x="-26" y="-13" width="52" height="24" rx="10" fill="' + G.CREME + '" stroke="' + ENCRE + '" stroke-width="2"/><text class="nb" y="4">' + L + '\u00a0m</text></g>';
      } else o += '<g class="quoi" transform="translate(' + G.f(XE - LB * 0.3) + ' ' + G.f((SOL + HAUT) / 2 - 8) + ')"><circle r="16"/><text y="7.5">?</text></g>';
      if (robot != null || defi.mode === 'pousser') o += '<g id="pousseur">' + G.robot({ k: 0.8, coul: G.ROBOT[defi.mode === 'pousser' ? 1 : 3], txt: robot != null ? robot + '\u00a0kg' : '' }) + '</g>';
      o += '<g id="charge"' + (defi.mode === 'pousser' ? ' data-saisie="chariot" tabindex="0" role="button" aria-label="Le chariot : glisse-le vers le haut de la planche, ou appuie sur Entrée pour le pousser"' : '') + '><rect class="touche" x="-40" y="-76" width="80" height="84"/>' +
        G.chariot(T, defi.charge + '\u00a0kg') + (defi.mode === 'pousser' ? '<path class="vers" d="M34 -34h22M48 -42l9 8-9 8"/>' : '') + '</g>';
      K.plateau.innerHTML = o + '<g id="aides"></g>';
      el.charge = K.$('#charge', K.plateau); el.pousseur = K.$('#pousseur', K.plateau); el.roulettes = K.$$('.roulette', K.plateau);
      place();
    }
    function place() {
      var p = ou(u), r = ou(Math.min(u - 46, L ? geo().lm - 8 : 1e9));
      el.charge.setAttribute('transform', 'translate(' + G.f(p.x) + ' ' + G.f(p.y) + ') rotate(' + G.f(p.a) + ')');
      el.roulettes.forEach(function (c) { c.setAttribute('transform', 'rotate(' + G.f(u / 7 * 57.3) + ')'); });
      if (el.pousseur) el.pousseur.setAttribute('transform', 'translate(' + G.f(r.x) + ' ' + G.f(r.y) + ') rotate(' + G.f(r.a + (anim || u > -40 ? 9 : 0)) + ')');
    }
    function compte() {
      if (defi.mode !== 'pousser') return;
      var ch = borne(u, 0, L * M) / M;
      K.objectif('<span class="but neutre"><em>Chemin parcouru</em><b>' + virgule(ch) + '\u00a0m</b></span><span class="but neutre"><em>Hauteur gagnée</em><b>' + virgule(ch * h / L) + '\u00a0m</b></span>' +
        '<span class="but neutre"><em>Effort</em><b>' + effort() + '\u00a0kg</b></span>');
    }
    function avance(v) {
      if (occupe || defi.mode !== 'pousser') return;
      v = borne(v, u, L * M);
      if (v === u) return;
      if (Math.floor(v / 14) !== cric) { cric = Math.floor(v / 14); K.son('cric'); }
      u = v; place(); compte();
      if (u >= L * M - 0.5) { u = L * M; arrive(); }
    }
    function arrive() { occupe = true; anim = { type: 'range', t: 0 }; K.son('oui'); }
    function range() {
      var q = defi.question;
      if (!q) { K.reussi(300); return; }
      K.question({ texte: q.texte, choix: q.choix.map(function (c) { return { t: c + q.unite, v: c }; }), reponse: q.reponse, explique: q.explique }, function () { K.reussi(200); });
    }
    function essaie(force, longueur, bouton) {
      if (occupe) return;
      occupe = true; robot = force; L = longueur; u = 4; dessine();
      var r = D.pousse(defi, L, force);
      K.son('boing');
      anim = { type: r > 0 ? 'monte' : r === 0 ? 'egal' : 'leger', t: 0, bouton: bouton };
    }
    function echec() {
      var a = anim, dit = defi.mode === 'planche' ? 'Avec la planche de ' + L + ' m, il faut pousser ' + effort() + ' kg' : 'Sur cette planche, il faut pousser ' + effort() + ' kg';
      anim = null; K.erreur(); K.son('non');
      K.message(dit + (a.type === 'egal' ? ' : égalité avec le robot de ' + robot + ' kg, rien ne bouge. Il faut pousser plus fort.' : ' : c’est trop pour le robot de ' + robot + ' kg.'), 'dit');
      if (a.bouton) { a.bouton.disabled = true; a.bouton.classList.add('faux'); }
      K.plusTard(function () { if (defi.mode === 'planche') L = 0; else robot = null; u = -46; dessine(); occupe = false; }, 1500);
    }
    var sc = {
      saisit: function (n, pt) { if (occupe) return false; prise = pt.x - ou(u).x; return true; },
      glisse: function (pt) { var g = geo(); avance((pt.x - prise - g.fx) / g.c); },
      lache: function () { prise = null; },
      clavier: function () { avance(Math.max(0, u) + 30); },
      commande: function (v, b) {
        if (v === 'pousse') avance(Math.max(0, u) + 30);
        else if (defi.mode === 'robot') essaie(+v, defi.planche, b);
        else essaie(defi.robot, +v, b);
      },
      aide: function () {
        if (defi.mode === 'pousser') { var p = ou(u); K.anneau(p.x, p.y - 34, 46); K.clinCmd('pousse'); K.message('Pousse le chariot vers le haut de la planche, jusqu’à l’estrade.', 'dit'); }
        else K.message(defi.mode === 'robot' ? 'La planche est ' + defi.planche / h + ' fois plus longue que l’estrade n’est haute : l’effort est divisé par ' + defi.planche / h + '. Le robot doit pousser plus fort que cela.' :
          'Plus la planche est longue, plus la pente est douce, et moins il faut pousser fort. Compare la longueur de chaque planche à la hauteur de l’estrade.', 'dit');
      },
      maj: function (dt) {
        if (!anim) return;
        anim.t += dt;
        var v, lm = L * M;
        if (anim.type === 'range') {                       // le chariot roule sur l'estrade
          v = Math.min(1, anim.t / 0.7); u = lm + (LE / 2 + 6) * v * v * (3 - 2 * v); place();
          if (v >= 1) { anim = null; place(); range(); }
        } else if (anim.type === 'monte') {
          v = Math.min(1, anim.t / 2.4); u = 4 + (lm - 4) * v * v * (3 - 2 * v); place();
          if (Math.floor(u / 14) !== cric) { cric = Math.floor(u / 14); K.son('cric'); }
          if (v >= 1) arrive();
        } else if (anim.type === 'egal') {
          u = 4 + Math.max(0, 5 * Math.sin(anim.t * 7) * Math.exp(-anim.t * 1.4)); place();
          if (anim.t > 1.7) { u = 4; place(); echec(); }
        } else {                                           // trop lourd : le chariot avance un peu, puis redescend
          u = 4 + 30 * Math.max(0, Math.sin(Math.min(1, anim.t / 1.3) * Math.PI)); place();
          if (anim.t > 1.5) { u = 4; echec(); }
        }
      }
    };
    if (defi.mode === 'pousser') K.commandes('<button type="button" class="action" data-cmd="pousse"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 16L18 8M11 7h8v8" fill="none"/></svg><span>Pousser le chariot</span></button>');
    else if (defi.mode === 'robot') K.commandes(defi.choix.map(function (p, i) {
      return '<button type="button" class="rep robot" data-cmd="' + p + '" aria-label="Le robot qui pousse ' + p + ' kg"><svg viewBox="-26 -64 52 66" aria-hidden="true">' + G.robot({ k: 0.8, coul: G.ROBOT[i + 1] }) + '</svg><span>' + p + '\u00a0kg</span></button>';
    }).join(''));
    else K.commandes(defi.choix.map(function (l) {
      var b = S.plan(1, h, l).base, k = 78 / S.plan(1, h, lmax).base;
      return '<button type="button" class="rep" data-cmd="' + l + '" aria-label="La planche de ' + l + ' mètres"><svg viewBox="0 0 100 60" aria-hidden="true" style="width:66px"><path d="M4 54H96" stroke="' + G.CREME + '" stroke-width="3" stroke-linecap="round"/>' +
        '<path d="M' + G.f(90 - b * k) + ' 54L90 ' + G.f(54 - h * k) + '" stroke="#e0aa6a" stroke-width="7" stroke-linecap="round"/><path d="M90 54V' + G.f(54 - h * k) + '" stroke="' + G.CREME + '" stroke-width="3" stroke-linecap="round" stroke-dasharray="3 5"/></svg><span>' + l + '\u00a0m</span></button>';
    }).join(''));
    dessine(); compte();
    return sc;
  };
})();
