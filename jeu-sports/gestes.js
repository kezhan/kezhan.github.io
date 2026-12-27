/* Les huit gestes du voyage, chacun en deux niveaux. La physique est dans simulation.js, le dessin des enfants dans perso.js.
 * Gestes[id](defi, A) rend : reglages (des curseurs), boutons, peindre(g, w, h, dt, t), agir(bouton), doigt(sorte, x, y, w, h), etat().
 * A : dit(texte, humeur), faute(), gagne(), son, presse (le temps va plus vite pour le robot), calme (mouvement réduit). */
(function (R) {
  'use strict';
  var S = R.Simulation, P = R.Perso, D = R.Decors, PI = Math.PI, borne = S.borne, G = {}, POLICE = '"Baloo 2", system-ui, sans-serif';
  function mix(a, b, k) { return a + (b - a) * k; } function doux(k) { k = borne(0, k, 1); return k * k * (3 - 2 * k); }
  function au(g, x, y, k, f) { g.save(); g.translate(x, y); g.scale(k, k); var r = f(); g.restore(); return r; }
  function etiquette(g, t, x, y, o) { o = o || {}; var c = o.taille || 15; g.font = '800 ' + c + 'px ' + POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; var l = g.measureText(t).width + c * 1.1, h = c * 1.6; x = borne(l / 2 + 4, x, (o.w || 9999) - l / 2 - 4); g.fillStyle = o.fond || 'rgba(255,255,255,.94)'; g.beginPath(); g.roundRect(x - l / 2, y - h / 2, l, h, h / 2); g.fill(); g.fillStyle = o.encre || '#1d2550'; g.fillText(t, x, y + c * 0.06); }
  function fleche(g, x, y, X, Y, l, c) { var a = Math.atan2(Y - y, X - x), t = l * 1.5; g.strokeStyle = c; g.fillStyle = c; g.lineCap = 'round'; g.lineWidth = l; g.beginPath(); g.moveTo(x, y); g.lineTo(X - Math.cos(a) * t, Y - Math.sin(a) * t); g.stroke(); g.beginPath(); g.moveTo(X, Y); g.lineTo(X - Math.cos(a - 0.5) * t * 1.5, Y - Math.sin(a - 0.5) * t * 1.5); g.lineTo(X - Math.cos(a + 0.5) * t * 1.5, Y - Math.sin(a + 0.5) * t * 1.5); g.fill(); }
  function jauge(g, x, y, l, h, v, c, titre, repere) { g.fillStyle = 'rgba(20,26,70,.72)'; g.beginPath(); g.roundRect(x - 4, y - 4, l + 8, h + 8, h); g.fill(); g.fillStyle = 'rgba(255,255,255,.22)'; g.beginPath(); g.roundRect(x, y, l, h, h / 2); g.fill(); if (v > 0.01) { g.save(); g.beginPath(); g.roundRect(x, y, l, h, h / 2); g.clip(); g.fillStyle = c; g.fillRect(x, y, l * borne(0, v, 1), h); g.fillStyle = 'rgba(255,255,255,.3)'; g.fillRect(x, y, l * borne(0, v, 1), h * 0.4); g.restore(); } if (repere) { g.fillStyle = '#fff'; g.fillRect(x + l * repere - 1.5, y - 6, 3, h + 12); } if (titre) { g.font = '800 14px ' + POLICE; g.textAlign = 'left'; g.textBaseline = 'middle'; g.fillStyle = '#fff'; g.fillText(titre, x + 9, y + h / 2 + 1); } }
  function pointe(g, x, y, X, Y, c) { g.save(); g.setLineDash([5, 6]); g.strokeStyle = c; g.lineWidth = 2.5; g.beginPath(); g.moveTo(x, y); g.lineTo(X, Y); g.stroke(); g.restore(); }
  function poids(g, x, y, r) { P.rond(g, x, y, r + 2.5, '#fff'); P.rond(g, x, y, r, '#e2574c'); g.fillStyle = '#fff'; g.beginPath(); g.moveTo(x, y); g.arc(x, y, r, 0, PI / 2); g.moveTo(x, y); g.arc(x, y, r, PI, 1.5 * PI); g.fill(); }
  // une foulée : f de 0 à 1 ; rend une pose de course
  function foulee(f, ampl) { function p(k) { k = (k % 1 + 1) % 1; var a = ampl || 1; if (k < 0.45) return [mix(0.27, -0.27, k / 0.45) * a, 0.05, k > 0.32 ? (k - 0.32) * 3 : 0]; var u = (k - 0.45) / 0.55; return [mix(-0.27, 0.27, doux(u)) * a, 0.05 + Math.sin(u * PI) * 0.32, 0.9 * (1 - u) + 0.05]; } var A = p(f), B = p(f + 0.5), c = Math.cos(f * 2 * PI); return { h: [0, 0.79 + Math.abs(Math.sin(f * 2 * PI)) * 0.03], b: 0.13, pA: A.slice(0, 2), aA: A[2], pB: B.slice(0, 2), aB: B[2], mA: [0.1 - c * 0.2, 0.95 + c * -0.05], mB: [0.1 + c * 0.2, 0.95 + c * 0.05], poing: true }; }

  /* ---------- 1. Karaté ---------- */
  G.karate = function (defi, A) {
    return defi ? pied(A) : assise(A);
  };
  function assise(A) {
    var POUSSEES = [95, 165, 250], r = { ecart: 0.24, bas: 0 }, n = 0, ph = '', t0 = 0, tenu = true, prise = null;
    return {
      r: r, reglages: [{ k: 'ecart', nom: 'Les pieds', a: 'serrés', b: 'écartés', min: 0.2, max: 1.2, pas: 0.02 }, { k: 'bas', nom: 'Les genoux', a: 'tendus', b: 'pliés', min: 0, max: 1, pas: 0.02 }],
      boutons: [{ k: 'pousse', nom: 'Kenji pousse !', un: true }],
      agir: function () { if (ph) return; ph = 'pousse'; t0 = 0; tenu = S.karate.tient(r.ecart, r.bas) >= POUSSEES[n]; },
      doigt: function (s, x, y, w, h) { if (s === 'pose') prise = [x, y, r.ecart, r.bas, x < w / 2 ? -1 : 1]; else if (s === 'bouge' && prise && !ph) { r.ecart = borne(0.2, prise[2] + (x - prise[0]) * prise[4] * 3.2 / h, 1.2); r.bas = borne(0, prise[3] + (y - prise[1]) * 2.6 / h, 1); } else if (s === 'leve') prise = null; },
      etat: function () { return { ph: ph, n: n, pousse: POUSSEES[n], tient: S.karate.tient(r.ecart, r.bas) }; },
      peindre: function (g, w, h, dt, t) {
        var sol = h * 0.86, k = Math.min(h * 0.86 / 1.95, w / 2.6), X = w * 0.44, e = r.ecart, hh = S.karate.hanche(e, r.bas), av = 0, chute = 0, kx = 1.02 + e * 0.35; D.peindre('karate', g, w, h, sol - k * 0.06);
        if (ph) { t0 += dt * A.presse; av = t0 < 0.35 ? doux(t0 / 0.35) : 1 - doux((t0 - 1) / 0.5); if (t0 > 0.35 && !tenu) chute = doux((t0 - 0.35) / 0.6); if (t0 > 0.35 && !ph.touche) { if (ph === 'pousse') { ph = 'coup'; A.son.coup(); if (!tenu) A.dit('Oh ! Son poids est passé derrière son pied. Écarte encore ses pieds, et plie ses genoux.', 'oh'); } }
          if (t0 > 1.7) { ph = ''; if (tenu) { n++; if (n >= POUSSEES.length) { n = POUSSEES.length - 1; ph = 'fin'; t0 = -1e9; A.gagne(); } else A.dit(n === 1 ? 'Elle tient ! Kenji va pousser plus fort. Prépare-la.' : 'Bravo ! Dernière poussée, la plus forte. Descends bien !', 'bravo'); } else A.faute(); } }
        var pris = tenu && av ? av * 0.07 : 0; P.ombre(g, X, sol, k * (e / 2 + 0.2)); var base = [X - (e / 2 + 0.06) * k, X + (e / 2 + 0.12) * k];
        g.fillStyle = '#ffd23e'; g.strokeStyle = '#fff'; g.lineWidth = 2; g.beginPath(); g.roundRect(base[0], sol + 5, base[1] - base[0], 9, 5); g.fill(); g.stroke();
        au(g, X + (kx + (1 - av) * 0.42) * k, sol, k, function () { P.dessine(g, 'Kenji', { sens: -1, h: [0, 0.72], b: 0.16 + av * 0.12, pA: [0.24, 0.05], pB: [-0.28, 0.05], mA: [mix(0.18, 0.4, av), 0.98], mB: [mix(0.16, 0.4, av), 0.9], humeur: 'effort', temps: t }); });
        g.save(); if (chute) { g.translate(X - e / 2 * k, sol); g.rotate(-chute * 1.35); g.translate(-X + e / 2 * k, -sol); }
        au(g, X, sol, k, function () { return P.dessine(g, 'Hina', { h: [-pris, hh], b: -pris * 1.4 + 0.04, pA: [e / 2, 0.05], pB: [-e / 2, 0.05], gA: -1, gB: e > 0.5 ? -1 : -1, mA: [0.32 - pris, hh + 0.22], mB: [0.2 - pris, hh + 0.12], poing: true, humeur: chute ? 'oh' : ph === 'fin' ? 'joie' : av ? 'effort' : '', temps: t }); });
        if (!chute) { var cx = X - pris * k * 1.6, cy = sol - (hh + 0.06) * k; pointe(g, cx, cy, cx, sol + 6, '#e2574c'); poids(g, cx, cy, Math.max(7, k * 0.045)); } g.restore();
        if (!ph || av) fleche(g, X + kx * k * 0.98, sol - 1.42 * k, X + kx * k * 0.98 - k * (0.16 + POUSSEES[n] / 420), sol - 1.42 * k, 7 + POUSSEES[n] / 32, '#e2574c');
        for (var i = 0; i < 3; i++) P.rond(g, w - 20 - i * 22, 22, 8, i < 3 - n && ph !== 'fin' ? 'rgba(255,255,255,.6)' : '#ffd23e');
      }
    };
  }
  function pied(A) {
    var r = { appui: 0 }, p = S.karate.pied(0.35), parti = false, fin = false, tombe = 0, LONG = 8, tenu = false;
    return {
      r: r, reglages: [{ k: 'appui', nom: 'Penche-la', a: 'à gauche', b: 'à droite', min: -1, max: 1, pas: 0.05 }], boutons: [],
      regle: function () { parti = true; }, etat: function () { return { x: p.x, v: p.v, t: p.t, tombe: p.tombe, fin: fin, parti: parti }; },
      doigt: function (s, x, y, w) { if (s === 'leve') { r.appui = 0; tenu = false; return; } if (s === 'pose') tenu = true; if (tenu) { parti = true; r.appui = borne(-1, (x - w / 2) / (w * 0.28), 1); } },
      peindre: function (g, w, h, dt, t) {
        var sol = h * 0.88, k = Math.min(h * 0.88 / 1.95, w / 2.5), X = w * 0.46; D.peindre('karate', g, w, h, sol - k * 0.06);
        if (parti && !fin && !tombe) for (var i = 0; i < A.presse; i++) { S.karate.avancePied(p, dt, r.appui); if (p.tombe) { tombe = 0.01; A.son.coup(); A.faute(); A.dit('Oups ! Dès qu’elle penche, ramène-la tout de suite de l’autre côté, tout doucement.', 'oh'); break; } if (p.t >= LONG) { fin = true; A.gagne(); break; } }
        if (tombe) { tombe += dt * A.presse; if (tombe > 1.6) { tombe = 0; p = S.karate.pied(0.35); parti = false; r.appui = 0; } }
        var a = tombe ? Math.sign(p.x) * mix(0.5, 1.4, doux(tombe / 0.5)) : p.x, haut = parti || fin ? 1 : 0.6, hh = 0.8, bx = Math.sin(a) * 0.9 * k; P.ombre(g, X, sol, k * 0.24); g.fillStyle = '#ffd23e'; g.strokeStyle = '#fff'; g.lineWidth = 2; g.beginPath(); g.roundRect(X - 0.09 * k, sol + 5, 0.25 * k, 9, 5); g.fill(); g.stroke();
        g.save(); g.translate(X, sol); g.rotate(a); g.scale(k, k); P.dessine(g, 'Hina', { h: [0, hh], b: -0.12 - a * 0.5, pB: [0.0, 0.05], pA: [mix(0.25, 0.62, haut), mix(0.35, 0.86, haut)], aA: -0.9 * haut, gA: -1, mA: [0.26, 1.02], mB: [-0.3, 0.98], poing: true, humeur: tombe ? 'oh' : fin ? 'joie' : 'effort', temps: t }); g.restore();
        if (!tombe) { pointe(g, X + bx, sol - 0.85 * k * Math.cos(a), X + bx, sol + 6, '#e2574c'); poids(g, X + bx, sol - 0.85 * k * Math.cos(a), Math.max(7, k * 0.045)); if (Math.abs(r.appui) > 0.05) fleche(g, X + bx, sol - 1.62 * k, X + bx + r.appui * k * 0.55, sol - 1.62 * k, 9, '#3f78cf'); }
        jauge(g, 14, 14, Math.min(230, w * 0.55), 22, Math.min(1, p.t / LONG), '#ffb52e', Math.max(0, LONG - p.t).toFixed(0) + ' s');
      }
    };
  }

  /* ---------- 2. Judo ---------- */
  G.judo = function (defi, A) {
    var r = { penche: 0, basse: 0 }, ph = '', t0 = 0, ok = false, n = 0, T = 0, masse = defi ? 70 : 35, qui = defi ? 'Bruno' : 'Yuto', prise = null, fige = 0; function hanche() { return mix(0.95, 0.5, r.basse); } function angle() { return ph ? fige : defi ? S.judo.balance(T * (n ? 1.25 : 1)) : r.penche; }
    var bas = { k: 'basse', nom: 'Les hanches d’Amina', a: 'hautes', b: 'basses', min: 0, max: 1, pas: 0.02 };
    return {
      r: r, reglages: defi ? [bas] : [{ k: 'penche', nom: qui, a: 'tout droit', b: 'penché', min: 0, max: 26, pas: 1 }, bas], boutons: [{ k: 'tourne', nom: 'Tourne !', un: true }],
      agir: function () { if (ph) return; fige = angle(); ok = S.judo.passe(masse, hanche(), fige); ph = ok ? 'vole' : 'bloque'; t0 = 0; if (!ok) { A.son.non(); A.dit(hanche() > 0.68 ? 'Trop lourd ! La hanche est trop haute. Descends sous le milieu de son corps, sous le point rouge.' : defi ? 'Trop tôt, ou trop tard ! Attends qu’il penche vers toi.' : 'Presque ! Fais-le pencher davantage : son poids passera devant ses pieds.', 'oh'); } else A.son.vole(); },
      doigt: function (s, x, y, w, h) { if (s === 'pose') prise = [x, y, r.penche, r.basse]; else if (s === 'bouge' && prise && !ph) { if (!defi) r.penche = borne(0, prise[2] - (x - prise[0]) * 90 / h, 26); r.basse = borne(0, prise[3] + (y - prise[1]) * 2.6 / h, 1); } else if (s === 'leve') prise = null; },
      etat: function () { return { ph: ph, n: n, effort: S.judo.effort(masse, hanche(), angle()), passe: S.judo.passe(masse, hanche(), angle()) }; },
      peindre: function (g, w, h, dt, t) {
        T += dt * Math.min(2, A.presse); var sol = h * 0.87, k = Math.min(h * 0.87 / 2, w / 2.9), X = w * 0.56, hh = Math.min(0.8, hanche() * 0.86), a = angle() * PI / 180, v = 0; D.peindre('judo', g, w, h, sol - k * 0.1);
        if (ph) { t0 += dt * A.presse; v = ph === 'vole' ? doux(t0 / 0.95) : 0; if (ph === 'vole' && t0 > 0.95 && !ph.pose && t0 - dt * A.presse <= 0.95) A.son.coup(); if (t0 > (ph === 'vole' ? 2 : 1.1)) { if (ph === 'vole') { n++; if (n >= (defi ? 2 : 1)) { ph = 'fin'; t0 = -1e9; v = 1; A.gagne(); } else { ph = ''; r.basse = 0; A.dit('Superbe ! Encore une fois : il va et vient un peu plus vite.', 'bravo'); } } else { ph = ''; A.faute(); } } } if (ph === 'fin') v = 1;
        P.ombre(g, X, sol, k * 0.5); var px = X - 0.2 * k, py = sol - (hanche() * 0.9 + 0.04) * k, tremble = ph === 'bloque' && !A.calme ? Math.sin(t * 50) * 1.6 : 0;
        function porte() { return { h: [-0.02, hh], b: 0.12 + r.basse * 0.3 + v * 0.55, pA: [0.16, 0.05], pB: [-0.12, 0.05], mA: [0.34, hh + 0.24 - v * 0.2], mB: [0.22, hh + 0.36 - v * 0.2], sens: -1, humeur: ph === 'bloque' ? 'effort' : v ? 'joie' : '', temps: t, poing: true }; }
        var tori = function () { au(g, X - 0.3 * k + tremble, sol, k, function () { P.dessine(g, 'Amina', porte()); }); };
        var uke = function () { g.save(); if (v) { var arc = v * 2.95, dx = -v * 0.62 * k, dy = Math.sin(v * PI) * -0.32 * k + v * 0.1 * k; g.translate(px + dx, py + dy + v * (sol - py - 0.24 * k)); g.rotate(-a - arc * 0.72); g.translate(-px, -py); } else { g.translate(X + 0.14 * k, sol); g.rotate(-a * 0.95); g.translate(-X - 0.14 * k, -sol); } au(g, X + 0.16 * k, sol, k, function () { P.dessine(g, qui, { sens: -1, h: [0, 0.81], b: 0.05 + (v ? 0.15 : 0), pA: [0.05 + v * 0.12, 0.05 + v * 0.12], pB: [-0.07, 0.05], mA: [0.42, 1.06], mB: [0.36, 0.98], humeur: ph === 'fin' ? 'joie' : v ? 'oh' : a > 0.25 ? 'oh' : '', temps: t, poing: true }); }); if (!v) { var cy = sol - 0.86 * k; poids(g, X + 0.16 * k, cy, Math.max(7, k * 0.045)); } g.restore(); };
        if (v > 0.45) { tori(); uke(); } else { uke(); tori(); }
        if (!v) { P.rond(g, px, py, Math.max(8, k * 0.055), '#fff'); P.rond(g, px, py, Math.max(6, k * 0.04), '#3f78cf'); etiquette(g, 'pivot', px - 0.44 * k, py + 2, { taille: 14, w: w }); var e = S.judo.effort(masse, hanche(), angle()); jauge(g, 14, 14, Math.min(230, w * 0.6), 22, e / 200, e <= S.judo.FORCE ? '#53c46b' : '#f0674f', 'Effort', S.judo.FORCE / 200); }
        if (defi && !ph) { var va = Math.cos(T * (n ? 1.25 : 1) * 1.9 - 1.4); fleche(g, X + 0.16 * k + (va > 0 ? 0.2 : -0.2) * k, sol - 1.78 * k, X + 0.16 * k - (va > 0 ? 0.2 : -0.2) * k, sol - 1.78 * k, 8, va > 0 ? '#53c46b' : '#aab4cf'); }
      }
    };
  };

  /* ---------- 3. Capoeira ---------- */
  G.capoeira = function (defi, A) {
    var N = defi ? 10 : 12, tempo = defi ? 1.55 : 0.95, suite = defi ? ['bas', 'bas', 'roue', 'bas', 'roue'] : ['g', 'd'], l = null, T = 0, geste = '', depuis = 9, fautes = 0, lance = 0, fini = false, bat = 0, large = defi ? 0.45 : 0.32;
    function finir() { fini = true; if (fautes > N * 0.6) { A.faute(); l = null; T = 0; fautes = 0; fini = false; tempo *= 1.2; A.dit('On recommence plus lentement. Compte dans ta tête, et touche quand le rond arrive au milieu.', ''); } else { for (var i = 0; i < Math.ceil(fautes / 2); i++) A.faute(); A.gagne(); } }
    return {
      r: {}, reglages: [], boutons: defi ? [{ k: 'bas', nom: 'Je m’accroupis', un: true }, { k: 'roue', nom: 'Je fais la roue' }] : [{ k: 'g', nom: 'Gauche', un: true }, { k: 'd', nom: 'Droite', un: true }],
      agir: function (q) { if (fini) return; if (!l) { l = S.capoeira.partie(N, tempo, suite); T = defi ? 0 : l[0].t; lance = 1; if (defi) return; } var x = S.capoeira.toucher(l, T, q, large); geste = q; depuis = 0; if (!x || x.fait < 0) { fautes++; A.son.non(); } else A.son.pas(); },
      doigt: function (s, x, y, w) { if (s === 'pose') this.agir(defi ? (y > 0 && x < w / 2 ? 'bas' : 'roue') : x < w / 2 ? 'g' : 'd'); },
      etat: function () { var p = l && l.filter(function (x) { return !x.fait; })[0]; return { lance: !!l, T: T, suivant: p ? p.t : null, q: p ? p.q : '', fautes: fautes, fini: fini }; },
      peindre: function (g, w, h, dt, t) {
        var sol = h * 0.86, k = Math.min(h * 0.86 / 2.35, w / 3.2), X = w * (defi ? 0.36 : 0.5); D.peindre('capoeira', g, w, h, sol - k * 0.25); depuis += dt * Math.min(4, A.presse);
        if (l && !fini) { T += dt * Math.min(4, A.presse); var m = S.capoeira.passes(l, T, large); if (m) { fautes += m; if (defi) A.dit('Davi arrête sa jambe juste à temps. Regarde-le bien : il se prépare avant !', 'oh'); } while (bat < l.length && T >= l[bat].t - 0.02) { A.son.berimbau(bat); bat++; } if (T > l[N - 1].t + 0.7) { bat = 0; finir(); } } if (!l) bat = 0;
        // la ronde
        var gens = [['Kai', 0.06], ['Aino', 0.94], ['Kiptoo', 0.2], ['Hina', 0.8]]; gens.forEach(function (q, i) { if (w < 420 && i > 1) return; var c = l ? Math.abs(Math.sin((T - (l[0] ? l[0].t : 0)) / tempo * PI)) : 0.5; au(g, w * q[1], sol - k * 0.2, k * 0.8, function () { P.dessine(g, { Kai: 'Sam', Aino: 'Priya', Kiptoo: 'Tom', Hina: 'Leila' }[q[0]], { sens: i % 2 ? -1 : 1, mA: [0.24 + c * 0.05, 1.02 + c * 0.03], mB: [0.24 - c * 0.02, 1.05 - c * 0.08], humeur: 'joie' }); }); });
        var prochain = l && l.filter(function (x) { return T < x.t + 0.35; })[0], reste = prochain ? prochain.t - T : 9, pose;
        if (!defi) {
          var cote = geste === 'g' ? -1 : 1, v = geste ? doux(depuis / 0.28) : 0, s = geste ? mix(-cote, cote, v) : Math.sin(t * 2) * 0.12; pose = { face: 0.11, f: s * 0.03, h: [s * 0.2, 0.68 - Math.abs(s) * 0.04], b: s * 0.12, pA: [mix(0.16, 0.34, Math.max(0, s)), 0.05 + Math.max(0, -s) * 0.05], pB: [-mix(0.16, 0.34, Math.max(0, -s)), 0.05 + Math.max(0, s) * 0.05], gA: -1, gB: 1, mA: [0.24 + s * 0.12, 0.9 - s * 0.12], mB: [-0.24 + s * 0.12, 0.9 + s * 0.12], cA: -1, cB: 1, humeur: fini ? 'joie' : '', temps: t }; P.ombre(g, X, sol, k * 0.42); au(g, X, sol, k, function () { P.dessine(g, 'Luana', pose); });
        } else {
          var bd = geste === 'bas' ? doux(depuis / 0.14) * (1 - doux((depuis - 0.55) / 0.25)) : 0, ro = geste === 'roue' && depuis < 0.85 ? depuis / 0.85 : 0, DX = w * 0.68; P.ombre(g, X, sol, k * 0.34); P.ombre(g, DX, sol, k * 0.34);
          function davi() { var e = prochain ? prochain.q : '', a = borne(0, 1 - reste / 0.95, 1), coup = e === 'bas' && reste < 0.3 ? doux((0.3 - reste) / 0.55) : 0, pre = e === 'bas' ? doux(a * 1.4) : 0, ouvre = e === 'roue' ? doux(a * 1.6) : 0; au(g, DX, sol, k, function () { P.dessine(g, 'Davi', { sens: -1, h: [0, 0.76 - pre * 0.08], b: -pre * 0.45 + ouvre * 0.05, pB: [-0.12, 0.05], pA: coup > 0 && coup < 1 ? [mix(0.1, 0.72, Math.sin(coup * PI)), mix(0.3, 1.22, Math.sin(coup * PI))] : [mix(0.14, 0.05, pre), mix(0.05, 0.36, pre)], aA: coup ? -1 : 0, mA: [mix(0.24, 0.42, ouvre), mix(0.95, 1.3, ouvre) - pre * 0.15], mB: [mix(0.18, -0.42, ouvre), mix(0.9, 1.28, ouvre)], humeur: ouvre ? 'joie' : '', temps: t }); }); if (reste < 1.05 && e && l) etiquette(g, e === 'bas' ? 'jambe !' : 'bras ouverts', DX, sol - 1.92 * k, { fond: e === 'bas' ? '#ffb3a6' : '#bff0c8', w: w, taille: 15 }); }
          davi(); if (ro) { g.save(); g.translate(X + mix(-0.45, 0.35, ro) * k * 0.7, sol - 0.78 * k); g.rotate(ro * 2 * PI); g.scale(k, k); g.translate(0, 0.78); P.dessine(g, 'Luana', { face: 0.11, f: 0, h: [0, 0.8], pA: [0.42, 0.18], pB: [-0.42, 0.18], mA: [0.26, 1.52], mB: [-0.26, 1.52], cA: -1, cB: 1, humeur: 'joie' }); g.restore(); }
          else au(g, X, sol, k, function () { P.dessine(g, 'Luana', { h: [-bd * 0.05, mix(0.74, 0.34, bd) + Math.sin(t * 3) * 0.015], b: mix(0.08, 0.5, bd), pA: [mix(0.18, 0.3, bd), 0.05], pB: [mix(-0.18, -0.26, bd), 0.05], mA: [mix(0.25, 0.3, bd), mix(0.96, 0.72, bd)], mB: [mix(0.14, -0.1, bd), mix(0.9, 0.12, bd)], humeur: fini ? 'joie' : '', temps: t }); });
        }
        // la piste des battements
        var by = 30, bx = w * 0.5, vit = Math.min(130, w * 0.3); g.fillStyle = 'rgba(20,26,70,.72)'; g.beginPath(); g.roundRect(10, by - 21, w - 20, 42, 21); g.fill(); g.save(); g.beginPath(); g.roundRect(10, by - 21, w - 20, 42, 21); g.clip(); g.strokeStyle = '#fff'; g.lineWidth = 3; g.beginPath(); g.arc(bx, by, 18, 0, 7); g.stroke();
        (l || S.capoeira.partie(3, tempo, suite)).forEach(function (x) { var d = (x.t - (l ? T : 1.6)) * vit / Math.min(1, tempo); if (d < -w || d > w) return; var c = x.fait > 0 ? '#53c46b' : x.fait < 0 ? '#8089b3' : x.q === 'g' ? '#ffcf3f' : x.q === 'd' ? '#ff9a5c' : x.q === 'bas' ? '#ff8f7d' : '#8fe0a2'; P.rond(g, bx + d, by, 13, c); g.strokeStyle = '#1d2550'; g.lineWidth = 3; g.lineCap = g.lineJoin = 'round'; g.beginPath(); var q = x.q; if (q === 'g') { g.moveTo(bx + d + 3, by - 5); g.lineTo(bx + d - 3, by); g.lineTo(bx + d + 3, by + 5); } else if (q === 'd') { g.moveTo(bx + d - 3, by - 5); g.lineTo(bx + d + 3, by); g.lineTo(bx + d - 3, by + 5); } else if (q === 'bas') { g.moveTo(bx + d - 5, by - 3); g.lineTo(bx + d, by + 3); g.lineTo(bx + d + 5, by - 3); } else g.arc(bx + d, by, 5, 0.6, 5.6); g.stroke(); }); g.restore();
        if (!l) etiquette(g, defi ? 'Touche un bouton pour commencer' : 'Touche : gauche, droite, gauche…', w / 2, by + 40, { w: w, taille: 14 });
      }
    };
  };

  /* ---------- 4. Football ---------- */
  G.foot = function (defi, A) {
    var F = S.foot, CAS = defi ? [{ mur: [-1.2, 1.6], gardien: [-3.6, 0.6] }, { mur: [-1.6, 1.2], gardien: [-0.6, 3.6] }] : [{ mur: [-1.2, 1.2], gardien: [-3.6, -0.6] }, { mur: [-1.7, 1.5], gardien: [1.6, 3.6] }], n = 0, r = { vise: 0, point: 0 }, ph = '', t0 = 0, vol = null, issue = '', trace = null, prise = '', tour = 0; G.foot.CAS = CAS;
    return {
      r: r, reglages: [{ k: 'vise', nom: 'La flèche', a: 'à gauche', b: 'à droite', min: -20, max: 20, pas: 1 }, { k: 'point', nom: 'Où toucher le ballon', a: 'côté gauche', b: 'côté droit', min: -1, max: 1, pas: 0.05 }], boutons: [{ k: 'tire', nom: 'Tire !', un: true }],
      agir: function () { if (ph) return; vol = F.tir(r.vise, -r.point); issue = F.juge(vol, CAS[n].mur, CAS[n].gardien); ph = 'vol'; t0 = 0; A.son.tir(); },
      doigt: function (s, x, y, w, h) { if (s === 'pose') prise = Math.hypot(x - (w - 58), y - (h - 58)) < 66 ? 'point' : 'vise'; if (prise && s !== 'leve' && !ph) { if (prise === 'point') r.point = borne(-1, (x - (w - 58)) / 38, 1); else r.vise = borne(-20, Math.round((x - w / 2) / w * 70), 20); } if (s === 'leve') prise = ''; },
      etat: function () { return { ph: ph, n: n, cas: CAS[n], issue: issue }; },
      peindre: function (g, w, h, dt, t) {
        var hor = h * 0.36, Z = 4.4, CAM = 2.1, f = Math.min((h * 0.52) * Z / CAM, w * 1.9), C = CAS[n]; function pr(x, y, z) { var s = f / (z + Z); return [w / 2 + x * s, hor + (CAM - y) * s, s]; } D.peindre('foot', g, w, h, hor); tour += dt;
        // le but
        var A1 = pr(-F.POTEAU, 0, F.BUT), B1 = pr(F.POTEAU, 0, F.BUT), A2 = pr(-F.POTEAU, F.BARRE, F.BUT), B2 = pr(F.POTEAU, F.BARRE, F.BUT); g.strokeStyle = 'rgba(255,255,255,.6)'; g.lineWidth = 1; for (var i = 0; i <= 14; i++) { g.beginPath(); g.moveTo(mix(A1[0], B1[0], i / 14), A1[1]); g.lineTo(mix(A2[0], B2[0], i / 14), A2[1]); g.stroke(); } for (i = 0; i <= 5; i++) { g.beginPath(); g.moveTo(A1[0], mix(A1[1], A2[1], i / 5)); g.lineTo(B1[0], mix(A1[1], A2[1], i / 5)); g.stroke(); }
        g.fillStyle = 'rgba(255,212,60,.45)'; if (defi) { var z0 = n ? -F.POTEAU : C.gardien[1], z1 = n ? C.gardien[0] : F.POTEAU, a = pr(z0, 0, F.BUT), b = pr(z1, F.BARRE, F.BUT); g.fillRect(a[0], b[1], b[0] - a[0], a[1] - b[1]); } g.strokeStyle = '#fff'; g.lineWidth = Math.max(3, f * 0.008); g.lineCap = 'round'; g.beginPath(); g.moveTo(A1[0], A1[1]); g.lineTo(A2[0], A2[1]); g.lineTo(B2[0], B2[1]); g.lineTo(B1[0], B1[1]); g.stroke();
        var ip = 0, arr = 0; if (ph === 'vol') { t0 += dt * A.presse; ip = Math.min(vol.length - 1, Math.floor(t0 / 0.013)); arr = vol[ip][2] / F.BUT; }
        var gx = (C.gardien[0] + C.gardien[1]) / 2, vb = vol && F.au(vol, F.BUT), saut = ph && issue !== 'mur' && vb ? borne(C.gardien[0], vb[0], C.gardien[1]) : gx, q = pr(mix(gx, saut, doux(arr * 1.2 - 0.2)), 0, F.BUT); au(g, q[0], q[1], q[2] * 1.12, function () { P.dessine(g, 'Priya', { face: 0.12, f: 0, h: [0, 0.76], pA: [0.2, 0.05], pB: [-0.2, 0.05], gB: 1, mA: [0.4, 1.2], mB: [-0.4, 1.2], cA: -1, cB: 1, humeur: ph === 'but' ? 'oh' : '', temps: t }); });
        function mur() { var N = 3, l = C.mur[1] - C.mur[0]; for (var i = 0; i < N; i++) { var p = pr(C.mur[0] + l * (i + 0.5) / N, 0, F.MUR); P.ombre(g, p[0], p[1], p[2] * 0.3); au(g, p[0], p[1], p[2] * 1.12, function () { P.dessine(g, ['Tom', 'Leila', 'Tom'][i], { face: 0.12, f: 0, pA: [0.08, 0.05], pB: [-0.08, 0.05], gB: 1, mA: [0.05, 0.8], mB: [-0.05, 0.8], cA: -1, cB: 1, humeur: '', temps: t + i }); }); } }
        function balle() { if (!vol || !ph) return; var j = issue === 'mur' ? Math.min(ip, vol.findIndex(function (v) { return v[2] >= F.MUR; })) : ip, v = vol[j], p = pr(v[0], v[1], v[2]), o = pr(v[0], 0, v[2]); g.strokeStyle = 'rgba(255,255,255,.75)'; g.lineWidth = 4; g.setLineDash([2, 9]); g.lineCap = 'round'; g.beginPath(); for (var i = 0; i <= j; i += 4) { var u = pr(vol[i][0], vol[i][1], vol[i][2]); g.lineTo(u[0], u[1]); } g.stroke(); g.setLineDash([]); P.ombre(g, o[0], o[1], o[2] * 0.14, 0.3); P.ballon(g, p[0], p[1], Math.max(5, p[2] * 0.15), t0 * -r.point * 14, 'foot'); }
        if (ph && vol[ip][2] > F.MUR && issue !== 'mur') { balle(); mur(); } else { mur(); balle(); }
        if (!ph) { var d = F.tir(r.vise, -r.point), P0 = pr(0, 0, 0); for (i = 6; i < d.length && d[i][2] < F.MUR * (defi ? 0.62 : 1.3); i += 5) { q = pr(d[i][0], 0.02, d[i][2]); P.rond(g, q[0], q[1], Math.max(2.5, q[2] * 0.035), '#ffd23e'); } var ar = r.vise * PI / 180, e = pr(Math.sin(ar) * 2.2, 0, Math.cos(ar) * 2.2); fleche(g, P0[0], P0[1] - f * 0.02, e[0], e[1], 9, '#ffb52e'); if (trace) { g.strokeStyle = 'rgba(255,255,255,.35)'; g.lineWidth = 2; g.beginPath(); trace.forEach(function (v, i) { if (i % 6 === 0) { var u = pr(v[0], v[1], v[2]); g.lineTo(u[0], u[1]); } }); g.stroke(); } P.ombre(g, P0[0], P0[1], P0[2] * 0.15, 0.3); P.ballon(g, P0[0], P0[1] - P0[2] * 0.11, P0[2] * 0.13, 0, 'foot'); }
        // Sam, à gauche du ballon
        q = pr(-0.62, 0, 0.1); au(g, q[0], q[1], q[2] * 0.72, function () { var c = ph === 'vol' && t0 < 0.35 ? Math.sin(t0 / 0.35 * PI) : 0; P.ombre(g, 0, 0, 0.25); P.dessine(g, 'Sam', { dos: true, h: [0, 0.8], b: -c * 0.12, pA: [0.08 + c * 0.45, 0.05 + c * 0.2], pB: [-0.06, 0.05], mA: [0.2 + c * 0.1, 0.9], mB: [-0.24, 0.88 + c * 0.2] }); });
        // le gros ballon : où le pied touche
        var bx = w - 58, by = h - 58; g.fillStyle = 'rgba(20,26,70,.6)'; g.beginPath(); g.arc(bx, by, 52, 0, 7); g.fill(); P.ballon(g, bx, by, 42, 0, 'foot'); P.rond(g, bx + r.point * 32, by, 11, '#fff'); P.rond(g, bx + r.point * 32, by, 8, '#e2574c'); if (Math.abs(r.point) > 0.1) { g.strokeStyle = '#ffd23e'; g.lineWidth = 4; g.lineCap = 'round'; g.beginPath(); if (r.point > 0) g.arc(bx, by, 48, -0.4, -1.4 - r.point, true); else g.arc(bx, by, 48, PI + 0.4, PI + 1.4 - r.point); g.stroke(); }
        if (ph === 'vol' && t0 > (issue === 'mur' ? 1 : vol.length * 0.013 + 0.35)) { if (issue === 'but') { A.son.oui(); n++; if (n >= CAS.length) { n = CAS.length - 1; ph = 'fin'; A.gagne(); } else { ph = ''; trace = null; vol = null; r.vise = 0; r.point = 0; A.dit(defi ? 'But ! Maintenant, la gardienne laisse le coin gauche. Fais le contraire !' : 'But ! Encore un : la gardienne a changé de côté.', 'bravo'); } } else { ph = ''; trace = vol; A.son.non(); A.faute(); A.dit(issue === 'mur' ? 'Dans le mur ! Vise à côté, puis touche le ballon du côté où tu vises : il reviendra.' : issue === 'gardien' ? 'Arrêté ! La gardienne était là. Vise plus loin d’elle.' : 'À côté ! La trace blanche montre ton tir. Vise plus près, ou donne plus d’effet.', 'oh'); } }
      }
    };
  };

  /* ---------- 5. Basket en fauteuil ---------- */
  G.fauteuil = function (defi, A) {
    var CAS = defi ? [{ sol: 'parquet', zone: [9.4, 10.9], max: 4 }, { sol: 'tapis', zone: [4.6, 5.7], max: 4 }] : [{ sol: 'parquet', zone: [8, 12], max: 99 }], PETITE = 1.2, GRANDE = 2.2, n = 0, s = S.fauteuil.depart(CAS[0].sol), a = 0, main = 0, bal = 0, ph = '', t0 = 0, prise = null; G.fauteuil.CAS = CAS; G.fauteuil.FORCES = [PETITE, GRANDE];
    function pousse(f) { if (ph || main) return; if (s.poussees >= CAS[n].max) return; if (!S.fauteuil.pousse(s, f)) { A.son.sifflet(); A.faute(); A.dit('Sifflet ! Deux poussées, puis on fait rebondir le ballon. C’est la règle du marcher.', 'oh'); return; } main = 0.01; A.son.pas(); }
    function recommence(q) { ph = 'rate'; t0 = 0; A.son.non(); A.faute(); A.dit(q, 'oh'); }
    return {
      r: {}, reglages: [], boutons: [{ k: 'petite', nom: 'Petite poussée', un: true }, { k: 'grande', nom: 'Grande poussée', un: true }, { k: 'dribble', nom: 'Rebond' }],
      agir: function (q) { if (ph) return; if (q === 'dribble') { if (bal) return; S.fauteuil.dribble(s); bal = 0.01; A.son.rebond(); } else pousse(q === 'petite' ? PETITE : GRANDE); },
      doigt: function (q, x, y, w) { if (q === 'pose') prise = x; if (q === 'leve' && prise !== null) { var d = x - prise; if (d > 26) pousse(d > w * 0.28 ? GRANDE : PETITE); prise = null; } },
      etat: function () { return { ph: ph, x: s.x, v: s.v, mains: s.mains, poussees: s.poussees, n: n, zone: CAS[n].zone, libre: !main && !bal }; },
      peindre: function (g, w, h, dt, t) {
        var C = CAS[n], sol = h * 0.84, k = Math.min(h * 0.84 / 3.3, w / 4.4), av = s.x, px, cam, X, i; if (!ph) for (i = 0; i < A.presse; i++) S.fauteuil.avance(s, dt); a += (s.x - av) / P.ROUE; if (main) { main += dt * 2.6 * A.presse; if (main >= 1) main = 0; } if (bal) { bal += dt * 1.9 * A.presse; if (bal >= 1) bal = 0; }
        px = s.x; cam = borne(0, px - 1.1, 9.8); X = function (m) { return w * 0.12 + (m - cam) * k; }; var pan = 13.6; D.peindre('fauteuil', g, w, h, sol - k * 0.18);
        if (C.sol === 'tapis') { g.fillStyle = '#8a6fd0'; g.fillRect(0, sol - k * 0.05, w, k * 0.3); g.fillStyle = 'rgba(255,255,255,.28)'; for (i = 0; i < 90; i++) g.fillRect(X(i * 0.25), sol - k * 0.05 + (i % 3) * k * 0.09, 3, 2); }
        g.fillStyle = 'rgba(63,120,207,.55)'; g.fillRect(X(C.zone[0]), sol - k * 0.05, (C.zone[1] - C.zone[0]) * k, k * 0.3); g.strokeStyle = '#fff'; g.lineWidth = 3; g.strokeRect(X(C.zone[0]), sol - k * 0.05, (C.zone[1] - C.zone[0]) * k, k * 0.3); for (i = 1; i < 14; i++) { g.fillStyle = 'rgba(255,255,255,.8)'; g.fillRect(X(i) - 1, sol + k * 0.27, 2, 8); if (i % 2 === 0) { g.font = '800 14px ' + POLICE; g.textAlign = 'center'; g.fillStyle = '#5b2a12'; g.fillText(i + ' m', X(i), Math.min(h - 8, sol + k * 0.27 + 20)); } }
        // le panier
        var bx = X(C.sol === 'tapis' ? C.zone[1] + 1.8 : pan), by = sol - 2.62 * k; g.strokeStyle = '#4d5880'; g.lineWidth = k * 0.08; g.lineCap = 'round'; g.beginPath(); g.moveTo(bx + 0.5 * k, sol); g.lineTo(bx + 0.5 * k, by - 0.1 * k); g.lineTo(bx + 0.1 * k, by - 0.15 * k); g.stroke(); g.fillStyle = '#fff'; g.fillRect(bx + 0.02 * k, by - 0.62 * k, 0.07 * k, 0.78 * k); g.fillStyle = '#e2574c'; g.fillRect(bx + 0.02 * k, by - 0.3 * k, 0.07 * k, 0.05 * k); g.strokeStyle = 'rgba(255,255,255,.9)'; g.lineWidth = 1.6; for (i = 0; i <= 4; i++) { g.beginPath(); g.moveTo(bx - (0.42 - i * 0.1) * k, by); g.lineTo(bx - (0.34 - i * 0.055) * k, by + 0.34 * k); g.stroke(); } g.strokeStyle = '#f0591f'; g.lineWidth = k * 0.045; g.beginPath(); g.moveTo(bx - 0.43 * k, by); g.lineTo(bx, by); g.stroke();
        P.ombre(g, X(px), sol, k * 0.5); var tir = ph === 'tir' || ph === 'fin' ? t0 : 0; if (ph) t0 += dt * A.presse; var leve = tir ? doux(tir / 0.35) : 0;
        au(g, X(px), sol, k, function () { P.fauteuil(g, 'Maya', { a: a, main: main ? doux(main) : 0.25, buste: main ? Math.sin(main * PI) * 0.28 : 0, humeur: ph === 'fin' ? 'joie' : ph === 'rate' ? 'oh' : '', temps: t, mA: leve ? [mix(0.25, 0.22, leve), mix(0.7, 1.42, leve)] : bal ? [0.42, 0.72 - Math.sin(bal * PI) * 0.12] : null, mB: leve ? [mix(0.2, 0.16, leve), mix(0.7, 1.4, leve)] : null }); });
        var B = [X(px) + 0.2 * k, sol - 0.68 * k]; if (bal) { var u = Math.abs(Math.cos(bal * PI)); B = [X(px) + 0.5 * k, sol - (0.12 + u * 0.55) * k]; } if (tir) { var q = borne(0, (tir - 0.35) / 0.9, 1), x0 = X(px) + 0.22 * k, y0 = sol - 1.52 * k, x1 = bx - 0.22 * k; B = tir < 0.35 ? [mix(B[0], x0, leve), mix(B[1], y0, leve)] : [mix(x0, x1, q), mix(y0, by, q) - Math.sin(q * PI) * 0.7 * k]; if (q >= 1) B[1] = by + Math.min(2.4 * k, (tir - 1.25) * 3.2 * k); if (q >= 1 && !s.marque) { s.marque = true; A.son.oui(); } } P.ballon(g, B[0], B[1], 0.125 * k, a, 'basket');
        // ce qui reste : deux mains, puis les poussées
        for (i = 0; i < 2; i++) { P.rond(g, 26 + i * 30, 26, 12, i < s.mains ? '#f0674f' : 'rgba(255,255,255,.9)'); g.fillStyle = i < s.mains ? '#fff' : '#1d2550'; g.font = '800 15px ' + POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(i + 1, 26 + i * 30, 27); } if (C.max < 9) etiquette(g, 'Reste : ' + (C.max - s.poussees), w - 60, 26, { w: w });
        if (px < C.zone[0] - 1.5 && X(C.zone[0]) > w * 0.86) fleche(g, w - 62, sol - 0.5 * k, w - 14, sol - 0.5 * k, 9, '#3f78cf');
        if (!ph) { if (px > C.zone[1] + (defi ? 0.02 : 0.6)) recommence('Trop loin ! Rien n’arrête le fauteuil d’un coup. Pousse moins fort, ou plus tôt.'); else if (s.v === 0 && !main && px >= C.zone[0]) { ph = 'tir'; t0 = 0; s.marque = false; A.son.tir(); } else if (s.v === 0 && !main && s.poussees >= C.max) recommence('Plus de poussées, et la zone est encore devant. Commence par une grande !'); }
        else if (ph === 'rate' && t0 > 1.5) { ph = ''; s = S.fauteuil.depart(C.sol); } else if (ph === 'tir' && t0 > 1.9) { n++; if (n >= CAS.length) { n = CAS.length - 1; ph = 'fin'; A.gagne(); } else { ph = ''; s = S.fauteuil.depart(CAS[n].sol); A.dit('Panier ! Et maintenant, sur un gros tapis. L’élan ne dure pas : essaie !', 'bravo'); } }
      }
    };
  };

  /* ---------- 6. Patinage ---------- */
  G.patin = function (defi, A) {
    var ZONES = defi ? [[1.6, 2.2], [2.8, 3.5], [1.05, 1.5], [2.2, 2.8], [1.5, 2]] : [[2.9, 4], [0.8, 1.25], [2.9, 4]], DIRE = defi ? [] : ['', 'Très vite ! Et maintenant, tout doucement : ouvre grand ses bras.', 'Et pour finir, la toupie : serre les bras très fort !'], TIENS = defi ? 1.3 : 0.9, r = { bras: 0.3 }, s = S.patin.depart(0.95), n = 0, tenu = 0, attente = 0, fin = false, phi = 0, prise = false, note = 0; G.patin.ZONES = ZONES;
    function rayon() { return mix(S.patin.MAX, S.patin.MIN, r.bras); }
    return {
      r: r, reglages: [{ k: 'bras', nom: 'Les bras d’Aino', a: 'ouverts', b: 'serrés', min: 0, max: 1, pas: 0.01 }], boutons: [],
      doigt: function (q, x, y, w, h) { if (q === 'pose') prise = true; if (q === 'leve') prise = false; if (prise) r.bras = borne(0, 1 - (Math.abs(x - w / 2) - 14) / (Math.min(w * 0.4, h * 0.42) - 14), 1); },
      etat: function () { return { v: S.patin.vitesse(s), zone: ZONES[n], n: n, fin: fin }; },
      peindre: function (g, w, h, dt, t) {
        var sol = h * 0.9, k = Math.min(h * 0.9 / 2.05, w / 2.6), X = w * 0.5, v, Z = ZONES[n]; D.peindre('patin', g, w, h, sol - k * 0.24); for (var i = 0; i < A.presse; i++) S.patin.avance(s, dt, rayon()); v = S.patin.vitesse(s); phi += v * dt * (A.calme ? 0.12 : 0.42) * 2 * PI;
        if (!fin) { if (v >= Z[0] && v <= Z[1]) { tenu += dt * A.presse; note += dt; if (note > 0.3) { note = 0; A.son.note(n * 2 + Math.floor(tenu * 3)); } } else tenu = Math.max(0, tenu - dt * 0.5); attente += dt * A.presse; if (tenu >= TIENS) { tenu = 0; attente = 0; n++; s.L = 0.95 * S.patin.inertie(S.patin.MAX); if (n >= ZONES.length) { n = ZONES.length - 1; fin = true; A.gagne(); } else { A.son.oui(); if (DIRE[n]) A.dit(DIRE[n], 'bravo'); } } else if (attente > 16) { attente = 0; A.faute(); A.dit(v < Z[0] ? 'Elle tourne trop lentement : serre un peu ses bras vers son corps.' : 'Elle tourne trop vite : écarte un peu ses bras.', ''); } }
        P.ombre(g, X, sol, k * 0.3, 0.25); g.strokeStyle = 'rgba(255,255,255,.7)'; g.lineWidth = 2; g.beginPath(); g.ellipse(X, sol + 4, k * 0.2, k * 0.035, 0, 0, 7); g.stroke();
        var c = Math.cos(phi), q = Math.sin(phi), l = s.r, y = mix(1.12, 1.02, r.bras); au(g, X, sol, k, function () { var mA = [c * l + q * 0.06, y], mB = [-c * l + q * 0.06, y]; P.dessine(g, 'Aino', { ombre: 0, face: 0.05 + 0.07 * Math.abs(c), dos: Math.sin(phi) < -0.35, f: borne(-0.1, Math.cos(phi) * 0.1, 0.1), h: [0, 0.83], pB: [0, 0.08], pA: [c * 0.09, 0.2], gA: c > 0 ? -1 : 1, mA: c >= 0 ? mA : mB, mB: c >= 0 ? mB : mA, cA: -1, cB: 1, vole: borne(0, (v - 0.8) / 2.6, 1), humeur: fin ? 'joie' : '', brasDevant: true, temps: t }); });
        if (!A.calme && v > 1.6) { g.strokeStyle = 'rgba(255,255,255,' + Math.min(0.6, (v - 1.6) * 0.3) + ')'; g.lineWidth = 3; g.lineCap = 'round'; [0.5, 0.9, 1.25].forEach(function (y, i) { g.beginPath(); g.ellipse(X, sol - y * k, k * (0.34 + i * 0.03), k * 0.07, 0, phi + i, phi + i + 1.5); g.stroke(); }); }
        // le cadran
        var R0 = Math.min(56, w * 0.15, h * 0.17), cx = R0 + 18, cy = R0 + 20, an = function (v) { return PI * (0.85 + 1.3 * borne(0, v / 4.2, 1)); }; P.rond(g, cx, cy, R0 + 9, 'rgba(20,26,70,.82)'); g.lineCap = 'butt'; g.lineWidth = R0 * 0.24; g.strokeStyle = 'rgba(255,255,255,.22)'; g.beginPath(); g.arc(cx, cy, R0 * 0.8, an(0), an(4.2)); g.stroke(); g.strokeStyle = '#53d477'; g.beginPath(); g.arc(cx, cy, R0 * 0.8, an(Z[0]), an(Z[1])); g.stroke(); g.strokeStyle = '#fff'; g.lineWidth = 4; g.lineCap = 'round'; g.beginPath(); g.moveTo(cx, cy); g.lineTo(cx + Math.cos(an(v)) * R0 * 0.82, cy + Math.sin(an(v)) * R0 * 0.82); g.stroke(); P.rond(g, cx, cy, 6, '#ffd23e'); g.font = '800 14px ' + POLICE; g.textAlign = 'center'; g.fillStyle = '#fff'; g.fillText(v.toFixed(1).replace('.', ','), cx, cy + R0 * 0.55); g.strokeStyle = '#ffd23e'; g.lineWidth = 5; g.beginPath(); g.arc(cx, cy, R0 + 6, -PI / 2, -PI / 2 + 2 * PI * borne(0, tenu / TIENS, 1)); if (tenu > 0.02) g.stroke();
        for (i = 0; i < ZONES.length; i++) P.rond(g, w - 20 - (ZONES.length - 1 - i) * 22, 22, 8, i < n || fin ? '#ffd23e' : 'rgba(255,255,255,.45)');
      }
    };
  };

  /* ---------- 7. Natation ---------- */
  G.nage = function (defi, A) {
    var N = S.nage, BUT = 12, TEMPS = 18.9, r = defi ? { prof: 0.6 } : { forme: 0, prof: 0.1 }, s = N.depart(), ph = 'mur', t0 = 0, record = 0, prise = null, bulles = []; s.prof = r.prof; G.nage.BUT = BUT; G.nage.TEMPS = TEMPS;
    var PROF = { k: 'prof', nom: 'La profondeur', a: 'en surface', b: 'au fond', min: 0.05, max: 1, pas: 0.01 };
    function remet() { s = N.depart(); ph = 'mur'; }
    return {
      r: r, reglages: defi ? [PROF] : [{ k: 'forme', nom: 'Le corps', a: 'bras ouverts', b: 'en flèche', min: 0, max: 1, pas: 0.02 }, PROF], boutons: defi ? [{ k: 'pousse', nom: 'Pousse sur le mur !', un: true }, { k: 'nage', nom: 'Nage !', un: true }] : [{ k: 'pousse', nom: 'Pousse sur le mur !', un: true }],
      agir: function (q) { if (q === 'pousse' && ph === 'mur') { s = N.depart(); s.prof = r.prof; ph = 'glisse'; A.son.eau(); } if (q === 'nage' && ph === 'glisse' && !s.nage) { s.nage = true; A.son.eau(); } },
      doigt: function (q, x, y, w, h) { if (q === 'pose') prise = [x, y, r.forme, r.prof]; else if (q === 'bouge' && prise && (defi || ph === 'mur')) { r.prof = borne(0.05, prise[3] + (y - prise[1]) * 1.6 / h, 1); if (!defi) r.forme = borne(0, prise[2] + (x - prise[0]) * 2.4 / w, 1); } else if (q === 'leve') prise = null; },
      etat: function () { return { ph: ph, x: s.x, v: s.v, t: s.t, sorti: s.sorti, nage: s.nage, prof: s.prof }; },
      peindre: function (g, w, h, dt, t) {
        var surf = h * 0.27, i, k = Math.min(w / 3.3, (h - surf) / 1.5), cam = Math.max(0, s.x - 0.9), X = function (m) { return w * 0.2 + (m - cam) * k; }, Y = function (p) { return surf + p * k * 1.12 + k * 0.12; }, forme = defi ? 1 : r.forme; D.peindre('nage', g, w, h, surf);
        if (ph === 'mur') s.prof += (r.prof - s.prof) * Math.min(1, dt * 8); if (ph === 'glisse') for (i = 0; i < A.presse; i++) N.avance(s, dt, forme, r.prof);
        var vague = ph === 'glisse' ? borne(0, 1 - s.prof / 0.55, 1) * s.v * 4.2 : 1.2; g.fillStyle = 'rgba(255,255,255,.75)'; g.beginPath(); g.moveTo(0, surf + 5); for (i = 0; i <= w; i += 6) { var d = (i - X(s.x)) / k; g.lineTo(i, surf - 1.5 - Math.sin(i * 0.05 - t * 5) * 1.6 - (d < 0.9 ? vague * Math.exp(-Math.pow((d + 0.3) * 0.8, 2)) * (1.4 + Math.sin(d * 9 + t * 9)) : 0)); } g.lineTo(w, surf + 5); g.fill();
        // la ligne d'eau, les repères
        for (i = Math.floor(cam * 2) - 2; i < cam * 2 + w / k * 2 + 1; i++) { var x = X(i / 2); P.rond(g, x, surf + 3, 4.5, i % 4 < 2 ? '#e2574c' : '#fff'); } for (i = 0; i <= 25; i += 1) { x = X(i); if (x < -40 || x > w + 40) continue; g.fillStyle = 'rgba(255,255,255,.55)'; g.fillRect(x - 1, h - 24, 2, 9); if (i % 5 === 0 || i === BUT && !defi) etiquette(g, i + ' m', x, h - 13, { taille: 14 }); }
        var but = defi ? 15 : BUT; x = X(but); if (x < w + 30) { g.strokeStyle = defi ? '#ff7043' : '#ffd23e'; g.lineWidth = 4; g.setLineDash([9, 8]); g.beginPath(); g.moveTo(x, surf); g.lineTo(x, h - 26); g.stroke(); g.setLineDash([]); g.strokeStyle = '#6b4a34'; g.lineWidth = 4; g.beginPath(); g.moveTo(x, surf); g.lineTo(x, surf - 44); g.stroke(); g.fillStyle = defi ? '#ff7043' : '#ffd23e'; g.beginPath(); g.moveTo(x, surf - 44); g.lineTo(x + 30, surf - 34); g.lineTo(x, surf - 24); g.fill(); } x = X(25); if (defi && x < w + 20) { g.fillStyle = '#e9eef4'; g.fillRect(x, surf - 8, 90, h); } x = X(0) - 0.62 * k; if (x > -5) { g.fillStyle = '#e9eef4'; g.fillRect(x - 200, surf - 12, 200, h); g.fillStyle = '#c4d2de'; g.fillRect(x - 6, surf - 12, 6, h); }
        if (ph === 'glisse' && s.v > 0.5 && bulles.length < 26 && !A.calme) bulles.push([s.x - 0.6, s.prof + (Math.random() - 0.5) * 0.12, 1.5 + Math.random() * 3]); bulles = bulles.filter(function (b) { b[1] -= dt * 0.35; P.rond(g, X(b[0]), Y(b[1]), b[2], 'rgba(255,255,255,.6)'); return b[1] > 0; });
        g.save(); g.translate(X(s.x), Y(s.prof)); if (!s.nage) g.rotate(Math.sin(t * 2) * 0.015); g.rotate(PI / 2); g.scale(k * 0.86, k * 0.86); g.translate(0, 0.86); var pu = ph === 'mur' ? 1 : doux(1 - s.t / 0.3), cy = s.t * 7, bat = s.nage ? Math.sin(cy * 2) * 0.13 : ph === 'glisse' ? Math.sin(s.t * 6) * 0.03 : 0;
        P.dessine(g, 'Kai', { h: [0.02, mix(0.82, 0.6, pu)], b: 0.02, t: s.nage ? 0.15 : 0.25 * forme, pA: [bat + pu * 0.1, mix(0.06, 0.12, pu)], pB: [-bat + pu * 0.05, mix(0.06, 0.12, pu)], aA: 1.2 * (1 - pu), aB: 1.2 * (1 - pu), mA: s.nage ? [Math.sin(cy) * 0.36, 1.18 + Math.cos(cy) * 0.4] : [mix(0.42, 0.03, forme), mix(1.1, 1.58, forme)], mB: s.nage ? [-Math.sin(cy) * 0.36, 1.18 - Math.cos(cy) * 0.4] : [mix(-0.4, -0.01, forme), mix(1.12, 1.57, forme)], cA: -1, cB: 1, humeur: ph === 'fin' ? 'joie' : '', temps: t }); g.restore();
        jauge(g, 14, 12, Math.min(190, w * 0.5), 22, s.v / 3, s.v > 1.3 ? '#53c46b' : '#ffb52e', 'Vitesse', defi ? N.NAGE / 3 : 0); if (defi) etiquette(g, s.t.toFixed(1).replace('.', ',') + ' s', w - 46, 23, { w: w }); else if (record) etiquette(g, 'Mieux : ' + record.toFixed(1).replace('.', ',') + ' m', w - 70, 23, { w: w, taille: 14 });
        if (ph === 'glisse' && !defi && (s.v < 0.35 || s.x >= BUT)) { record = Math.max(record, s.x); if (s.x >= BUT) { ph = 'fin'; A.son.oui(); A.gagne(); } else { ph = 'pause'; t0 = 0; A.faute(); A.dit((forme < 0.7 ? 'L’eau s’accroche à ses bras. Fais-le plus long et plus fin, comme une flèche.' : r.prof < 0.35 ? 'Regarde les vagues qu’il fait ! Descends-le un peu plus bas.' : 'Tout près ! Encore un peu plus en flèche, encore un peu plus bas.'), 'oh'); } }
        if (ph === 'glisse' && defi) { if (!s.sorti && s.x > 15) { ph = 'pause'; t0 = 0; A.son.sifflet(); A.faute(); A.dit('Sifflet ! Sa tête n’était pas sortie avant la ligne des 15 mètres. Remonte plus tôt.', 'oh'); } else if (s.x >= 25) { if (s.t <= TEMPS) { ph = 'fin'; A.son.oui(); A.gagne(); } else { ph = 'pause'; t0 = 0; A.faute(); A.dit('Arrivé, mais un peu lent. Reste bien bas au début, et nage dès que la vitesse touche le trait blanc.', ''); } } else if (s.v < 0.32 && !s.nage) { ph = 'pause'; t0 = 0; A.faute(); A.dit('Il s’est arrêté ! Touche « Nage » avant qu’il perde sa vitesse.', 'oh'); } }
        if (ph === 'pause') { t0 += dt * A.presse; if (t0 > 1.6) remet(); }
      }
    };
  };

  /* ---------- 8. Course de fond ---------- */
  G.course = function (defi, A) {
    var E = S.course, LONG = 1000, LIMITE = 243, KIP = defi ? 4.35 : 4.2, VENT = defi ? 3 : 0, r = { allure: 3.6 }, s = E.depart(), k2 = defi ? 2.5 : 0, ph = '', pas = 0, pask = 0, t0 = 0, sec = false, prise = null, abri = false, VITE = 9; G.course.LIMITE = LIMITE; G.course.KIP = KIP; G.course.VENT = VENT;
    function but() { if (defi && abri && Math.abs(r.allure - KIP) <= 0.26) return KIP + (k2 - s.x - 2) * 0.25; return r.allure; }      // dans son sillage, on se cale sur lui
    return {
      r: r, reglages: [{ k: 'allure', nom: 'La vitesse', a: 'doucement', b: 'très vite', min: 3, max: 6, pas: 0.05 }], boutons: [{ k: 'part', nom: 'Partez !', un: true }],
      agir: function () { if (ph) return; ph = 'court'; A.son.sifflet(); }, regle: function () { },
      doigt: function (q, x, y, w) { if (q === 'pose') prise = [x, r.allure]; else if (q === 'bouge' && prise) r.allure = borne(3, prise[1] + (x - prise[0]) * 4 / w, 6); else if (q === 'leve') prise = null; },
      etat: function () { return { ph: ph, x: s.x, t: s.t, r: s.r, vide: s.vide, k: k2, abri: abri }; },
      peindre: function (g, w, h, dt, t) {
        var sol = h * 0.84, k = Math.min(h * 0.84 / 2.15, w / 3.4), i, u; if (ph === 'court') { u = dt * VITE * A.presse; var m = Math.max(1, Math.ceil(u / 0.1)); for (i = 0; i < m && s.x < LONG; i++) { abri = defi && k2 - s.x > 0.4 && k2 - s.x < 4.2; E.avance(s, u / m, but(), VENT, abri); k2 += KIP * u / m; if (s.vide && !sec) { sec = true; A.faute(); A.dit(defi ? 'Plus de souffle ! Le vent l’a épuisée. Laisse-la récupérer, puis reviens derrière Kiptoo.' : 'Plus de souffle ! Elle est obligée de ralentir. La prochaine fois, garde-en pour la fin.', 'oh'); } if (!s.vide) sec = false; } }
        D.peindre('course', g, w, h, sol - k * 0.32); pas += (ph === 'court' ? s.v : 0) * dt * 0.62; pask += (ph === 'court' ? KIP : 0) * dt * 0.62; var X0 = w * (defi ? 0.4 : 0.44), dec = (s.x / VITE * k * 1.2) % (k * 1.6);
        g.fillStyle = 'rgba(255,240,220,.55)'; g.fillRect(0, sol + k * 0.2, w, 3); for (i = -1; i < w / (k * 1.6) + 1; i++) { x = i * k * 1.6 - dec; P.rond(g, x, sol + k * 0.33, k * 0.05, 'rgba(90,30,10,.35)', k * 0.018); g.strokeStyle = '#7f9a4c'; g.lineWidth = 3; g.lineCap = 'round'; [-0.05, 0, 0.05].forEach(function (d) { g.beginPath(); g.moveTo(x + k * 0.6, sol - k * 0.27); g.lineTo(x + k * (0.6 + d * 1.6), sol - k * 0.4); g.stroke(); }); }
        if (defi) { g.strokeStyle = 'rgba(255,255,255,.6)'; g.lineWidth = 3; g.lineCap = 'round'; for (i = 0; i < 7; i++) { var x = w - ((t * 190 + i * 131) % (w + 90)), y = sol - k * (0.35 + (i * 0.37) % 1.4); g.beginPath(); g.moveTo(x, y); g.quadraticCurveTo(x + 22, y - 5, x + 46, y); g.stroke(); } }
        var dK = (k2 - s.x) * k * (defi ? 0.38 : 0.05), kx = X0 + borne(-w * 0.7, dK, w * 0.75); function kip() { P.ombre(g, kx, sol - k * 0.14, k * 0.26); au(g, kx, sol - k * 0.14, k * 0.95, function () { var p = foulee(pask); p.temps = t + 1; P.dessine(g, 'Kiptoo', p); }); } if (kx > -60 && kx < w + 60) { kip(); } else etiquette(g, kx < 0 ? 'Kiptoo est derrière' : 'Kiptoo est loin devant', kx < 0 ? 80 : w - 90, sol - k * 1.2, { w: w, taille: 14 });
        P.ombre(g, X0, sol, k * 0.28); au(g, X0, sol, k, function () { var p = ph === 'court' ? foulee(pas, 0.8 + s.v * 0.06) : ph === 'fin' ? { mA: [0.3, 1.5], mB: [-0.25, 1.48], humeur: 'joie' } : { h: [0, 0.72], b: 0.35, pA: [0.24, 0.05], pB: [-0.26, 0.07], aB: 0.5, mA: [0.05, 0.75], mB: [0.36, 0.98], poing: true }; if (s.vide) { p.humeur = 'oh'; p.b = 0.3; } p.temps = t; P.dessine(g, 'Chebet', p); });
        if (abri && ph === 'court') etiquette(g, 'à l’abri', X0, sol - 1.75 * k, { fond: '#bff0c8', w: w });
        var bl = Math.min(210, w * 0.52); jauge(g, 14, 14, bl, 22, s.r / E.RESERVE, s.r > 40 ? '#53c46b' : s.r > 15 ? '#ffb52e' : '#f0674f', 'Souffle'); etiquette(g, Math.floor(s.t / 60) + ' min ' + ('0' + Math.floor(s.t % 60)).slice(-2), w - 58, 25, { w: w });
        var py = 56, pw = w - 40; g.fillStyle = 'rgba(20,26,70,.6)'; g.beginPath(); g.roundRect(16, py - 5, pw + 8, 10, 5); g.fill(); P.rond(g, 20 + pw * borne(0, k2 / LONG, 1), py, 7, '#ffcf3f'); P.rond(g, 20 + pw * borne(0, s.x / LONG, 1), py, 9, '#fff'); P.rond(g, 20 + pw * borne(0, s.x / LONG, 1), py, 7, '#d8322c'); g.fillStyle = '#fff'; g.fillRect(18 + pw, py - 11, 3, 22);
        if (ph === 'court' && s.x >= LONG) { var bon = defi ? k2 - s.x <= 6 : s.t <= LIMITE; if (bon) { ph = 'fin'; A.son.oui(); A.gagne(); } else { ph = 'pause'; t0 = 0; A.faute(); A.dit(defi ? 'Kiptoo est arrivé avant. Reste collée derrière lui, à la même vitesse, jusqu’au bout.' : 'Kiptoo est arrivé avant ! ' + (s.r > 40 ? 'Il te restait beaucoup de souffle : va un peu plus vite.' : 'Tu es partie trop vite. Cherche une allure que tu peux tenir.'), ''); } }
        if (ph === 'pause') { t0 += dt * A.presse; if (t0 > 1.8) { ph = ''; s = E.depart(); k2 = defi ? 2.5 : 0; } }
      }
    };
  };

  R.Gestes = G; R.Peinture = { etiquette: etiquette, fleche: fleche, poids: poids };
})(window);
