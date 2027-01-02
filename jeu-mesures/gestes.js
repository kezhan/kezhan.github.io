// The hands of the school-year benches (annees.js) : one small controller per new kind of challenge, in the same form as those of jeu.js.
// jeu.js calls Mesures.gestes(O) once; O holds what the controllers share (the scene helpers, the sounds, gagne, oups…).
(function () {
  'use strict';
  window.Mesures.gestes = function (O) {
    var M = window.Mesures, D = window.Dessins, C = D.C, COUL = D.COULEURS, n = O.n, Z = O.Z, borne = O.borne, marge = O.marge, sons = O.sons, NB = '\u00a0', G = {};
    var PASTEL = ['#ffd98a', '#9fd3ec', '#cdeebb', '#f6b7ab', '#d9c6f0', '#ffe9b8'];
    function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
    function texte(x, y, t, s, c, o) { return '<text x="' + n(x) + '" y="' + n(y) + '" font-size="' + n(s) + '" text-anchor="' + (o || 'middle') + '" fill="' + (c || C.encre) + '">' + t + '</text>'; }
    function trait(d, c, l, plus) { return '<path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round" ' + (plus || '') + '/>'; }
    function pasApas(moins, plus, ok) {
      return '<div class="commandes"><button type="button" class="rond petit" data-a="moins" aria-label="' + moins + '"><svg viewBox="0 0 100 100" aria-hidden="true">' + O.MOINS + '</svg></button><button type="button" class="rond petit" data-a="plus" aria-label="' + plus + '"><svg viewBox="0 0 100 100" aria-hidden="true">' + O.PLUS + '</svg></button>' + O.boutonValider(ok) + '</div>';
    }
    function clavier(S, d, a, v, mot) { if (!O.clavAction(S, a, v)) return; var r = M.juge(d, S); if (r.ok) O.gagne(mot()); else O.oups(r.aide); }

    /* ───────── ★ a ribbon as long as the object ───────── */
    G.ruban = {
      init: function (d) { return { l: 12, dec: d.dec, tire: null, montre: false }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), e = borne(h * 0.16, 34, 74), U = (w - 2 * m - 50) / 100, x0 = m + 10, y1 = h * 0.3, y2 = h * 0.68, x = x0 + S.l * U, nom = maj(M.SORTES[d.objet].un), s;
        S.g = { x0: x0, U: U };
        s = '<path d="M' + n(x0) + ' ' + n(y1 - e) + 'V' + n(y2 + e) + '" stroke="' + C.bleu + '" stroke-width="2" stroke-dasharray="5 6" opacity=".6"/>';
        s += Z('objet', nom + '\u00a0: flèches pour déplacer', x0 + S.dec * U, y1 - e / 2, d.t * U, e, D.long(d.objet, x0 + S.dec * U, y1, d.t * U, e * 0.8, COUL[d.k % COUL.length]), 'bout');
        if (S.montre) s += '<rect x="' + n(x0) + '" y="' + n(y2 - e * 0.5) + '" width="' + n(d.t * U) + '" height="' + n(e) + '" fill="none" stroke="' + C.encre + '" stroke-width="2.500" stroke-dasharray="8 6"/>' + '<path d="M' + n(x0 + d.t * U) + ' ' + n(y1) + 'V' + n(y2 + e * 0.5) + '" stroke="' + C.encre + '" stroke-width="2" stroke-dasharray="5 6"/>';
        s += '<path d="M' + n(x0) + ' ' + n(y2 - e * 0.32) + 'H' + n(x) + 'v' + n(e * 0.64) + 'H' + n(x0) + 'z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="2"/><path d="M' + n(x0) + ' ' + n(y2 - e * 0.13) + 'H' + n(x) + 'M' + n(x0) + ' ' + n(y2 + e * 0.13) + 'H' + n(x) + '" stroke="#fff" stroke-width="2" opacity=".55"/>';
        var r = Math.max(22, e * 0.42);
        s += Z('bout', 'Le bout du ruban\u00a0: flèches pour l’allonger', x - r + 6, y2 - r, 2 * r, 2 * r, '<circle cx="' + n(x + 6) + '" cy="' + n(y2) + '" r="' + n(r) + '" fill="#fff" stroke="' + C.encre + '" stroke-width="2.500"/><g transform="translate(' + n(x + 6 - r * 0.55) + ' ' + n(y2 - r * 0.55) + ') scale(' + n(r * 1.1 / 100) + ')"><path d="M36 20L10 50l26 30M64 20l26 30l-26 30M12 50h76" fill="none" stroke="' + C.encre + '" stroke-width="12" stroke-linecap="round" stroke-linejoin="round"/></g>', 'bout');
        return s;
      },
      bas: function () { return '<div class="commandes">' + O.boutonValider('Le ruban est bon') + '</div>'; },
      prise: function (S, id, p) { S.tire = { d: p.x - (S.g.x0 + (id === 'bout' ? S.l : S.dec) * S.g.U) }; return true; },
      glisse: function (S, p, id, d) { var v = (p.x - S.tire.d - S.g.x0) / S.g.U; if (id === 'bout') S.l = borne(Math.round(v), 4, 100); else { S.dec = borne(Math.round(v), 0, 100 - d.t); if (S.dec < 4) S.dec = 0; } },
      lache: function (S) { S.tire = null; sons.pose(); }, annule: function (S) { S.tire = null; },
      fleche: function (S, id, dx, dy, d) { if (id === 'bout') S.l = borne(S.l + dx, 4, 100); else S.dec = borne(S.dec + dx, 0, 100 - d.t); },
      action: function (S, a, v, d) { var r = M.juge(d, S); if (r.ok) { S.montre = true; O.gagne('Le ruban est aussi long que ' + M.SORTES[d.objet].un + '.'); } else { S.montre = true; S.dec = 0; O.oups(r.aide); } }
    };

    /* ───────── ★ three things to weigh two by two ───────── */
    G.trois = {
      init: function () { return { pl: [-1, -1], th: 0, om: 0, choix: null, drag: null, pesees: {} }; },
      masse: function (S, d, c) { return S.pl[c] < 0 ? 0 : M.CHOSES[d.objets[S.pl[c]]].m; },
      vue: function (S, w, h, d) {
        var g = O.geoBalance(w, h, 0), t, B, s, k = d.objets.length;
        g.L = Math.max(54, Math.min(w * 0.29, (h - 2 * g.m - Math.min(h * 0.24, 110) - 14) / 1.42)); g.cy = g.m + 0.44 * g.L; t = Math.max(44, Math.min(g.L * 0.6, h * 0.24));
        B = D.balance(g.cx, g.cy, g.L, S.th); S.g = { haut: h - g.m - t - 8, cx: g.cx };
        s = O.tapis(w, h, h - g.m - 4) + B.svg;
        d.objets.forEach(function (nom, i) {
          var c = S.pl.indexOf(i), x = w * (k === 2 ? (i ? 0.84 : 0.16) : [0.14, 0.5, 0.86][i]), y = h - g.m - 4;
          if (S.drag && S.drag.i === i) return;
          if (c >= 0) { x = (c ? B.d : B.g).x; y = (c ? B.d : B.g).y + g.L * 0.03; }
          s += Z('o' + i, M.CHOSES[nom].un + (c >= 0 ? ', sur la balance' : ', à poser'), x - t / 2, y - t, t, t, D.chose(nom, x, y, t));
        });
        if (S.drag) s += '<g class="vole">' + D.chose(d.objets[S.drag.i], S.drag.x, S.drag.y + t / 2, t) + '</g>';
        return s;
      },
      bas: function (S, d) {
        return '<div class="choix2 reponse"><span class="dis">' + (d.q === 'lourd' ? 'Le plus lourd' : 'Le plus léger') + '\u00a0:</span>' + d.objets.map(function (nom, i) { return '<button type="button" class="choix image" data-a="choix" data-v="' + i + '" aria-label="' + M.CHOSES[nom].un + '">' + D.svg(D.CHOSES[nom], '0 0 100 100') + '</button>'; }).join('') + '</div>';
      },
      mettre: function (S, i, c) {
        var avant = S.pl.indexOf(i);
        if (c === -2) { c = avant >= 0 ? -1 : S.pl.indexOf(-1); if (avant < 0 && c < 0) c = S.dernier === 0 ? 1 : 0; }
        if (avant >= 0) S.pl[avant] = -1;
        if (c >= 0) { S.pl[c] = i; S.dernier = c; }
        if (S.pl[0] >= 0 && S.pl[1] >= 0) S.pesees[Math.min(S.pl[0], S.pl[1]) + '-' + Math.max(S.pl[0], S.pl[1])] = 1;
        sons.pose();
      },
      tic: function (S, dt, d) { return O.ressort(S, 0.2 * Math.tanh((G.trois.masse(S, d, 1) - G.trois.masse(S, d, 0)) / 2.2), dt); },
      prise: function (S, id, p) { S.drag = { i: +id.slice(1), x: p.x, y: p.y }; return true; },
      glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
      annule: function (S) { S.drag = null; },
      lache: function (S, p) { var i = S.drag.i; S.drag = null; G.trois.mettre(S, i, p.y < S.g.haut ? (p.x < S.g.cx ? 0 : 1) : -1); },
      tape: function (S, id) { S.drag = null; G.trois.mettre(S, +id.slice(1), -2); },
      action: function (S, a, v, d) {
        if (a !== 'choix') return;
        if (!Object.keys(S.pesees).length) { O.oups('Pèse d’abord\u00a0: pose deux objets sur la balance.', true); return; }
        S.choix = +v; var r = M.juge(d, S);
        if (r.ok) O.gagne('Oui, c’est ' + M.CHOSES[d.objets[d.rep]].un + '\u00a0!'); else { S.pl = [S.choix, d.rep]; O.oups(r.aide); }      // the scales themselves show why
      }
    };

    /* ───────── pictures or words to put in the order of time ───────── */
    G.serie = {
      init: function () { return { places: [] }; },
      carte: function (c, a, v, quoi) {
        var nom = c.mot ? maj(c.mot) : 'Image ' + (c.i + 1);
        return '<button type="button" class="tuile' + (c.mot ? ' mot' : '') + '" data-a="' + a + '" data-v="' + v + '" aria-label="' + (quoi ? quoi + nom : nom) + '">' + (c.mot ? '<b>' + c.mot + '</b>' : D.suite(c.image, c.i, c.sur)) + '</button>';
      },
      html: function (S, d) {
        var k = d.cartes.length, i, s = '<div class="suite n' + k + (d.cartes[0].mot ? ' mots' : '') + '"><div class="places">';
        for (i = 0; i < k; i++) s += i < S.places.length ? G.serie.carte(d.cartes[S.places[i]], 'ote', i, 'Enlever\u00a0: ') : '<span class="vide' + (i === S.places.length ? ' ici' : '') + '">' + (i + 1) + '</span>';
        s += '</div><div class="reserve">';
        d.ordre.forEach(function (c) { s += S.places.indexOf(c) < 0 ? G.serie.carte(d.cartes[c], 'pose', c, '') : '<span class="trouee"></span>'; });
        return s + '</div></div>';
      },
      bas: function () { return '<div class="commandes">' + O.boutonValider('C’est rangé') + '</div>'; },
      action: function (S, a, v, d) {
        if (a === 'pose') { if (S.places.indexOf(+v) < 0) S.places.push(+v); sons.pose(); if (d.cartes[v].mot) O.dire(d.cartes[v].mot); return; }
        if (a === 'ote') { S.places.splice(+v, 1); sons.reprend(); return; }
        if (S.places.length < d.cartes.length) { O.oups('Place d’abord toutes les cartes.', true); return; }
        var r = M.juge(d, S);
        if (r.ok) O.gagne(d.cartes[0].mot ? d.cartes.map(function (c) { return c.mot; }).join(', ') + '.' : d.pourquoi[0]);
        else { S.places = S.places.slice(0, M.faute(d, S)); O.oups(r.aide); }      // what is right stays in place
      }
    };

    /* ───────── sticks end to end ───────── */
    G.barres = {
      init: function () { return { poses: [], drag: null }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), e = (w - 2 * m - 20) / (d.cible * 1.3), x0 = m + 10, hb = borne(h * 0.13, 32, 66), y = Math.max(m + 44, h * 0.24), s, x = x0, X = x0 + d.cible * e, bas = y + hb / 2 + 26, rang = 0, rx = x0, ou = [], dy;
        S.g = { limite: bas, e: e };
        s = '<path d="M' + n(x0) + ' ' + n(y + hb / 2 + 5) + 'H' + n(X) + '" stroke="' + C.bois3 + '" stroke-width="7" stroke-linecap="round"/><rect x="' + n(x0) + '" y="' + n(y - hb / 2) + '" width="' + n(X - x0) + '" height="' + n(hb) + '" fill="' + C.jaune + '" opacity=".25"/>';
        s += trait('M' + n(x0) + ' ' + n(y - hb / 2 - 20) + 'v10M' + n(x0) + ' ' + n(y - hb / 2 - 15) + 'H' + n(X) + 'M' + n(X) + ' ' + n(y - hb / 2 - 20) + 'V' + n(y + hb / 2 + 10), C.rouge, 3);
        s += '<rect x="' + n((x0 + X) / 2 - 42) + '" y="' + n(y - hb / 2 - 32) + '" width="84" height="26" rx="8" fill="#fffdf6"/>' + texte((x0 + X) / 2, y - hb / 2 - 12, d.cible === 100 ? '1' + NB + 'm' : M.q(d.cible, 'cm'), 21, C.rouge);
        function barre(i, a, b, ht, pose) {
          var L = d.pieces[i] * e, court = L < 44;
          return Z('b' + i, 'Baguette de ' + M.q(d.pieces[i], 'cm') + (pose ? ', posée' : ''), a, b - ht / 2, L, ht, '<rect x="' + n(a) + '" y="' + n(b - ht / 2) + '" width="' + n(L) + '" height="' + n(ht) + '" rx="5" fill="' + PASTEL[i % 6] + '" stroke="' + C.encre + '" stroke-width="2"/>' + texte(a + L / 2, b + 7, d.pieces[i], court ? Math.min(19, Math.max(12, L * 0.7)) : 21), 'bout');
        }
        S.poses.forEach(function (i) { if (!(S.drag && S.drag.i === i)) s += barre(i, x, y, hb, true); x += d.pieces[i] * e; });
        d.pieces.forEach(function (p, i) { var L = Math.max(44, p * e); if (rx + L > w - m && rx > x0) { rang++; rx = x0; } ou[i] = { x: rx, r: rang }; rx += L + 14; });
        dy = Math.min(hb + 18, (h - m - bas) / (rang + 1)); var h2 = Math.min(hb, dy - 8), libre = (h - m - bas - dy * (rang + 1)) / 2;
        s += '<rect x="' + n(m - 4) + '" y="' + n(bas + 4) + '" width="' + n(w - 2 * m + 8) + '" height="' + n(h - m - bas) + '" rx="12" fill="' + C.bois2 + '" opacity=".22"/>';
        d.pieces.forEach(function (p, i) { if (S.poses.indexOf(i) < 0 && !(S.drag && S.drag.i === i)) s += barre(i, ou[i].x, bas + 4 + Math.max(0, libre) + dy * (ou[i].r + 0.5), h2, false); });
        if (S.drag) s += '<g class="vole"><rect x="' + n(S.drag.x - d.pieces[S.drag.i] * e / 2) + '" y="' + n(S.drag.y - hb / 2) + '" width="' + n(d.pieces[S.drag.i] * e) + '" height="' + n(hb) + '" rx="5" fill="' + PASTEL[S.drag.i % 6] + '" stroke="' + C.encre + '" stroke-width="2"/></g>';
        return s;
      },
      met: function (S, i, d, oui) {
        var k = S.poses.indexOf(i), s, r; if (oui == null) oui = k < 0;
        if (!oui) { if (k >= 0) { S.poses.splice(k, 1); sons.reprend(); } return; }
        if (k < 0) S.poses.push(i); sons.pose();
        s = S.poses.reduce(function (t, j) { return t + d.pieces[j]; }, 0); r = M.juge(d, S);
        if (r.ok) O.gagne(S.poses.map(function (j) { return d.pieces[j]; }).join(' + ') + ' = ' + d.cible + (d.cible === 100 ? '\u00a0: cela fait 1' + NB + 'm.' : '\u00a0: cela fait ' + M.q(d.cible, 'cm') + '.'));
        else if (s >= d.cible) O.oups(r.aide);
      },
      prise: function (S, id, p) { S.drag = { i: +id.slice(1), x: p.x, y: p.y }; return true; },
      glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
      annule: function (S) { S.drag = null; },
      lache: function (S, p, id, d) { var i = S.drag.i; S.drag = null; G.barres.met(S, i, d, p.y < S.g.limite + 10); },
      tape: function (S, id, d) { S.drag = null; G.barres.met(S, +id.slice(1), d); }
    };

    /* ───────── each card in the crate of its unit ───────── */
    G.trier = {
      init: function () { return { mis: [] }; },
      html: function (S, d) {
        var c = d.cartes[S.mis.length];
        return '<div class="tri n' + d.caisses.length + '"><div class="attente">' + (c ? '<div class="carte3">' + D.p(c.p) + '<span>' + maj(c.quoi) + '</span></div>' : '') + '<span class="encore">' + Math.min(S.mis.length + 1, d.cartes.length) + ' / ' + d.cartes.length + '</span></div><div class="caisses">' +
          d.caisses.map(function (u) {
            return '<button type="button" class="caisse" data-a="caisse" data-v="' + u + '" aria-label="' + maj(M.UNITES[u]) + '"><span class="dedans">' + S.mis.map(function (x, i) { return x === u ? D.p(d.cartes[i].p) : ''; }).join('') + '</span><b>' + u + '</b><span class="nom">' + M.UNITES[u] + '</span></button>';
          }).join('') + '</div></div>';
      },
      action: function (S, a, v, d, b) {
        if (a !== 'caisse' || S.mis.length >= d.cartes.length) return;
        var c = d.cartes[S.mis.length];
        if (v !== c.u) { O.oups(M.aideTri(d, c, v)); O.secoue(b); return; }
        S.mis.push(v); sons.pose();
        if (M.juge(d, S).ok) O.gagne('Chaque chose est dans sa caisse.'); else O.ecrire(c.vrai + '.', 'suite');
      }
    };

    /* ───────── how many glasses in the jug ───────── */
    G.pichet = {
      init: function (d) { return { v: 0, vu: d.depart / d.n, choix: null }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), sol = h - m - 8, hp = Math.min(h - 2 * m - 30, 420) * (0.55 + 0.045 * d.n), lp = Math.min(w * 0.3, hp * 0.62), xp = m + lp / 2 + w * 0.05, x1 = xp + lp / 2 + Math.max(18, w * 0.04), larg = w - m - x1, hv, s, i, r = borne(h * 0.13, 30, 62);
        s = O.tapis(w, h, sol - 4) + D.bocal(xp, sol, lp, hp, S.vu * 0.92, {});
        s += trait('M' + n(xp + lp / 2) + ' ' + n(sol - hp * 0.8) + 'q' + n(lp * 0.26) + ' 0 ' + n(lp * 0.26) + ' ' + n(hp * 0.22) + 't' + n(-lp * 0.26) + ' ' + n(hp * 0.22), C.acier2, Math.max(5, lp * 0.05));
        var par = Math.min(5, Math.max(3, Math.floor(larg / 46))), lv = Math.min(larg / par, 74); hv = Math.min(lv * 1.05, (h - 2 * m - 2 * r - 40) / 2);
        for (i = 0; i < d.depart + S.v; i++) s += G.pichet.verre(x1 + lp * 0.12 + lv * (i % par + 0.5) * 0.94, sol - Math.floor(i / par) * (hv + 6), lv * 0.72, hv * 0.9, false);
        var cx = x1 + larg / 2, cy = m + r + 4;
        s += Z('verse', 'Verser un verre d’eau', cx - r * 1.7, cy - r, r * 3.4, r * 2, '<rect x="' + n(cx - r * 1.7) + '" y="' + n(cy - r) + '" width="' + n(r * 3.4) + '" height="' + n(r * 2) + '" rx="16" fill="#fff" stroke="' + C.encre + '" stroke-width="2.500"/>' + G.pichet.verre(cx + r * 0.75, cy + r * 0.72, r * 1.1, r * 1.4, true) + trait('M' + n(cx - r * 0.1) + ' ' + n(cy) + 'H' + n(cx - r * 1.2) + 'm' + n(r * 0.4) + ' ' + n(-r * 0.4) + 'l' + n(-r * 0.4) + ' ' + n(r * 0.4) + 'l' + n(r * 0.4) + ' ' + n(r * 0.4), C.bleu, 5), 'tas');
        return s;
      },
      verre: function (x, y, l, h, plein) {
        var a = l / 2, b = l * 0.36, k = plein ? 0.2 : 0.92;
        return '<path d="M' + n(x - a + (a - b) * k) + ' ' + n(y - h * (1 - k)) + 'L' + n(x - b) + ' ' + n(y) + 'H' + n(x + b) + 'L' + n(x + a - (a - b) * k) + ' ' + n(y - h * (1 - k)) + 'z" fill="' + C.eau + '"/><path d="M' + n(x - a) + ' ' + n(y - h) + 'L' + n(x - b) + ' ' + n(y) + 'H' + n(x + b) + 'L' + n(x + a) + ' ' + n(y - h) + '" fill="#fff" fill-opacity=".25" stroke="#6f93a8" stroke-width="2.500" stroke-linejoin="round" stroke-linecap="round"/>';
      },
      bas: function (S, d) { var s = '<div class="nombres">', i; for (i = 1; i <= d.max; i++) s += '<button type="button" class="touche" data-a="choix" data-v="' + i + '">' + i + '</button>'; return s + '</div>'; },
      tic: function (S, dt, d) { var c = (S.v + d.depart) / d.n, e = c - S.vu; if (Math.abs(e) < 0.002) { var b = S.vu !== c; S.vu = c; return b; } S.vu = O.calme() ? c : S.vu + e * Math.min(1, dt * 7); return true; },
      tape: function (S, id, d) {
        if (S.v + d.depart >= d.n) { O.oups('Le pichet est plein. Combien de verres en tout\u00a0?', true); return; }
        S.v++; sons.verse();
        if (S.v + d.depart === d.n) { var t = 'Le pichet est plein\u00a0! Combien de verres en tout\u00a0?'; O.ecrire(t); O.dire(t); }
      },
      action: function (S, a, v, d) { S.choix = +v; var r = M.juge(d, S); if (r.ok) O.gagne('Le pichet contient ' + d.n + ' verres.'); else O.oups(r.aide); }
    };

    /* ───────── the thermometer ───────── */
    G.thermo = {
      init: function (d) { return { t: d.mode === 'lire' ? d.v : d.v > 20 ? 10 : 30, clav: d.champs ? O.clavInit(d) : null, tire: null }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), r = borne(h * 0.065, 15, 30), y1 = h - m - 2 * r - 4, y0 = m + 16, H = y1 - y0, x = w * 0.5, l = r * 0.95, s = '', i, k = H / (d.max - d.min), y = y1 - (S.t - d.min) * k, f = borne(h * 0.05, 14, 26), ic = Math.min(w * 0.26, h * 0.42, 190);
        S.g = { y1: y1, k: k };
        s += '<g transform="translate(' + n(w * 0.2 - ic / 2) + ' ' + n(h * 0.5 - ic / 2) + ') scale(' + n(ic / 100) + ')">' + D.METEO[d.mode === 'lire' ? d.scene : S.t < 8 ? 'neige' : S.t < 20 ? 'nuage' : 'soleil'] + '</g>';
        s += '<path d="M' + n(x - l / 2) + ' ' + n(y1 + 4) + 'V' + n(y0 - 6) + 'a' + n(l / 2) + ' ' + n(l / 2) + ' 0 0 1 ' + n(l) + ' 0V' + n(y1 + 4) + 'a' + n(r) + ' ' + n(r) + ' 0 1 1 ' + n(-l) + ' 0z" fill="#fff" stroke="' + C.encre + '" stroke-width="3"/><circle cx="' + n(x) + '" cy="' + n(y1 + r * 0.9) + '" r="' + n(r * 0.72) + '" fill="' + C.rouge + '"/><path d="M' + n(x) + ' ' + n(y1 + r * 0.6) + 'V' + n(y) + '" stroke="' + C.rouge + '" stroke-width="' + n(l * 0.5) + '"/>';
        for (i = d.min; i <= d.max; i += d.pas) { var yy = y1 - (i - d.min) * k, g = i % 10 === 0; s += '<path d="M' + n(x + l / 2 + 5) + ' ' + n(yy) + 'h' + (g ? 24 : 12) + '" stroke="' + C.encre + '" stroke-width="' + (g ? 3 : 1.8) + '"/>'; if (g) s += texte(x + l / 2 + 36, yy + f * 0.35, i, f, C.encre, 'start'); }
        s += texte(x + l / 2 + 36 + f * 2, y0 + f * 0.35, '°C', f, C.bois3, 'start');
        if (d.mode === 'regler') s += Z('bout', 'Le trait rouge\u00a0: flèches pour monter ou descendre', x - l / 2 - 62, y - 23, 58, 46, '<path d="M' + n(x - l / 2 - 4) + ' ' + n(y) + 'l-16-16h-36q-6 0-6 6v20q0 6 6 6h36z" fill="' + C.jaune + '" stroke="' + C.encre + '" stroke-width="2.500" stroke-linejoin="round"/>' + trait('M' + n(x - l / 2 - 40) + ' ' + n(y - 4) + 'l6-7l6 7M' + n(x - l / 2 - 40) + ' ' + n(y + 4) + 'l6 7l6-7', C.encre, 3), 'bout');
        else s += '<path d="M' + n(x - l / 2 - 6) + ' ' + n(y) + 'h-34" stroke="' + C.rouge + '" stroke-width="3" stroke-dasharray="6 5"/>';
        return s;
      },
      bas: function (S, d) { return S.clav ? O.clavHtml(S, d) : pasApas('Un petit trait de moins', 'Un petit trait de plus', 'C’est réglé'); },
      prise: function (S, id, p) { S.tire = p.y - (S.g.y1 - S.t * S.g.k); return true; },
      glisse: function (S, p, id, d) { S.t = borne(Math.round((S.g.y1 - (p.y - S.tire)) / S.g.k / d.pas) * d.pas, d.min, d.max); },
      lache: function (S) { S.tire = null; }, annule: function (S) { S.tire = null; },
      fleche: function (S, id, dx, dy, d) { S.t = borne(S.t + (dx || -dy) * d.pas, d.min, d.max); },
      action: function (S, a, v, d) {
        if (a === 'moins' || a === 'plus') { S.t = borne(S.t + (a === 'plus' ? d.pas : -d.pas), d.min, d.max); sons.tic(); return; }
        var mot = function () { return 'Il fait ' + M.q(d.v, 'degrés') + (d.v < 8 ? '\u00a0: mets ton manteau\u00a0!' : d.v > 29 ? '\u00a0: bois de l’eau\u00a0!' : '.'); };
        if (S.clav) { clavier(S, d, a, v, mot); return; }
        var r = M.juge(d, S); if (r.ok) O.gagne(mot()); else O.oups(r.aide);
      }
    };

    /* ───────── unroll the sides of a shape on a line ───────── */
    G.tour = {
      init: function (d) { return { faits: [], clav: O.clavInit(d) }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), xs = d.pts.map(function (p) { return p[0]; }), ys = d.pts.map(function (p) { return p[1]; }), L = Math.max.apply(null, xs), H = Math.max.apply(null, ys), yl = h - m - 20, e = Math.min((w - 2 * m - 130) / L, (yl - 2 * m - 96) / H), x0 = (w - L * e) / 2, y0 = m + 26 + Math.max(0, (yl - 2 * m - 96 - H * e) / 2), tot = d.champs[0].v, el = (w - 2 * m - 12) / tot, s, x = m + 6, cx = L / 2, cy = H / 2;
        s = '<path d="M' + d.pts.map(function (p) { return n(x0 + p[0] * e) + ' ' + n(y0 + p[1] * e); }).join('L') + 'z" fill="#f3d3a2" stroke="none"/>';
        s += '<path d="M' + n(x) + ' ' + n(yl) + 'H' + n(w - m - 6) + '" stroke="' + C.bois3 + '" stroke-width="3" stroke-dasharray="3 7"/>';
        d.cotes.forEach(function (c, i) { var a = d.pts[i], b = d.pts[(i + 1) % d.pts.length], f = S.faits.indexOf(i) >= 0; s += trait('M' + n(x0 + a[0] * e) + ' ' + n(y0 + a[1] * e) + 'L' + n(x0 + b[0] * e) + ' ' + n(y0 + b[1] * e), f ? COUL[i % COUL.length] : C.bois3, f ? 8 : 5); });
        // the number of each side stands outside the shape, or inside when two numbers would touch
        var pris = [];
        d.cotes.forEach(function (c, i) {
          var a = d.pts[i], b = d.pts[(i + 1) % d.pts.length], nx = b[1] - a[1], ny = a[0] - b[0], k = Math.hypot(nx, ny), x1 = x0 + (a[0] + b[0]) / 2 * e, y1 = y0 + (a[1] + b[1]) / 2 * e, f = S.faits.indexOf(i) >= 0, px, py;
          [26, -32, 42, -48, 26].some(function (q, j) {      // the points turn clockwise: the normal (nx, ny) looks outside
            px = borne(x1 + nx / k * q, 31, w - 31); py = borne(y1 + ny / k * (q > 0 ? q - 2 : q + 4), 24, yl - 48);
            return j > 3 || !pris.some(function (p) { return Math.abs(p[0] - px) < 58 && Math.abs(p[1] - py) < 46; });
          });
          pris.push([px, py]);
          s += Z('c' + i, 'Côté de ' + M.q(c, 'cm') + (f ? ', déroulé' : ''), px - 29, py - 23, 58, 46, '<rect x="' + n(px - 29) + '" y="' + n(py - 17) + '" width="58" height="34" rx="10" fill="' + (f ? '#fffdf6' : '#fff') + '" stroke="' + (f ? COUL[i % COUL.length] : C.encre) + '" stroke-width="2.500"/>' + texte(px, py + 7, M.q(c, 'cm'), 19, f ? C.bois3 : C.encre), 'bout');
        });
        S.faits.forEach(function (i) { var l = d.cotes[i] * el; s += trait('M' + n(x + 2) + ' ' + n(yl) + 'h' + n(l - 4), COUL[i % COUL.length], 10) + '<path d="M' + n(x) + ' ' + n(yl - 10) + 'v20M' + n(x + l) + ' ' + n(yl - 10) + 'v20" stroke="' + C.encre + '" stroke-width="2"/>' + texte(x + l / 2, yl - 14, d.cotes[i], 18); x += l; });
        return s;
      },
      bas: function (S, d) { return O.clavHtml(S, d); },
      tape: function (S, id) { var i = +id.slice(1), k = S.faits.indexOf(i); if (k >= 0) { S.faits.splice(k, 1); sons.reprend(); } else { S.faits.push(i); sons.roule(); } },
      action: function (S, a, v, d) { clavier(S, d, a, v, function () { return d.cotes.join(' + ') + ' = ' + M.q(d.champs[0].v, 'cm') + '.'; }); }
    };

    /* ───────── jumps along the time line ───────── */
    function saut(x) { return x === 60 ? '1' + NB + 'h' : M.q(x, 'min'); }
    function heure(t) { return Math.floor(t / 60) + NB + 'h' + (t % 60 ? NB + ('0' + t % 60).slice(-2) : ''); }
    function cadran(t) { return M.EN ? Math.floor(t / 60) + ':' + ('0' + t % 60).slice(-2) : heure(t); }      // the same time as drawn on the line; in the sentences the dictionary turns it round
    G.bonds = {
      init: function (d) { return { t: d.debut, faits: [], phase: 0, clav: O.clavInit(d) }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h) + 22, a = Math.floor(d.debut / 60) * 60, b = Math.ceil(d.fin / 60) * 60, k = (w - 2 * m) / (b - a), y = h * 0.66, s, i, X = function (t) { return m + (t - a) * k; }, t = d.debut, f = borne(h * 0.05, 15, 23), fin = k * 5 >= 7;
        s = '<path d="M' + n(m - 12) + ' ' + n(y) + 'H' + n(w - m + 12) + '" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/><path d="';
        for (i = a; i <= b; i += 5) if (i % 10 === 0 || fin) s += 'M' + n(X(i)) + ' ' + n(y) + 'v' + (i % 60 === 0 ? 20 : i % 30 === 0 ? 15 : i % 10 === 0 ? 11 : 6);
        s += '" stroke="' + C.encre + '" stroke-width="2"/>';
        for (i = a; i <= b; i += 60) s += texte(X(i), y + 22 + f, cadran(i), f);
        function drapeau(t, c, cote) { var x = X(t), ly = y - Math.min(h * 0.46, 190), lw = 92, dx = borne(x - lw / 2, 4, w - lw - 4); return trait('M' + n(x) + ' ' + n(y) + 'V' + n(ly + 30), c, 3, 'stroke-dasharray="6 6"') + '<rect x="' + n(dx) + '" y="' + n(ly + (cote ? 0 : 36)) + '" width="' + lw + '" height="30" rx="9" fill="' + c + '"/>' + texte(dx + lw / 2, ly + (cote ? 21 : 57), cadran(t), 20, '#fff'); }
        s += drapeau(d.debut, C.bleu, 0) + drapeau(d.fin, C.rouge, 1);
        S.faits.forEach(function (x, j) { var p = X(t), q = X(t + x), hh = Math.min(h * 0.24, 22 + (q - p) * 0.35), c = COUL[(j + 1) % COUL.length]; s += trait('M' + n(p) + ' ' + n(y - 4) + 'Q' + n((p + q) / 2) + ' ' + n(y - 2 * hh) + ' ' + n(q) + ' ' + n(y - 4), c, 4) + ((q - p) > 24 ? texte((p + q) / 2, y - hh - 8, x === 60 ? '1' + NB + 'h' : x, Math.min(18, f)) : ''); t += x; });
        s += '<circle cx="' + n(X(S.t)) + '" cy="' + n(y) + '" r="10" fill="' + C.jaune + '" stroke="' + C.encre + '" stroke-width="3"/>';
        return s;
      },
      bas: function (S, d) {
        if (S.phase) return O.clavHtml(S, d);
        return '<div class="choix3 bonds">' + d.sauts.map(function (x) { return '<button type="button" class="choix" data-a="saut" data-v="' + x + '">+ ' + saut(x) + '</button>'; }).join('') + '<button type="button" class="choix gris" data-a="retire" aria-label="Enlever le dernier bond"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6L4 11l5 5M4.500 11H15a5 5 0 0 1 0 10h-3" fill="none" stroke="currentColor" stroke-width="2.600" stroke-linecap="round" stroke-linejoin="round"/></svg></button></div>';
      },
      action: function (S, a, v, d) {
        if (a === 'saut') {
          if (S.t + +v > d.fin) { O.oups('Ce bond est trop long\u00a0: il dépasse ' + heure(d.fin) + '. Prends un bond plus court.'); return; }
          S.t += +v; S.faits.push(+v); sons.plop();
          if (S.t === d.fin) { var t = 'Tu y es\u00a0! Combien de temps as-tu sauté en tout\u00a0?'; S.phase = 1; O.majBas(); O.ecrire(t); O.dire(t); }
          return;
        }
        if (a === 'retire') { if (S.faits.length) { S.t -= S.faits.pop(); sons.reprend(); } return; }
        clavier(S, d, a, v, function () { return 'De ' + heure(d.debut) + ' à ' + heure(d.fin) + ', il y a ' + d.champs.map(function (c) { return M.q(c.v, c.u); }).join(NB) + '.'; });
      }
    };

    /* ───────── lay the tiles ───────── */
    G.carreler = {
      init: function (d) { return { faits: [], clav: O.clavInit(d), mode: 0 }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), c = Math.min((w - 2 * m) / d.L, (h - 2 * m) / d.H, 104), x0 = (w - c * d.L) / 2, y0 = (h - c * d.H) / 2, s = '', tous = d.cases.concat(d.moities);
        S.g = { x0: x0, y0: y0, c: c };
        tous.forEach(function (p, i) {
          var x = x0 + p[0] * c, y = y0 + p[1] * c, f = S.faits.indexOf(i) >= 0, a = [x, y], b = [x + c, y], e = [x + c, y + c], g = [x, y + c], t = { bd: [b, e, g], bg: [a, e, g], hd: [a, b, e], hg: [a, b, g] }[p[2]] || [a, b, e, g];
          s += Z('k' + i, (p[2] ? 'Demi-case ' : 'Case ') + (i + 1) + (f ? ', carrelée' : ', vide'), x, y, c, c, '<path d="M' + t.map(function (q) { return n(q[0]) + ' ' + n(q[1]); }).join('L') + 'z" fill="' + (f ? ((p[0] + p[1]) % 2 ? '#9fd3ec' : '#bfe3f5') : '#fffdf6') + '" stroke="' + (f ? '#2c6f92' : C.bois2) + '" stroke-width="' + (f ? 2.5 : 2) + '"' + (f ? '' : ' stroke-dasharray="6 6"') + ' stroke-linejoin="round"/>' + (f && !p[2] ? '<path d="M' + n(x + c * 0.14) + ' ' + n(y + c * 0.3) + 'V' + n(y + c * 0.14) + 'H' + n(x + c * 0.3) + '" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>' : ''), 'case');
        });
        return s;
      },
      bas: function (S, d) { return O.clavHtml(S, d); },
      pose: function (S, i, oui) { var k = S.faits.indexOf(i); if (oui && k < 0) { S.faits.push(i); sons.pose(); } else if (!oui && k >= 0) { S.faits.splice(k, 1); sons.reprend(); } },
      prise: function (S, id) { S.mode = S.faits.indexOf(+id.slice(1)) < 0; S.de = +id.slice(1); return true; },
      glisse: function (S, p, id, d) { var g = S.g, x = Math.floor((p.x - g.x0) / g.c), y = Math.floor((p.y - g.y0) / g.c), i = d.cases.concat(d.moities).findIndex(function (q) { return q[0] === x && q[1] === y; }); G.carreler.pose(S, S.de, S.mode); if (i >= 0) G.carreler.pose(S, i, S.mode); },
      lache: function () { }, annule: function () { },
      tape: function (S, id) { var i = +id.slice(1); G.carreler.pose(S, i, S.faits.indexOf(i) < 0); },
      action: function (S, a, v, d) { clavier(S, d, a, v, function () { return 'L’aire mesure ' + M.q(d.champs[0].v, 'cm²') + (d.moities.length ? '\u00a0: ' + d.cases.length + ' entiers et ' + d.moities.length + ' moitiés.' : '.'); }); }
    };

    /* ───────── pull the corner of a rectangle ───────── */
    G.cadre = {
      init: function () { return { a: 1, b: 1, tire: false }; },
      vue: function (S, w, h, d) {
        var m = marge(w, h), c = Math.min((w - 2 * m - 44) / d.L, (h - 2 * m - 40) / d.H), x0 = (w - c * d.L) / 2 + 12, y0 = (h - c * d.H) / 2 + 12, s = '<path d="', i, X = x0 + S.a * c, Y = y0 + S.b * c, M2 = d.modele;
        S.g = { x0: x0, y0: y0, c: c };
        for (i = 0; i <= d.L; i++) s += 'M' + n(x0 + i * c) + ' ' + n(y0) + 'v' + n(d.H * c);
        for (i = 0; i <= d.H; i++) s += 'M' + n(x0) + ' ' + n(y0 + i * c) + 'h' + n(d.L * c);
        s += '" stroke="' + C.bleu + '" stroke-width="1.500" opacity=".35" fill="none"/>';
        if (M2) s += '<rect x="' + n(x0) + '" y="' + n(y0) + '" width="' + n(M2[0] * c) + '" height="' + n(M2[1] * c) + '" fill="' + C.bleu + '" fill-opacity=".3" stroke="' + C.bleu + '" stroke-width="4"/>';
        s += '<rect x="' + n(x0) + '" y="' + n(y0) + '" width="' + n(S.a * c) + '" height="' + n(S.b * c) + '" fill="' + C.jaune + '" fill-opacity=".45" stroke="' + C.encre + '" stroke-width="4" stroke-linejoin="round"/>';
        s += texte(x0 + S.a * c / 2, y0 - 8, M.q(S.a, 'cm'), 19) + texte(x0 - 7, y0 + S.b * c / 2 + 6, S.b, 19, C.encre, 'end');
        return s + Z('coin', 'Le coin du rectangle\u00a0: flèches pour l’agrandir ou le réduire', X - 24, Y - 24, 48, 48, '<circle cx="' + n(X) + '" cy="' + n(Y) + '" r="17" fill="' + C.rouge + '" stroke="#fff" stroke-width="4"/>' + trait('M' + n(X - 6) + ' ' + n(Y - 6) + 'l12 12m-12-5v-7h7M' + n(X + 6) + ' ' + n(Y - 1) + 'v7h-7', '#fff', 3), 'bout');
      },
      bas: function () { return '<div class="commandes">' + O.boutonValider('Le rectangle est bon') + '</div>'; },
      prise: function () { return true; },
      glisse: function (S, p, id, d) { var a = borne(Math.round((p.x - S.g.x0) / S.g.c), 1, d.L), b = borne(Math.round((p.y - S.g.y0) / S.g.c), 1, d.H); if (a !== S.a || b !== S.b) sons.tic(); S.a = a; S.b = b; },
      lache: function () { sons.pose(); }, annule: function () { },
      fleche: function (S, id, dx, dy, d) { S.a = borne(S.a + dx, 1, d.L); S.b = borne(S.b + dy, 1, d.H); },
      action: function (S, a, v, d) {
        var r = M.juge(d, S), t = []; if (!r.ok) { O.oups(r.aide); return; }
        if (d.per) t.push('Le tour mesure ' + S.a + ' + ' + S.b + ' + ' + S.a + ' + ' + S.b + ' = ' + M.q(d.per, 'cm') + '.');
        if (d.aire) t.push('L’aire mesure ' + S.a + ' × ' + S.b + ' = ' + M.q(d.aire, 'cm²') + '.');
        O.gagne(t.join(' '));
      }
    };

    /* ───────── turn the arm of the protractor ───────── */
    G.ouvrir = {
      init: function (d) { return { a: d.a === 45 || d.a === 30 ? 120 : d.a > 90 ? 30 : 150 }; },
      vue: function (S, w, h) {
        var m = marge(w, h), R = Math.min(w / 2 - m - 16, h - 2 * m - 46), cx = w / 2, cy = h - m - 22 - Math.max(0, (h - 2 * m - 46 - R) / 2), s, i, t = '', f = borne(R * 0.085, 11, 20), P = function (r, a) { return [cx + r * Math.cos(a * Math.PI / 180), cy - r * Math.sin(a * Math.PI / 180)]; }, p, q, r0 = R * 0.3;
        S.g = { cx: cx, cy: cy };
        s = '<path d="M' + n(cx - R) + ' ' + n(cy) + 'A' + n(R) + ' ' + n(R) + ' 0 0 1 ' + n(cx + R) + ' ' + n(cy) + 'z" fill="#e6f3fb" stroke="' + C.acier2 + '" stroke-width="3"/>';
        for (i = 0; i <= 180; i += 5) { p = P(R, i); q = P(R - (i % 10 ? 8 : 15), i); t += 'M' + n(p[0]) + ' ' + n(p[1]) + 'L' + n(q[0]) + ' ' + n(q[1]); }
        s += trait(t, C.encre, 2);
        for (i = 0; i <= 180; i += 10) { p = P(R - 17 - f, i); s += texte(p[0], p[1] + (i % 180 ? f * 0.35 : -3), i, f); }
        p = P(r0, S.a); s += '<path d="M' + n(cx) + ' ' + n(cy) + 'H' + n(cx + r0) + 'A' + n(r0) + ' ' + n(r0) + ' 0 0 0 ' + n(p[0]) + ' ' + n(p[1]) + 'z" fill="' + C.jaune + '" opacity=".8"/>';
        s += trait('M' + n(cx) + ' ' + n(cy) + 'H' + n(cx + R + 10), C.encre, 5); q = P(R + 2, S.a); s += trait('M' + n(cx) + ' ' + n(cy) + 'L' + n(q[0]) + ' ' + n(q[1]), C.rouge, 5) + '<circle cx="' + n(cx) + '" cy="' + n(cy) + '" r="8" fill="' + C.encre + '"/>';
        p = P(R * 0.56, S.a);
        return s + Z('bras', 'Le bras rouge\u00a0: flèches pour ouvrir ou fermer l’angle', p[0] - 24, p[1] - 24, 48, 48, '<circle cx="' + n(p[0]) + '" cy="' + n(p[1]) + '" r="19" fill="' + C.rouge + '" stroke="#fff" stroke-width="4"/>' + '<g transform="rotate(' + n(-S.a) + ' ' + n(p[0]) + ' ' + n(p[1]) + ')">' + trait('M' + n(p[0]) + ' ' + n(p[1] - 9) + 'v18m-5-5l5 6l5-6m-10-8l5-6l5 6', '#fff', 3) + '</g>', 'bout');
      },
      bas: function () { return pasApas('Fermer un peu', 'Ouvrir un peu', 'L’angle est bon'); },
      prise: function () { return true; },
      glisse: function (S, p) { var x = Math.atan2(S.g.cy - p.y, p.x - S.g.cx) * 180 / Math.PI; if (x < 0) x = p.x < S.g.cx ? 180 : 0; x = borne(Math.round(x / 5) * 5, 0, 180); if (x !== S.a) sons.tic(); S.a = x; },
      lache: function () { sons.pose(); }, annule: function () { },
      fleche: function (S, id, dx, dy) { S.a = borne(S.a + (dy ? -dy : -dx) * 5, 0, 180); },
      action: function (S, a, v, d) {
        if (a === 'moins' || a === 'plus') { S.a = borne(S.a + (a === 'plus' ? 5 : -5), 0, 180); sons.tic(); return; }
        var r = M.juge(d, S); if (r.ok) O.gagne((d.calcul ? d.calcul + '. ' : '') + 'Ton angle mesure ' + M.q(d.a, 'degrés') + '.'); else O.oups(r.aide);
      }
    };
    return G;
  };
})();
