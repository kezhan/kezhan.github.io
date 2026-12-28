// L'aéroport des petits pilotes : les scènes. Une petite « machine » par sorte de défi (trier, ranger, souffler, lâcher,
// piloter la montgolfière, rouler sur la grille, expériences, soufflerie, forces, lancer, parachutes, tableau, vent).
// Chaque machine dessine sa scène en SVG à la taille exacte de l'écran (une unité = un pixel) et répond aux gestes :
//   vue(S, w, h, d)  le dessin          bas(S, d)       les boutons du bas (HTML)
//   tape(S, id, d)   un toucher         prise / glisse / lache : on fait glisser
//   action(S, a, v, d) un bouton du bas  tic(S, dt, d)   le temps qui passe (S.tenu : le bouton gardé appuyé)
(function (racine) {
  'use strict';
  racine.Aero.SCENES = function (o) {
    var A = racine.Aero, D = racine.Dessins, C = D.C, T = {};
    var gagne = o.gagne, oups = o.oups, ecrire = o.ecrire, dire = o.dire, sons = o.sons, majBas = o.majBas;

    /* ───────── outils de dessin ───────── */
    function n(x) { return Math.round(x * 10) / 10; }
    function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
    function esc(s) { return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
    function im(nom, x, y, t, p) {
      p = p || {};
      return '<g transform="translate(' + n(x) + ' ' + n(y) + ')' + (p.rot ? ' rotate(' + n(p.rot) + ')' : '') + ' scale(' + (Math.round(t * 10) / 1000) * (p.miroir ? -1 : 1) + ' ' + Math.round(t * 10) / 1000 + ') translate(-50 -50)"' +
        (p.coul ? ' style="color:' + p.coul + '"' : '') + (p.cls ? ' class="' + p.cls + '"' : '') + (p.op != null ? ' opacity="' + p.op + '"' : '') + '>' + (D.o[nom] || D.picto[nom] || '') + '</g>';
    }
    function tx(x, y, s, t, coul, ancre, halo) {
      return '<text x="' + n(x) + '" y="' + n(y) + '" font-size="' + n(Math.max(12, t)) + '" text-anchor="' + (ancre || 'middle') + '" fill="' + (coul || C.encre) + '" font-weight="800"' + (halo ? ' stroke="' + halo + '" stroke-width="4" paint-order="stroke" stroke-linejoin="round"' : '') + '>' + esc(s) + '</text>';
    }
    // une zone que l'on peut toucher ou atteindre au clavier : jamais moins de 44 pixels
    function Z(id, nom, x, y, w, h, dedans, cls) {
      var ax = Math.max(0, (44 - w) / 2), ay = Math.max(0, (44 - h) / 2);
      return '<g data-id="' + id + '" tabindex="0" role="button" aria-label="' + esc(nom) + '" class="prise ' + (cls || '') + '"><rect class="zone" x="' + n(x - ax) + '" y="' + n(y - ay) + '" width="' + n(w + 2 * ax) + '" height="' + n(h + 2 * ay) + '" rx="14"/>' + dedans + '</g>';
    }
    function Zc(id, nom, cx, cy, w, h, dedans, cls) { return Z(id, nom, cx - w / 2, cy - h / 2, w, h, dedans, cls); }
    // la campagne au bout de la piste : deux rangs de collines dans la brume, puis l'herbe, tondue en bandes
    function sol(w, h, y, coul, coul2) {
      var i, m = Math.min(46, y * 0.16), s = '<path d="M0 ' + n(y) + 'V' + n(y - m) + 'Q' + n(w * 0.16) + ' ' + n(y - m * 1.9) + ' ' + n(w * 0.36) + ' ' + n(y - m * 0.9) + 'T' + n(w * 0.7) + ' ' + n(y - m) + 'T' + n(w) + ' ' + n(y - m * 1.2) + 'V' + n(y) + 'z" fill="#a9cfe0"/>' +
        '<path d="M0 ' + n(y) + 'V' + n(y - m * 0.4) + 'Q' + n(w * 0.24) + ' ' + n(y - m) + ' ' + n(w * 0.5) + ' ' + n(y - m * 0.36) + 'T' + n(w) + ' ' + n(y - m * 0.5) + 'V' + n(y) + 'z" fill="#9ccfa2"/>' + '<rect x="0" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h - y + 2) + '" fill="' + (coul || C.herbe) + '"/>';
      for (i = -3; i < 4; i += 2) s += '<path d="M' + n(w * (0.5 + i * 0.12)) + ' ' + n(y) + 'h' + n(w * 0.12) + 'L' + n(w * (0.5 + (i + 1) * 0.2)) + ' ' + n(h) + 'h-' + n(w * 0.2) + 'z" fill="#fff" opacity=".12"/>';
      return s + '<path d="M0 ' + n(y) + 'H' + n(w) + '" stroke="' + (coul2 || C.herbe2) + '" stroke-width="4"/>';
    }
    function nuages(w, h, dx) {
      var t = Math.min(w, h) * 0.2, s = '';
      [[0.14, 0.16, 1], [0.58, 0.1, 0.7], [0.86, 0.3, 0.85]].forEach(function (k) { var x = ((k[0] * w + (dx || 0) * k[2]) % (w + t) + w + t) % (w + t) - t / 2; s += '<g transform="translate(' + n(x) + ' ' + n(k[1] * h) + ') scale(' + n(t * k[2] / 100) + ') translate(-50 -50)" opacity=".8"><path d="M24 78c-12 0-20-8-20-18c0-9 7-16 16-17c2-14 14-23 28-23c13 0 23 7 27 18c11 0 21 8 21 20c0 11-9 20-21 20z" fill="#fff"/></g>'; });
      return s;
    }
    function fl(x1, y1, x2, y2, coul, ep) { return D.fleche(x1, y1, x2, y2, coul, ep); }
    function marge(w, h) { return Math.max(8, Math.min(w, h) * 0.03); }
    function dans(r, p, plus) { plus = plus || 0; return p.x >= r.x - plus && p.x <= r.x + r.w + plus && p.y >= r.y - plus && p.y <= r.y + r.h + plus; }
    function bouton(a, v, nom, dedans, cls) { return '<button type="button" class="' + (cls || 'rond') + '" data-a="' + a + '"' + (v != null ? ' data-v="' + v + '"' : '') + ' aria-label="' + esc(nom) + '">' + dedans + '</button>'; }
    function tenir(quoi, nom, picto, cls) { return '<button type="button" class="rond tenir ' + (cls || '') + '" data-tenir="' + quoi + '" aria-label="' + esc(nom) + '">' + D.p(picto, 'ic') + '</button>'; }
    function valider(nom) { return bouton('valider', null, nom || 'Valider', D.p('coche', 'ic'), 'rond ok'); }
    function reglage(cle, nom, valeur, min, max) {
      return '<div class="regle" role="group" aria-label="' + esc(nom) + '">' + bouton('moins', cle, nom + ' : moins', D.p('moins', 'ic'), 'pas' + (min ? ' bout' : '')) +
        '<span class="val"><i>' + esc(nom) + '</i><b>' + esc(valeur) + '</b></span>' + bouton('plus', cle, nom + ' : plus', D.p('plus', 'ic'), 'pas' + (max ? ' bout' : '')) + '</div>';
    }
    function options(d, t) { return '<div class="reponses">' + (t || d.options).map(function (x, i) { return bouton('choix', i, x, '<span>' + esc(x) + '</span>', 'reponse'); }).join('') + '</div>'; }

    /* ───────── trier : chaque chose dans son bac ───────── */
    function geoTri(d, w, h) {
      var g = { bacs: {}, dep: [], t: 0 }, nb = d.objets.length, m = marge(w, h), paysage = w > h * 1.1, rh, i, nbB = d.bacs.length;
      if (d.decor === 'ciel') {
        if (paysage) {
          var rw = Math.max(104, w * 0.22); g.res = { x: 0, y: 0, w: rw, h: h };
          g.bacs.ciel = { x: rw, y: 0, w: w - rw, h: h * 0.56 }; g.bacs.sol = { x: rw, y: h * 0.56, w: w - rw, h: h * 0.44 };
          g.t = Math.min(rw * 0.66, h / nb * 0.8, 130);
          for (i = 0; i < nb; i++) g.dep.push({ x: rw / 2, y: h * (i + 0.5) / nb });
        } else {
          rh = Math.max(92, h * 0.2); g.res = { x: 0, y: h - rh, w: w, h: rh };
          g.bacs.ciel = { x: 0, y: 0, w: w, h: (h - rh) * 0.55 }; g.bacs.sol = { x: 0, y: (h - rh) * 0.55, w: w, h: (h - rh) * 0.45 };
          g.t = Math.min(rh * 0.82, w / nb * 0.8, 130);
          for (i = 0; i < nb; i++) g.dep.push({ x: w * (i + 0.5) / nb, y: h - rh / 2 });
        }
      } else if (d.decor === 'forces') {
        rh = Math.max(64, h * 0.2); g.res = { x: 0, y: h - rh, w: w, h: rh };
        var hh = h - rh, cw = Math.min(150, (w - m * 5) / 4), ch = 44, cx = w / 2, cy = hh / 2, tp = Math.min(w * 0.26, hh * 0.44, 190), Lv = Math.max(34, (hh - tp * 0.5) / 2 - 8), Lh = Math.min(w * 0.19, 150);
        g.t = cw; g.ch = ch; g.plan = { cx: cx, cy: cy, tp: tp, Lv: Lv, Lh: Lh };
        var bx = function (x) { return borne(x, m, w - m - cw - 8); };
        g.bacs.portance = { x: bx(cx + 16), y: Math.max(2, cy - tp * 0.25 - Lv), w: cw + 8, h: ch };
        g.bacs.poids = { x: bx(cx - 16 - cw - 8), y: Math.min(hh - ch - 2, cy + tp * 0.25 + Lv - ch), w: cw + 8, h: ch };
        g.bacs.poussee = { x: bx(cx + tp / 2 + Lh - cw * 0.6), y: Math.min(hh - ch - 2, cy + 20), w: cw + 8, h: ch };
        g.bacs.trainee = { x: bx(cx - tp / 2 - Lh - cw * 0.4), y: Math.max(2, cy - 20 - ch), w: cw + 8, h: ch };
        for (i = 0; i < nb; i++) g.dep.push({ x: w * (i + 0.5) / nb, y: h - rh / 2 });
      } else {
        rh = Math.max(92, h * 0.3); g.res = { x: 0, y: h - rh, w: w, h: rh };
        var bw = (w - m * (nbB + 1)) / nbB;
        d.bacs.forEach(function (b, k) { g.bacs[b.id] = { x: m + k * (bw + m), y: m, w: bw, h: h - rh - m * 1.5 }; });
        g.t = Math.min(rh * (d.objets[0].label ? 0.62 : 0.8), w / nb * 0.78, 120);
        for (i = 0; i < nb; i++) g.dep.push({ x: w * (i + 0.5) / nb, y: h - rh / 2 - (d.objets[0].label ? 8 : 0) });
      }
      return g;
    }
    function placeDans(d, g, bac, rang) {              // où se range le rang-ième objet posé dans ce bac
      var b = g.bacs[bac], nb = d.objets.filter(function (x) { return x.bac === bac; }).length;
      if (d.decor === 'forces') return { x: b.x + b.w / 2, y: b.y + b.h / 2, t: g.t };
      if (d.decor === 'ciel') { var t = Math.min(g.t, b.h * 0.7, b.w / (nb + 0.5)); return { x: b.x + b.w * (rang + 1) / (nb + 1), y: bac === 'sol' ? b.y + b.h * 0.52 : b.y + b.h * (0.5 + (rang % 2 ? 0.12 : -0.1)), t: t }; }
      var cols = b.w > b.h * 0.9 ? Math.max(2, nb) : 2, t2 = Math.min(b.w / cols * 0.9, b.h * 0.3, g.t), col = rang % cols, lig = Math.floor(rang / cols);
      return { x: b.x + b.w * (col + 0.5) / cols, y: b.y + b.h - t2 * 0.6 - lig * t2 * 1.02, t: t2 };
    }
    function dessinObjet(ob, x, y, t, g, savant) {
      if (ob.texte) return '<rect x="' + n(x - g.t / 2) + '" y="' + n(y - 19) + '" width="' + n(g.t) + '" height="38" rx="12" fill="#fff" stroke="' + C.bleu2 + '" stroke-width="2.500"/>' + tx(x, y + 5.5, ob.texte, Math.min(17, g.t / 5.4), C.encre);
      return im(ob.img, x, y, t, { coul: ob.coul }) + (ob.label && savant ? '<rect x="' + n(x - 36) + '" y="' + n(y + t * 0.42) + '" width="72" height="22" rx="11" fill="#fff" opacity=".92"/>' + tx(x, y + t * 0.42 + 16, ob.label, 14, C.encre) : '');
    }
    T.tri = {
      init: function (d) { var S = A.debut(d); S.sel = null; S.drag = null; return S; },
      vue: function (S, w, h, d) {
        var g = S.g = geoTri(d, w, h), s = '', rangs = {}, savant = o.age() !== 4;
        if (d.decor === 'ciel') {
          var c = g.bacs.ciel, so = g.bacs.sol;
          s += nuages(w, c.h, 0) + sol(w, h, so.y) + im('arbre', c.x + c.w * 0.93, so.y - Math.min(so.h, 120) * 0.42, Math.min(so.h, 120) * 0.9) + im('soleil', c.x + c.w - 50, 48, 72);
          s += '<rect x="' + n(g.res.x) + '" y="' + n(g.res.y) + '" width="' + n(g.res.w) + '" height="' + n(g.res.h) + '" fill="#fff" opacity=".82"/>';
          s += Z('bciel', d.bacs[0].nom, c.x + 6, c.y + 6, c.w - 12, c.h - 12, '', 'bac') + Z('bsol', d.bacs[1].nom, so.x + 6, so.y + 6, so.w - 12, so.h - 12, '', 'bac');
        } else if (d.decor === 'forces') {
          var p = g.plan;
          s += nuages(w, h, 0) + '<rect x="0" y="' + n(g.res.y) + '" width="' + n(w) + '" height="' + n(g.res.h) + '" fill="#fff" opacity=".82"/>';
          s += fl(p.cx, p.cy - p.tp * 0.12, p.cx, p.cy - p.tp * 0.25 - p.Lv, C.vert2, 7) + fl(p.cx, p.cy + p.tp * 0.12, p.cx, p.cy + p.tp * 0.25 + p.Lv, C.rouge, 7) +
            fl(p.cx + p.tp * 0.4, p.cy, p.cx + p.tp / 2 + p.Lh, p.cy, C.bleu2, 7) + fl(p.cx - p.tp * 0.4, p.cy, p.cx - p.tp / 2 - p.Lh, p.cy, C.orange, 7) + im('avion', p.cx, p.cy, p.tp);
          d.bacs.forEach(function (b) { var r = g.bacs[b.id]; s += Z('b' + b.id, b.nom, r.x, r.y, r.w, r.h, '', 'bac trou'); });
        } else {
          s += '<rect x="0" y="' + n(g.res.y) + '" width="' + n(w) + '" height="' + n(g.res.h) + '" fill="#fff" opacity=".82"/>';
          d.bacs.forEach(function (b) {
            var r = g.bacs[b.id], ti = Math.min(r.w * 0.6, r.h * 0.42, 150), dessin;
            if (b.img === 'bacPisteCourte' || b.img === 'bacPisteLongue') {
              var L = b.img === 'bacPisteLongue' ? r.w * 0.86 : r.w * 0.44, py = r.y + r.h * 0.22;
              dessin = '<rect x="' + n(r.x + (r.w - L) / 2) + '" y="' + n(py - 13) + '" width="' + n(L) + '" height="26" rx="4" fill="' + C.piste + '"/><path d="M' + n(r.x + (r.w - L) / 2 + 10) + ' ' + n(py) + 'h' + n(L - 20) + '" stroke="#fff" stroke-width="3" stroke-dasharray="10 8"/>' + tx(r.x + r.w / 2, py + 36, b.titre, 17, C.encre);
            } else dessin = im({ bacNid: 'nid', bacFleur: 'fleur', bacHangar: 'hangar' }[b.img], r.x + r.w / 2, r.y + ti * 0.56 + 4, ti);
            s += Z('b' + b.id, b.nom, r.x, r.y, r.w, r.h, dessin, 'bac carte');
          });
        }
        d.objets.forEach(function (ob, i) {
          var bac = S.place[ob.id], P, x, y, t, cls = 'objet';
          if (bac) { rangs[bac] = rangs[bac] || 0; P = placeDans(d, g, bac, rangs[bac]++); x = P.x; y = P.y; t = P.t; cls += ' pose' + (S.dernier === ob.id ? ' fini' : ''); }
          else if (S.drag && S.drag.id === ob.id) return;
          else { x = g.dep[i].x; y = g.dep[i].y; t = g.t; if (S.sel === ob.id) cls += ' choisi'; }
          var tw = ob.texte ? g.t : t, th = ob.texte ? 44 : t;
          s += bac ? '<g class="' + cls + '">' + dessinObjet(ob, x, y, t, g, savant) + '</g>' : Zc('o' + ob.id, ob.nom, x, y, tw, th, dessinObjet(ob, x, y, t, g, savant), cls);
        });
        if (S.drag) { var ob = d.objets.filter(function (k) { return k.id === S.drag.id; })[0]; s += '<g class="vole">' + dessinObjet(ob, S.drag.x, S.drag.y, g.t * 1.08, g, savant) + '</g>'; }
        return s;
      },
      prise: function (S, id, p) { if (id.charAt(0) !== 'o') return false; S.drag = { id: id.slice(1), x: p.x, y: p.y }; S.sel = null; sons.reprend(); return true; },
      glisse: function (S, p) { if (S.drag) { S.drag.x = p.x; S.drag.y = p.y; } },
      annule: function (S) { S.drag = null; },
      lache: function (S, p, id, d) {
        var ob = S.drag && S.drag.id, trouve = null; S.drag = null;
        d.bacs.forEach(function (b) { if (!trouve && dans(S.g.bacs[b.id], p, 12)) trouve = b.id; });
        if (ob && trouve) T.tri.poser(S, d, ob, trouve);
      },
      tape: function (S, id, d) {
        var k = id.slice(1);
        if (id.charAt(0) === 'o') { S.sel = S.sel === k ? null : k; sons.tic(); var ob = d.objets.filter(function (x) { return x.id === k; })[0]; if (S.sel && o.age() === 4) dire(ob.nom); }
        else if (S.sel) T.tri.poser(S, d, S.sel, k);
        else { var b = d.bacs.filter(function (x) { return x.id === k; })[0]; dire(o.age() === 4 ? b.nom + '. Touche d\u2019abord une image, puis l\u2019endroit où la poser.' : b.nom); ecrire(o.age() === 4 ? 'Touche d\u2019abord une image, puis l\u2019endroit où la poser.' : 'Touche d\u2019abord une étiquette ou un avion, puis l\u2019endroit où le poser.', 'aide'); }
      },
      poser: function (S, d, id, bac) {
        var ob = d.objets.filter(function (x) { return x.id === id; })[0]; S.sel = null;
        if (!A.bonBac(d, id, bac)) { oups((d.decor === 'forces' ? 'Pas sur cette flèche. ' : 'Pas ici. ') + ob.dit); return; }
        S.place[id] = bac; S.dernier = id; sons.pose();
        if (A.juge(d, S).ok) gagne(d.mot || ob.dit);
        else { ecrire('Oui\u00a0! ' + ob.dit, 'oui'); dire('Oui\u00a0! ' + ob.dit); }
      }
    };

    /* ───────── ranger dans l'ordre ───────── */
    function geoRanger(d, w, h) {
      var nb = d.objets.length, m = marge(w, h), sw = Math.min((w - m * 2) / nb - 6, h * 0.4, 170), g = { cases: [], dep: [], sw: sw, t: sw * 0.88 }, i;
      var y1 = h * 0.33, y2 = h * 0.79, x0 = (w - nb * (sw + 6)) / 2 + (sw + 6) / 2;
      for (i = 0; i < nb; i++) { g.cases.push({ x: x0 + i * (sw + 6), y: y1 }); g.dep.push({ x: x0 + i * (sw + 6), y: y2 }); }
      g.y1 = y1; g.y2 = y2; return g;
    }
    function dessinRange(d, ob, x, y, g) {              // posé sur sa ligne : les valises tiennent debout sur le tapis
      var t = g.t * ob.ech, s = im(ob.img, x, d.decor === 'tapis' ? y + g.t / 2 - t / 2 : y, t, { coul: ob.coul, rot: ob.img === 'avionHaut' ? 180 : 0 });
      if (ob.label) s += '<rect x="' + n(x - 34) + '" y="' + n(y + g.t * 0.36) + '" width="68" height="22" rx="11" fill="#fff"/>' + tx(x, y + g.t * 0.36 + 16, ob.label, 14.5, C.encre);
      if (ob.alerte) s += '<g class="alerte"><circle cx="' + n(x + g.t * 0.3) + '" cy="' + n(y - g.t * 0.3) + '" r="12" fill="' + C.rouge + '" stroke="#fff" stroke-width="2.500"/>' + tx(x + g.t * 0.3, y - g.t * 0.3 + 6, '!', 17, '#fff') + '</g>';
      return s;
    }
    T.ranger = {
      init: function (d) { var S = A.debut(d); S.drag = null; return S; },
      vue: function (S, w, h, d) {
        var g = S.g = geoRanger(d, w, h), s = '', nb = d.objets.length, i, sw = g.sw;
        if (d.decor === 'tapis') {
          var by = g.y1 + sw / 2;
          s += '<rect x="' + n(g.cases[0].x - sw / 2 - 16) + '" y="' + n(by) + '" width="' + n(nb * (sw + 6) + 26) + '" height="20" rx="10" fill="' + C.piste + '"/>';
          for (i = 0; i <= nb * 2; i++) s += '<circle cx="' + n(g.cases[0].x - sw / 2 + i * (sw + 6) / 2) + '" cy="' + n(by + 10) + '" r="5" fill="' + C.gris + '"/>';
        } else if (d.decor === 'radar') s += '<circle cx="' + n(w / 2) + '" cy="' + n(g.y1) + '" r="' + n(Math.min(w, h) * 0.7) + '" fill="none" stroke="' + C.vert + '" stroke-width="2" opacity=".35"/><circle cx="' + n(w / 2) + '" cy="' + n(g.y1) + '" r="' + n(Math.min(w, h) * 0.4) + '" fill="none" stroke="' + C.vert + '" stroke-width="2" opacity=".35"/>';
        s += '<rect x="0" y="' + n(g.y2 - sw * 0.62) + '" width="' + n(w) + '" height="' + n(h - g.y2 + sw * 0.62) + '" fill="#fff" opacity=".8"/>';
        for (i = 0; i < nb; i++) {
          var c = g.cases[i], vide = S.cases[i] === null, faute = S.faute === i || S.faute === i + 1;
          var nom = d.bouts[0] === 'un' ? (i === 0 ? '1er' : (i + 1) + 'e') : String(i + 1);
          s += Zc('c' + i, 'place ' + (i + 1), c.x, c.y, sw, sw, vide ? '' : '', 'bac trou' + (vide ? '' : ' plein') + (faute && !vide ? ' faute' : ''));
          var bout = (d.bouts[0] === 'petit' || d.bouts[0] === 'grand') && (i === 0 || i === nb - 1), tb = Math.max(24, Math.min(46, sw * 0.44, g.y1 - sw / 2 - 4));
          s += bout ? im(d.bouts[i ? 1 : 0], c.x, c.y - sw / 2 - tb * 0.5 - 1, tb) : tx(c.x, c.y - sw / 2 - 7, nom, Math.max(14, Math.min(18, sw * 0.2)), C.bleu2, 'middle', '#fff');
        }
        d.objets.forEach(function (ob, k) {
          if (S.drag && S.drag.k === k) return;
          var ou = S.cases.indexOf(k), P = ou >= 0 ? g.cases[ou] : g.dep[k];
          s += Zc('o' + k, ob.nom, P.x, P.y, sw * 0.9, sw * 0.9, dessinRange(d, ob, P.x, P.y, g), 'objet' + (ou >= 0 ? ' encase' : ''));
        });
        if (S.drag) s += '<g class="vole">' + dessinRange(d, d.objets[S.drag.k], S.drag.x, S.drag.y, g) + '</g>';
        return s;
      },
      bas: function () { return '<div class="commandes">' + valider('Valider l\u2019ordre') + '</div>'; },
      prise: function (S, id, p) { if (id.charAt(0) !== 'o') return false; S.drag = { k: +id.slice(1), x: p.x, y: p.y }; S.faute = null; sons.reprend(); return true; },
      glisse: function (S, p) { if (S.drag) { S.drag.x = p.x; S.drag.y = p.y; } },
      annule: function (S) { S.drag = null; },
      lache: function (S, p) {
        var k = S.drag.k, de = S.cases.indexOf(k), vers = -1; S.drag = null;
        S.g.cases.forEach(function (c, i) { if (Math.abs(p.x - c.x) < S.g.sw / 2 + 3 && Math.abs(p.y - c.y) < S.g.sw * 0.75) vers = i; });
        if (de >= 0) S.cases[de] = null;
        if (vers >= 0) { var autre = S.cases[vers]; S.cases[vers] = k; if (autre !== null && de >= 0) S.cases[de] = autre; sons.pose(); }
      },
      tape: function (S, id) {
        S.faute = null;
        if (id.charAt(0) === 'o') {
          var k = +id.slice(1), ou = S.cases.indexOf(k);
          if (ou >= 0) { S.cases[ou] = null; sons.reprend(); } else { var libre = S.cases.indexOf(null); if (libre >= 0) { S.cases[libre] = k; sons.pose(); } }
        } else { var c = +id.slice(1); if (S.cases[c] !== null) { S.cases[c] = null; sons.reprend(); } }
      },
      action: function (S, a, v, d) { if (a !== 'valider') return; var r = A.juge(d, S); if (r.ok) gagne(d.mot); else { S.faute = r.faute != null ? r.faute - 1 : null; oups(r.aide); } }
    };

    /* ───────── souffler ───────── */
    T.souffle = {
      init: function (d) { var S = A.debut(d); S.t = 0; S.bruit = 0; return S; },
      vue: function (S, w, h, d) {
        var eau = d.objet === 'voilier', ciel = d.objet === 'nuage', t = Math.min(h * 0.3, w * 0.17, 150), m = t * 0.75, X = function (x) { return m + x / 100 * (w - 2 * m); };
        var ys = h * (ciel ? 0.8 : 0.68), yo = ciel ? h * 0.3 : ys - t * (eau ? 0.36 : 0.5), s = '', on = S.tenu === 'vent', zx = X(d.zone[0]), zw = X(d.zone[1]) - zx;
        s += nuages(w, h * 0.5, 0);
        s += eau ? sol(w, h, ys, C.eau, C.eau2) : sol(w, h, ys);
        if (eau) for (var i = 0; i < 6; i++) s += '<path d="M' + n(w * (i + 0.2) / 6) + ' ' + n(ys + 22 + (i % 2) * 16) + 'q8-7 16 0t16 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".6"/>';
        // la zone à atteindre et son décor
        s += '<rect x="' + n(zx - t * 0.2) + '" y="' + n(ciel ? yo - t * 0.6 : ys - 4) + '" width="' + n(zw + t * 0.4) + '" height="' + n(ciel ? t * 1.2 : 16) + '" rx="8" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2" opacity="' + (ciel ? 0.4 : 0.95) + '"/>';
        if (d.but === 'nid') s += im('nid', X(d.zone[1]) + t * 0.2, ys - t * 0.2, t * 0.9);
        if (d.but === 'port') s += im('port', X(d.zone[1]) + t * 0.62, ys - t * 0.16, t * 0.9);
        if (d.but === 'enfant') s += im('enfant', X(d.zone[1]) + t * 0.55, ys - t * 0.42, t * 0.9);
        if (d.but === 'soleil') s += im('soleil', zx + zw / 2, yo, t * 0.8);
        if (d.but === 'bouees') s += im('bouee', zx - t * 0.42, ys - t * 0.1, t * 0.5) + im('bouee', zx + zw + t * 0.42, ys - t * 0.1, t * 0.5);
        // Pilou souffle
        var px = Math.max(t * 0.38, X(0) - t * 0.1), py = ciel ? yo + t * 0.1 : ys - t * 0.42;
        if (ciel) s += '<g transform="translate(' + n(px - t * 0.5) + ' ' + n(py + t * 0.16) + ') scale(' + n(t / 100) + ')"><path d="M24 78c-12 0-20-8-20-18c0-9 7-16 16-17c2-14 14-23 28-23c13 0 23 7 27 18c11 0 21 8 21 20c0 11-9 20-21 20z" fill="#fff" stroke="' + C.ciel2 + '" stroke-width="2.500"/></g>';
        s += '<g transform="translate(' + n(px - t * 0.42) + ' ' + n(py - t * 0.42) + ') scale(' + n(t * 0.84 / 100) + ')">' + D.pilou(on ? 'souffle' : '').replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</g>';
        if (on) for (var k = 0; k < 3; k++) { var a = (S.t * 2.2 + k / 3) % 1, x1 = px + t * 0.45 + a * (X(S.x) - px - t * 0.7); s += '<path d="M' + n(x1) + ' ' + n(py + (k - 1) * t * 0.16) + 'h' + n(t * 0.3) + '" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity="' + n(0.9 - a * 0.6) + '"/>'; }
        // l'objet, penché par le vent
        var rot = borne(S.v * 0.5, -6, 16) + (eau ? Math.sin(S.t * 2.4) * 2.5 : 0), dy = eau || ciel ? Math.sin(S.t * 2) * 3 : -Math.abs(Math.sin(S.t * 3 + S.x * 0.2)) * Math.min(10, Math.abs(S.v));
        s += im(d.objet, X(S.x), yo + dy, t * (d.objet === 'plume' ? 0.62 : 0.9), { rot: rot });
        return s;
      },
      bas: function () { return '<div class="commandes">' + tenir('vent', 'Souffler : garde le doigt appuyé', 'vent', 'grand air') + '</div>'; },
      tic: function (S, dt, d) {
        S.t += dt;
        var on = S.tenu === 'vent', r = o.bloque() ? null : A.soufflePas(d, S, on, dt);
        if (on) { S.bruit -= dt; if (S.bruit <= 0) { sons.vent(); S.bruit = 0.3; } }
        if (r === 'bon') gagne(d.mot);
        else if (r === 'trop') { oups(o.age() === 4 ? 'Oh, trop loin\u00a0! Souffle moins longtemps.' : 'Trop loin\u00a0!'); S.x = d.de; S.v = 0; S.calme = 0; }
        return true;
      }
    };

    /* ───────── lâcher et regarder tomber ───────── */
    T.chute = {
      init: function (d) { var S = A.debut(d); S.phase = 'haut'; S.t = 0; return S; },
      vue: function (S, w, h, d) {
        var nb = d.objets.length, t = Math.min(w / (nb + 1.4), h * 0.24, 120), tp = Math.min(t * 0.9, 84), yh = tp * 0.92 + 6 + t * 0.62, ys = h * 0.86, s = nuages(w, h * 0.5, 0) + sol(w, h, ys);
        s += '<path d="M' + n(w * 0.1) + ' ' + n(yh - t * 0.62) + 'H' + n(w * 0.9) + '" stroke="' + C.brun2 + '" stroke-width="8" stroke-linecap="round"/>';
        s += '<g transform="translate(' + n(w * 0.1 - tp * 0.2) + ' ' + n(yh - t * 0.62 - tp * 0.95) + ') scale(' + n(tp / 100) + ')">' + D.pilou(S.phase === 'chute' ? 'oups' : '').replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</g>';
        d.objets.forEach(function (ob, i) {
          var x = w * (i + 1) / (nb + 1) + (nb === 2 ? (i ? w * 0.06 : -w * 0.02) : 0) + w * 0.04, y = yh, f = 0, rot = 0, T0 = Math.abs(ob.t);
          if (S.phase !== 'haut') {
            f = Math.min(1, S.t / T0);
            if (ob.t < 0) y = yh - f * (yh + t);                                   // il s'envole
            else if (ob.t < 1.2) y = yh + f * f * (ys - t * 0.4 - yh);                // lourd : tout droit, de plus en plus vite
            else { y = yh + (f * 0.8 + f * f * 0.2) * (ys - t * 0.4 - yh); if (f < 1) { x += Math.sin(S.t * 3.2 + i) * t * 0.3 * (1 - f * 0.4); rot = Math.cos(S.t * 3.2 + i) * 22; } }
          } else s += '<path d="M' + n(x) + ' ' + n(yh - t * 0.62) + 'V' + n(yh - t * 0.38) + '" stroke="' + C.brun2 + '" stroke-width="3"/>';
          if (y < -t * 0.3) { y = t * 0.5; s += tx(x, y + t * 0.78, 'envolé\u00a0!', 14, C.bleu2, 'middle', '#fff'); }
          s += Zc('o' + i, ob.nom, x, y, t * 0.9, t * 0.9, im(ob.id, x, y, t * 0.84, { rot: rot }), 'objet' + (S.phase === 'bas' ? ' carte' : ''));
        });
        return s;
      },
      bas: function (S) { return '<div class="commandes">' + bouton('lacher', null, S.laches ? 'Lâcher encore' : 'Tout lâcher', D.p('lacher', 'ic'), 'rond grand') + '</div>'; },
      action: function (S, a) { if (a !== 'lacher' || S.phase === 'chute') return; S.phase = 'chute'; S.t = 0; sons.lache(); },
      tape: function (S, id, d) {
        if (S.phase === 'chute') return;
        if (!S.laches) { dire('Touche d\u2019abord le bouton pour tout lâcher.'); ecrire('Touche d\u2019abord le bouton pour tout lâcher.', 'aide'); return; }
        S.rep = +id.slice(1);
        var r = A.juge(d, S); if (r.ok) gagne(d.mot); else { oups(r.aide); S.phase = 'haut'; }
      },
      tic: function (S, dt, d) {
        if (S.phase !== 'chute') return false;
        var avant = S.t; S.t += dt;
        d.objets.forEach(function (ob) { if (ob.t > 0 && avant < ob.t && S.t >= ob.t) { if (ob.t < 1.2) sons.toc(); else sons.tic(); } });
        if (S.t > Math.max.apply(null, d.objets.map(function (x) { return Math.abs(x.t); })) + 0.4) { S.phase = 'bas'; S.laches++; ecrire(d.question); dire(d.question); majBas(); }
        return true;
      }
    };

    /* ───────── la montgolfière ───────── */
    T.ballon = {
      init: function (d) { var S = A.debut(d); S.t = 0; S.bruit = 0; return S; },
      vue: function (S, w, h, d) {
        var B = A.BALLON, t = Math.min(h * 0.26, w * 0.2, 150), ys = h * 0.9, haut = ys - t * 1.05, X = function (x) { return t * 0.5 + x / 100 * (w - t); }, Y = function (y) { return ys - t / 2 - y / B.haut * haut + 0; };
        var s = nuages(w, h * 0.7, S.t * 4), e = d.etapes[Math.min(S.etape, d.etapes.length - 1)], i, k;
        // les vents, étage par étage
        (d.vents || []).forEach(function (v) {
          var y1 = Y(Math.min(v.a, B.haut)) - t * 0.3, y2 = Y(v.de), sens = v.v > 0 ? 1 : -1, nbf = Math.max(1, Math.round((y2 - y1) / 46));
          s += '<rect x="0" y="' + n(y1) + '" width="' + n(w) + '" height="' + n(y2 - y1) + '" fill="#fff" opacity=".28"/>';
          for (i = 0; i < nbf; i++) for (k = 0; k < 3; k++) {
            var a = ((S.t * Math.abs(v.v) * 0.035 * sens + k / 3 + i * 0.17) % 1 + 1) % 1, x = a * (w + 60) - 30, y = y1 + (y2 - y1) * (i + 0.5) / nbf;
            s += fl(x - 16 * sens, y, x + 16 * sens, y, C.bleu2, 4);
          }
        });
        s += sol(w, h, ys);
        if (!d.vents) s += im('arbre', X(12), ys - t * 0.36, t * 0.8) + im('arbre', X(90), ys - t * 0.3, t * 0.66);
        if (d.montagne) { var mo = d.montagne; s += '<path d="M' + n(X(mo.x - mo.l)) + ' ' + n(ys) + 'L' + n(X(mo.x)) + ' ' + n(Y(mo.h) + t * 0.5) + 'L' + n(X(mo.x + mo.l)) + ' ' + n(ys) + 'z" fill="' + C.gris2 + '"/><path d="M' + n(X(mo.x - mo.l * 0.25)) + ' ' + n(Y(mo.h * 0.75) + t * 0.5) + 'L' + n(X(mo.x)) + ' ' + n(Y(mo.h) + t * 0.5) + 'L' + n(X(mo.x + mo.l * 0.25)) + ' ' + n(Y(mo.h * 0.75) + t * 0.5) + 'l' + n(-t * 0.12) + ' ' + n(-t * 0.06) + 'l' + n(-t * 0.1) + ' ' + n(t * 0.08) + 'z" fill="#fff"/>'; }
        // le but du moment
        if (e.poser) {
          if (e.x) { var x1 = X(e.x[0]), x2 = X(e.x[1]); s += '<rect x="' + n(x1) + '" y="' + n(ys - 5) + '" width="' + n(x2 - x1) + '" height="12" rx="6" fill="' + C.rouge + '"/><rect x="' + n(x1 + (x2 - x1) * 0.25) + '" y="' + n(ys - 5) + '" width="' + n((x2 - x1) * 0.5) + '" height="12" fill="#fff"/><rect x="' + n(x1 + (x2 - x1) * 0.42) + '" y="' + n(ys - 5) + '" width="' + n((x2 - x1) * 0.16) + '" height="12" fill="' + C.rouge + '"/>'; }
          else s += '<rect x="' + n(X(S.x) - t * 0.6) + '" y="' + n(ys - 4) + '" width="' + n(t * 1.2) + '" height="10" rx="5" fill="' + C.jaune + '"/>';
        } else {
          var bx1 = e.x ? X(e.x[0]) : 0, bx2 = e.x ? X(e.x[1]) : w, by1 = Y(e.y[1]), by2 = Y(e.y[0]);
          s += '<rect x="' + n(bx1) + '" y="' + n(by1) + '" width="' + n(bx2 - bx1) + '" height="' + n(by2 - by1) + '" rx="8" fill="' + C.jaune + '" opacity=".42"/><path d="M' + n(bx1) + ' ' + n(by1) + 'H' + n(bx2) + 'M' + n(bx1) + ' ' + n(by2) + 'H' + n(bx2) + '" stroke="' + C.jaune2 + '" stroke-width="3" stroke-dasharray="9 7"/>';
          if (e.x) s += im('etoile', (bx1 + bx2) / 2, (by1 + by2) / 2, Math.min(by2 - by1, 44));
          if (S.dans > 0) s += '<rect x="' + n(bx1) + '" y="' + n(by2 - 7) + '" width="' + n((bx2 - bx1) * Math.min(1, S.dans / e.tenir)) + '" height="7" rx="3.500" fill="' + C.vert + '"/>';
        }
        if (o.age() !== 4) for (i = 100; i <= 400; i += 100) s += '<path d="M0 ' + n(Y(i)) + 'h10" stroke="' + C.encre + '" stroke-width="2" opacity=".5"/>' + tx(13, Y(i) + 4.5, i + '\u00a0m', 12.5, C.encre, 'start', '#fff');
        // le ballon : son milieu doit entrer dans la bande
        var bx = X(S.x), by = Y(S.y), chaud = (S.T - B.Tmin) / (B.Tmax - B.Tmin);
        if (S.cmd === 'feu') s += '<g class="jet">' + im('flamme', bx, by + t * 0.3, t * 0.2) + '</g>';
        if (S.cmd === 'soupape') s += '<path d="M' + n(bx - 8) + ' ' + n(by - t * 0.56) + 'q-4-8 0-14M' + n(bx + 8) + ' ' + n(by - t * 0.56) + 'q4-8 0-14M' + n(bx) + ' ' + n(by - t * 0.6) + 'v-14" fill="none" stroke="#fff" stroke-width="3.500" stroke-linecap="round"/>';
        s += im('montgolfiere', bx, by, t) + '<circle cx="' + n(bx) + '" cy="' + n(by - t * 0.12) + '" r="' + n(t * 0.3) + '" fill="' + C.rouge + '" opacity="' + n(chaud * 0.35) + '"/>';
        s += '<g transform="translate(' + n(bx - t * 0.08) + ' ' + n(by + t * 0.3) + ') scale(' + n(t * 0.0016) + ')">' + D.pilou(S.choc > 0 ? 'oups' : '').replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</g>';
        if (e.poser && S.vy < -3 && S.y > 0) s += fl(bx + t * 0.5, by - 8, bx + t * 0.5, by + 16, -S.vy > e.vmax ? C.rouge : C.vert2, 6);
        // le thermomètre (7 ans) : l'air du ballon, bien plus chaud que l'air du dehors
        if (d.savant) {
          var th = Math.min(h * 0.4, 150), tx0 = w - 26, ty = 12;
          s += '<rect x="' + n(tx0 - 30) + '" y="' + n(ty - 6) + '" width="52" height="' + n(th + 40) + '" rx="12" fill="#fff" opacity=".85"/><rect x="' + n(tx0 - 9) + '" y="' + n(ty) + '" width="12" height="' + n(th) + '" rx="6" fill="' + C.gris3 + '" stroke="' + C.gris2 + '" stroke-width="1.500"/><rect x="' + n(tx0 - 6) + '" y="' + n(ty + th * (1 - (0.12 + chaud * 0.85))) + '" width="6" height="' + n(th * (0.12 + chaud * 0.85)) + '" rx="3" fill="' + C.rouge + '"/>' +
            tx(tx0 - 4, ty + th + 16, Math.round(S.T) + '\u00a0°C', 13, C.rouge2) + tx(tx0 - 4, ty + th + 30, 'ballon', 12, C.encre);
        }
        return s;
      },
      bas: function (S, d) { return '<div class="commandes">' + tenir('feu', 'La flamme : garde le doigt appuyé pour chauffer', 'flamme', 'grand feu') + (d.soupape ? tenir('soupape', 'La soupape : laisse sortir l\u2019air chaud', 'soupape', 'air') : '') + '</div>'; },
      tic: function (S, dt, d) {
        S.t += dt; if (S.choc > 0) S.choc -= dt;
        if (o.bloque()) { S.cmd = null; return true; }
        S.cmd = S.tenu || null;
        if (S.cmd) { S.bruit -= dt; if (S.bruit <= 0) { if (S.cmd === 'feu') sons.feu(); else sons.vent(); S.bruit = 0.22; } }
        var r = A.ballonPas(d, S, S.cmd, dt);
        if (r === 'gagne') gagne(d.mot);
        else if (r === 'etape') { sons.ding(); var e = d.etapes[S.etape]; var m = e.poser ? 'Bien\u00a0! Maintenant, pose-toi doucement.' : 'Bien\u00a0! Maintenant, l\u2019autre bande.'; ecrire(m, 'oui'); dire(m); }
        else if (r === 'dur') { S.choc = 1.2; oups('Aïe, trop vite\u00a0! Un peu de flamme avant d\u2019arriver freine la descente.'); }
        else if (r === 'cote') oups('Tu t\u2019es posé à côté de la cible. Redécolle, et choisis bien ton vent.');
        else if (r === 'montagne') { S.choc = 1.2; oups('Boum, la montagne\u00a0! Monte plus haut avant de te laisser emporter.'); }
        return true;
      }
    };

    /* ───────── la grille : rouler jusqu'à la piste ───────── */
    T.grille = {
      init: function (d) { var S = A.debut(d); S.cap = 0; return S; },
      geo: function (S, w, h, d) {
        var tr = h > w * 1.1, nc = tr ? d.rows : d.cols, nr = tr ? d.cols : d.rows, m = marge(w, h), c = Math.min((w - 2 * m) / nc, (h - 2 * m) / nr);
        var g = { tr: tr, c: c, x0: (w - nc * c) / 2, y0: (h - nr * c) / 2 };
        g.pos = function (col, row) { return tr ? { x: g.x0 + (row + 0.5) * c, y: g.y0 + (col + 0.5) * c } : { x: g.x0 + (col + 0.5) * c, y: g.y0 + (row + 0.5) * c }; };
        return (S.g = g);
      },
      vue: function (S, w, h, d) {
        var g = T.grille.geo(S, w, h, d), c = g.c, s = '<rect x="0" y="0" width="' + n(w) + '" height="' + n(h) + '" fill="' + C.herbe + '"/>', col, row, P;
        for (col = 0; col < d.cols; col++) for (row = 0; row < d.rows; row++) {
          P = g.pos(col, row);
          s += '<rect x="' + n(P.x - c / 2 + 2) + '" y="' + n(P.y - c / 2 + 2) + '" width="' + n(c - 4) + '" height="' + n(c - 4) + '" rx="' + n(c * 0.12) + '" fill="' + C.gris3 + '"/>';
        }
        d.pistes.forEach(function (p) {
          P = g.pos(p.c, p.r); var coul = A.COULEURS[p.coul];
          s += '<rect x="' + n(P.x - c / 2 + 2) + '" y="' + n(P.y - c / 2 + 2) + '" width="' + n(c - 4) + '" height="' + n(c - 4) + '" rx="' + n(c * 0.12) + '" fill="' + C.piste + '" stroke="' + coul + '" stroke-width="' + n(Math.max(5, c * 0.08)) + '"/>' +
            '<path d="' + (g.tr ? 'M' + n(P.x) + ' ' + n(P.y - c * 0.3) + 'v' + n(c * 0.6) : 'M' + n(P.x - c * 0.3) + ' ' + n(P.y) + 'h' + n(c * 0.6)) + '" stroke="#fff" stroke-width="' + n(c * 0.06) + '" stroke-dasharray="' + n(c * 0.12) + ' ' + n(c * 0.09) + '"/><circle cx="' + n(P.x) + '" cy="' + n(P.y) + '" r="' + n(c * 0.14) + '" fill="' + coul + '" stroke="#fff" stroke-width="3"/>';
        });
        d.murs.forEach(function (k) { var q = k.split(','); P = g.pos(+q[0], +q[1]); s += im('camion', P.x, P.y, c * 0.8); });
        [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (k) {
          var cc = S.c + k[0], rr = S.r + k[1]; if (!A.grilleLibre(d, cc, rr)) return;
          P = g.pos(cc, rr); s += Zc('c' + cc + '_' + rr, 'avancer ' + (g.tr ? (k[0] ? (k[0] > 0 ? 'vers le bas' : 'vers le haut') : k[1] > 0 ? 'à droite' : 'à gauche') : (k[0] ? (k[0] > 0 ? 'à droite' : 'à gauche') : k[1] > 0 ? 'vers le bas' : 'vers le haut')), P.x, P.y, c - 8, c - 8, '<circle cx="' + n(P.x) + '" cy="' + n(P.y) + '" r="' + n(c * 0.09) + '" fill="' + C.bleu + '" opacity=".55" class="indice"/>', 'case');
        });
        P = g.pos(S.c, S.r);
        s += Zc('avion', 'l\u2019avion ' + d.coul, P.x, P.y, c * 0.86, c * 0.86, im('avionHaut', P.x, P.y, c * 0.84, { coul: A.COULEURS[d.coul], rot: S.cap + (g.tr ? 90 : 0) }), 'objet roule');
        return s;
      },
      va: function (S, d, dc, dr) {
        var r = A.grilleVa(d, S, dc, dr);
        if (r === 'mur') return;
        S.cap = dc > 0 ? 0 : dc < 0 ? 180 : dr > 0 ? 90 : -90;
        if (r === 'ok') sons.roule();
        else if (r === 'bon') gagne(d.mot);
        else oups('Ce n\u2019est pas la bonne piste. Cherche la piste ' + d.coulF + '.');
      },
      tape: function (S, id, d) { if (id.charAt(0) !== 'c') return; var q = id.slice(1).split('_'); T.grille.va(S, d, +q[0] - S.c, +q[1] - S.r); },
      prise: function (S, id) { return id === 'avion'; },
      glisse: function (S, p, id, d) {
        var g = S.g, P = g.pos(S.c, S.r), dx = p.x - P.x, dy = p.y - P.y; if (o.bloque()) return;
        if (Math.max(Math.abs(dx), Math.abs(dy)) < g.c * 0.55) return;
        var h = Math.abs(dx) > Math.abs(dy), pas = h ? [dx > 0 ? 1 : -1, 0] : [0, dy > 0 ? 1 : -1];
        if (g.tr) pas = [pas[1], pas[0]];
        T.grille.va(S, d, pas[0], pas[1]);
      },
      lache: function () {},
      fleche: function (S, id, dx, dy, d) { if (S.g && S.g.tr) T.grille.va(S, d, dy, dx); else T.grille.va(S, d, dx, dy); }
    };

    /* ───────── les expériences sur l'air ───────── */
    var EXP = {
      verre: { bouton: ['pousser', 'Enfoncer le verre : garde le doigt appuyé'] }, seringue: { bouton: ['pousser', 'Pousser le piston : garde le doigt appuyé'] },
      fusee: { bouton: ['gonfler', 'Gonfler le ballon : garde le doigt appuyé, puis lâche'] }, balance: { bouton: ['gonfler', 'Gonfler le ballon : garde le doigt appuyé'] }, feuille: { bouton: ['lacher', 'Lâcher les deux feuilles'] }
    };
    function points(x, y, w, h, nb, coul, graine) { var s = '', i; for (i = 0; i < nb; i++) { var a = Math.abs(Math.sin(i * 12.9898 + graine * 7) * 43758.5453) % 1, b = Math.abs(Math.sin(i * 78.233 + graine * 3) * 12345.678) % 1; s += '<circle cx="' + n(x + a * w) + '" cy="' + n(y + b * h) + '" r="2.600" fill="' + coul + '"/>'; } return s; }
    EXP.verre.vue = function (S, w, h) {
      var u = Math.min(w / 2.4, h / 1.15), cx = w / 2, bw = u * 1.5, bh = u * 0.5, by = h * 0.94 - bh, s = '', vw = u * 0.44, vh = u * 0.4, vy = by - vh - u * 0.06 + S.p * (bh * 0.93 + u * 0.06), niveau = by + bh * 0.2 - S.p * 4;
      s += '<rect x="' + n(cx - bw / 2) + '" y="' + n(niveau) + '" width="' + n(bw) + '" height="' + n(by + bh - niveau) + '" fill="' + C.eau + '" opacity=".75"/>';
      var bord = vy + vh, eauDans = Math.max(0, Math.min(1, (bord - niveau) / vh)) * 0.14;          // l'eau monte à peine : l'air se serre un tout petit peu
      if (bord > niveau) s += '<rect x="' + n(cx - vw / 2 + 3) + '" y="' + n(niveau) + '" width="' + n(vw - 6) + '" height="' + n(bord - niveau) + '" fill="' + C.ciel + '"/>' + '<rect x="' + n(cx - vw / 2 + 3) + '" y="' + n(bord - eauDans * vh) + '" width="' + n(vw - 6) + '" height="' + n(eauDans * vh) + '" fill="' + C.eau + '" opacity=".75"/>' + points(cx - vw / 2 + 8, Math.max(vy + vh * 0.42, niveau), vw - 16, Math.max(4, bord - eauDans * vh - Math.max(vy + vh * 0.42, niveau) - 4), 9, C.bleu2, 0.31);
      s += im('boule', cx, vy + vh * 0.2, vw * 0.62);
      s += '<path d="M' + n(cx - vw / 2) + ' ' + n(vy + vh) + 'V' + n(vy) + 'H' + n(cx + vw / 2) + 'V' + n(vy + vh) + '" fill="none" stroke="' + C.bleu2 + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
      s += '<path d="M' + n(cx - bw / 2) + ' ' + n(by - u * 0.06) + 'V' + n(by + bh) + 'H' + n(cx + bw / 2) + 'V' + n(by - u * 0.06) + '" fill="none" stroke="' + C.encre + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
      if (S.p > 0.9) s += tx(cx + vw / 2 + 10, vy + vh * 0.28, 'papier sec', 16, C.vert2, 'start', '#fff') + tx(cx + vw / 2 + 10, Math.min(bord - 6, vy + vh * 0.75), 'air', 16, C.bleu2, 'start', '#fff');
      return s;
    };
    EXP.seringue.vue = function (S, w, h) {
      var L = Math.min(w * 0.6, h * 1.5, 520), ep = L * 0.2, x0 = (w - L) / 2 + L * 0.1, cy = h * 0.5, px = x0 + L * 0.72 - S.p * L * 0.72, s = '', air = px - x0;
      s += '<rect x="' + n(x0) + '" y="' + n(cy - ep / 2) + '" width="' + n(air) + '" height="' + n(ep) + '" fill="' + C.ciel + '"/>' + points(x0 + 4, cy - ep / 2 + 5, Math.max(4, air - 10), ep - 10, 26, C.bleu2, 0.17);
      s += '<rect x="' + n(px) + '" y="' + n(cy - ep / 2 + 3) + '" width="' + n(ep * 0.24) + '" height="' + n(ep - 6) + '" rx="3" fill="' + C.encre + '"/><rect x="' + n(px + ep * 0.24) + '" y="' + n(cy - ep * 0.1) + '" width="' + n(L * 0.56) + '" height="' + n(ep * 0.2) + '" fill="' + C.gris + '"/><rect x="' + n(px + ep * 0.24 + L * 0.56) + '" y="' + n(cy - ep * 0.42) + '" width="' + n(ep * 0.16) + '" height="' + n(ep * 0.84) + '" rx="4" fill="' + C.gris2 + '"/>';
      s += '<rect x="' + n(x0) + '" y="' + n(cy - ep / 2) + '" width="' + n(L * 0.8) + '" height="' + n(ep) + '" rx="6" fill="none" stroke="' + C.bleu2 + '" stroke-width="4"/><rect x="' + n(x0 - L * 0.07) + '" y="' + n(cy - ep * 0.12) + '" width="' + n(L * 0.07) + '" height="' + n(ep * 0.24) + '" fill="' + C.ciel + '" stroke="' + C.bleu2 + '" stroke-width="3"/>';
      s += '<rect x="' + n(x0 - L * 0.07 - 16) + '" y="' + n(cy - ep * 0.3) + '" width="18" height="' + n(ep * 0.6) + '" rx="5" fill="' + C.brun + '"/>' + tx(x0 - L * 0.07 - 7, cy + ep * 0.3 + 18, 'bouchon', 13, C.brun2, 'middle', '#fff');
      if (S.p > 0.05) s += fl(px - 6, cy, px - 6 - ep * (0.25 + S.p * 0.9), cy, C.rouge, 0.1) + fl(px - ep * (0.3 + S.p * 0.9), cy - ep * 0.86, px + 2, cy - ep * 0.86, C.vert2, 5) + tx(px - ep * 0.4, cy - ep * 1.02, 'l\u2019air repousse', 13.5, C.vert2, 'middle', '#fff');
      return s;
    };
    EXP.fusee.vue = function (S, w, h) {
      var x1 = w * 0.08, x2 = w * 0.92, cy = h * 0.42, t = Math.min(h * 0.5, w * 0.22, 190) * (0.3 + 0.7 * S.p), bx = x1 + w * 0.12 + S.q * (x2 - x1 - w * 0.24), s = '';
      s += '<path d="M' + n(x1) + ' ' + n(cy) + 'H' + n(x2) + '" stroke="' + C.encre + '" stroke-width="2.500"/><rect x="' + n(x1 - 8) + '" y="' + n(cy - 30) + '" width="8" height="' + n(h - cy) + '" fill="' + C.brun + '"/><rect x="' + n(x2) + '" y="' + n(cy - 30) + '" width="8" height="' + n(h - cy) + '" fill="' + C.brun + '"/>';
      s += '<rect x="' + n(bx - 22) + '" y="' + n(cy - 4) + '" width="44" height="8" rx="3" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="1.500"/>';
      s += '<g transform="translate(' + n(bx) + ' ' + n(cy + 6 + t * 0.36) + ') rotate(90) scale(' + n(t / 100) + ') translate(-50 -42)"><circle cx="50" cy="42" r="34" fill="' + C.rouge + '"/><path d="M44 74h12l4 10H40z" fill="' + C.rouge2 + '"/><path d="M32 30c2-8 8-12 14-13" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".6"/></g>';
      if (S.vole) { var ax = bx - t * 0.5; s += fl(ax, cy + 6 + t * 0.36, ax - 46, cy + 6 + t * 0.36, C.bleu2, 6) + tx(ax - 24, cy + t * 0.36 + 34, 'air', 14, C.bleu2, 'middle', '#fff') + fl(bx + t * 0.4, cy - 26, bx + t * 0.4 + 46, cy - 26, C.vert2, 6); }
      return s;
    };
    EXP.balance.vue = function (S, w, h) {
      var L = Math.min(w * 0.36, h * 0.6, 250), cx = w / 2, cy = h * 0.26, a = S.p * 7, r = a * Math.PI / 180, t = Math.min(L * 0.7, 120), s = '';
      var dx = Math.cos(r) * L, dy = Math.sin(r) * L;
      s += '<path d="M' + n(cx) + ' ' + n(cy) + 'V' + n(h * 0.9) + '" stroke="' + C.brun2 + '" stroke-width="9" stroke-linecap="round"/><path d="M' + n(cx - 50) + ' ' + n(h * 0.9) + 'h100" stroke="' + C.brun2 + '" stroke-width="10" stroke-linecap="round"/>';
      s += '<path d="M' + n(cx - dx) + ' ' + n(cy - dy) + 'L' + n(cx + dx) + ' ' + n(cy + dy) + '" stroke="' + C.brun + '" stroke-width="8" stroke-linecap="round"/><circle cx="' + n(cx) + '" cy="' + n(cy) + '" r="8" fill="' + C.encre + '"/>';
      s += '<path d="M' + n(cx - dx) + ' ' + n(cy - dy) + 'v' + n(t * 0.36) + 'M' + n(cx + dx) + ' ' + n(cy + dy) + 'v' + n(t * 0.3) + '" stroke="' + C.encre + '" stroke-width="2"/>';
      s += im('ballonVide', cx - dx, cy - dy + t * 0.36 + t * 0.12, t * 0.9);
      s += S.p < 0.06 ? im('ballonVide', cx + dx, cy + dy + t * 0.36 + t * 0.12, t * 0.9) : im('ballonBleu', cx + dx, cy + dy + t * 0.3 + t * (0.3 + S.p * 0.5) * 0.5, t * (0.3 + S.p * 0.5), { rot: 180 });
      if (S.p >= 1) s += tx(cx + dx, cy + dy - 14, 'plus lourd', 14.5, C.rouge2, 'middle', '#fff');
      return s;
    };
    EXP.feuille.vue = function (S, w, h) {
      var t = Math.min(w * 0.2, h * 0.3, 130), yh = t * 0.7, ys = h * 0.88, s = sol(w, h, ys), tq = S.q * 2.6, fb = Math.min(1, tq / 0.85), ff = Math.min(1, tq / 2.4);
      s += '<path d="M' + n(w * 0.2) + ' ' + n(yh - t * 0.5) + 'H' + n(w * 0.8) + '" stroke="' + C.brun2 + '" stroke-width="8" stroke-linecap="round"/>';
      s += im('boule', w * 0.36, yh + fb * fb * (ys - t * 0.36 - yh), t * 0.7) + im('papier', w * 0.66 + (ff < 1 ? Math.sin(tq * 3.4) * t * 0.36 : 0), yh + ff * (ys - t * 0.3 - yh), t * 0.9, { rot: ff < 1 ? Math.cos(tq * 3.4) * 16 : 0 });
      if (ff > 0.1 && ff < 1) s += fl(w * 0.66, yh + ff * (ys - yh) + t * 0.2, w * 0.66, yh + ff * (ys - yh) - t * 0.25, C.bleu2, 5) + tx(w * 0.66 + 16, yh + ff * (ys - yh) + t * 0.1, 'l\u2019air freine', 13.5, C.bleu2, 'start', '#fff');
      return s;
    };
    T.exp = {
      init: function (d) { var S = A.debut(d); S.q = 0; S.vole = false; S.t = 0; S.max = 0; return S; },
      vue: function (S, w, h, d) { return EXP[d.exp].vue(S, w, h, d); },
      bas: function (S, d) {
        var b = EXP[d.exp].bouton, s = d.exp === 'feuille' ? bouton('lacher', null, b[1], D.p(b[0], 'ic'), 'rond' + (S.vu ? '' : ' grand')) : tenir('agir', b[1], b[0], S.vu ? 'air' : 'grand air');
        return '<div class="commandes' + (S.vu ? ' avecReponses' : '') + '">' + s + (S.vu ? options(d) : '') + '</div>';
      },
      // la question et ses réponses n'arrivent qu'une fois le doigt levé : rien ne doit changer sous un doigt appuyé
      vuMaintenant: function (S, d) { if (S.vu || S.tenu) return; S.vu = true; sons.ding(); ecrire(d.question); dire(d.question); majBas(); },
      action: function (S, a, v, d) {
        if (a === 'lacher') { if (S.vole) return; S.q = 0; S.vole = true; sons.lache(); return; }
        if (a !== 'choix') return;
        S.choix = +v; var r = A.juge(d, S); if (r.ok) gagne(d.mot); else oups(r.aide);
      },
      tic: function (S, dt, d) {
        var on = S.tenu === 'agir' && !o.bloque(), e = d.exp; S.t += dt;
        if (e === 'verre') { S.p = borne(S.p + (on ? dt / 1.5 : S.pret ? 0 : -dt / 2.5), 0, 1); if (S.p >= 1) S.pret = true; if (on && S.p < 1 && (S.bruit = (S.bruit || 0) - dt) <= 0) { sons.bulle(); S.bruit = 0.25; } }
        else if (e === 'seringue') { if (on) S.p += (0.56 - S.p) * dt * 2.6; else S.p = Math.max(0, S.p - dt * 2.2); S.max = on ? Math.max(S.max, S.p) : S.max; if (!on && S.max > 0.42 && S.p <= 0) { S.max = 0; sons.plop(); S.pret = true; } }
        else if (e === 'fusee') {
          if (on && !S.vole) { if (S.q > 0) { S.q = 0; S.p = 0; } S.p = Math.min(1, S.p + dt / 1.4); if ((S.bruit = (S.bruit || 0) - dt) <= 0) { sons.vent(); S.bruit = 0.3; } }
          else if (!on && !S.vole && S.p > 0 && S.q === 0) { if (S.p > 0.35) { S.vole = true; S.p0 = S.p; sons.file(); } else S.p = Math.max(0, S.p - dt); }
          if (S.vole) { S.q = Math.min(1, S.q + dt / (0.9 + S.p0 * 0.6) * (0.4 + S.p0 * 0.6)); S.p = Math.max(0, S.p - dt * S.p0 / 1.3); if (S.q >= 1 || S.p <= 0) { S.vole = false; if (S.q > 0.5) S.pret = true; else S.q = Math.max(S.q, 0.001); } }
        }
        else if (e === 'balance') { if (on) { S.p = Math.min(1, S.p + dt / 1.8); if ((S.bruit = (S.bruit || 0) - dt) <= 0 && S.p < 1) { sons.vent(); S.bruit = 0.3; } } if (S.p >= 1) S.pret = true; }
        else if (e === 'feuille' && S.vole) { var av = S.q; S.q = Math.min(1, S.q + dt / 2.6); if (av < 0.33 && S.q >= 0.33) sons.toc(); if (S.q >= 1) { S.vole = false; sons.tic(); S.pret = true; } }
        if (S.pret && !S.vu && !S.tenu) T.exp.vuMaintenant(S, d);
        return true;
      }
    };

    /* ───────── la soufflerie : l'aile qui porte ───────── */
    function profil(cx, cy, L, angle, forme) {
      var e = forme === 'bombee' ? 0.2 : 0.07, bas = forme === 'bombee' ? 0.02 : 0.05;
      return '<g transform="rotate(' + (-angle) + ' ' + n(cx) + ' ' + n(cy) + ')"><path d="M' + n(cx - L / 2) + ' ' + n(cy) + 'C' + n(cx - L / 2) + ' ' + n(cy - L * e * 1.5) + ' ' + n(cx - L * 0.1) + ' ' + n(cy - L * e * 1.4) + ' ' + n(cx + L / 2) + ' ' + n(cy) + 'C' + n(cx + L * 0.1) + ' ' + n(cy + L * bas) + ' ' + n(cx - L * 0.4) + ' ' + n(cy + L * bas * 1.6) + ' ' + n(cx - L / 2) + ' ' + n(cy) + 'z" fill="' + C.gris3 + '" stroke="' + C.gris2 + '" stroke-width="3.500" stroke-linejoin="round"/></g>';
    }
    T.aile = {
      init: function (d) { var S = A.debut(d); S.t = 0; S.haut = 0; return S; },
      vue: function (S, w, h, d) {
        var L = Math.min(w * 0.36, h * 0.6, 300), cx = w * 0.5, base = h * 0.56, P = A.portance(S.v, S.angle, S.forme), max = Math.max(190, d.poids + 30), ech = Math.min(h * 0.34, 170) / max;
        var porte = d.but === 'porte' && P > d.poids, cy = base - S.haut * Math.min(h * 0.12, 46), decroche = S.angle > A.AILE.decroche, s = '', i, k;
        var dev = ((S.forme === 'bombee' ? 0.3 : 0) + 0.1 * Math.min(S.angle, 15)) * (decroche ? 0.3 : 1);           // combien l'air est dévié vers le bas
        s += '<rect x="0" y="0" width="' + n(w) + '" height="' + n(h) + '" fill="#eaf6fd"/>';
        // les filets d'air : ils contournent l'aile et repartent vers le bas
        for (i = 0; i < 6; i++) {
          var y0 = h * 0.14 + i * h * 0.14, pres = 1 - Math.min(1, Math.abs(y0 - cy) / (h * 0.36)), dessus = y0 < cy, bosse = pres * L * (dessus ? -0.16 : 0.1), chute = dev * L * 0.2 * (0.3 + 0.7 * pres);
          var chemin = 'M0 ' + n(y0) + 'C' + n(cx - L * 0.9) + ' ' + n(y0) + ' ' + n(cx - L * 0.5) + ' ' + n(y0 + bosse) + ' ' + n(cx) + ' ' + n(y0 + bosse) + 'S' + n(cx + L * 0.8) + ' ' + n(y0 + chute) + ' ' + n(w) + ' ' + n(y0 + chute * 1.5);
          if (decroche && dessus && pres > 0.3) chemin = 'M0 ' + n(y0) + 'C' + n(cx - L * 0.9) + ' ' + n(y0) + ' ' + n(cx - L * 0.5) + ' ' + n(y0 + bosse) + ' ' + n(cx - L * 0.1) + ' ' + n(y0 + bosse) + 'q' + n(L * 0.16) + ' -14 ' + n(L * 0.24) + ' 8t' + n(L * 0.2) + ' -6t' + n(L * 0.2) + ' 10t' + n(L * 0.3) + ' -4';
          s += '<path d="' + chemin + '" fill="none" stroke="' + C.bleu + '" stroke-width="3" stroke-linecap="round" opacity="' + (S.v ? 0.75 : 0.25) + '" stroke-dasharray="14 10" stroke-dashoffset="' + n(-S.t * S.v * 26) + '"/>';
        }
        // le support, l'aile, les deux flèches
        s += '<path d="M' + n(cx) + ' ' + n(cy + 6) + 'V' + n(h) + '" stroke="' + C.gris2 + '" stroke-width="6"/><rect x="' + n(cx - 12) + '" y="' + n(base + L * 0.16) + '" width="24" height="' + n(h) + '" rx="4" fill="' + C.gris + '"/>';
        s += profil(cx, cy, L, S.angle, S.forme);
        if (P > 0) s += fl(cx - 22, cy - L * 0.08, cx - 22, cy - L * 0.08 - Math.max(18, P * ech), C.vert2, 9);
        s += tx(cx - 38, cy - Math.max(L * 0.3, Math.min(P * ech, cy - 44) * 0.6) - 4, 'Portance ' + A.nombre(P), 16, C.vert2, 'end', '#fff');
        if (d.but === 'porte') s += fl(cx + 22, cy + 10, cx + 22, cy + 10 + Math.max(14, d.poids * ech), C.rouge, 9) + tx(cx + 38, cy + 18 + Math.max(L * 0.14, Math.min(d.poids * ech, h - cy - 60) * 0.6), 'Poids ' + d.poids, 16, C.rouge2, 'start', '#fff');
        s += tx(w / 2, h - 10, decroche ? 'L\u2019aile décroche\u00a0!' : porte ? 'L\u2019aile se soulève\u00a0!' : d.but === 'porte' ? 'L\u2019aile reste posée' : '', 16, decroche ? C.rouge2 : porte ? C.vert2 : C.gris2, 'middle', '#fff');
        // le ventilateur
        for (k = 0; k < 3; k++) s += '<g transform="translate(22 ' + n(h * (0.26 + k * 0.24)) + ') rotate(' + n(S.t * S.v * 160 + k * 40) + ')"><path d="M0 0c-4-10 4-20 0-20c-8 0-6 12 0 20M0 0c10-4 20 4 20 0c0-8-12-6-20 0M0 0c4 10-4 20 0 20c8 0 6-12 0-20M0 0c-10 4-20-4-20 0c0 8 12 6 20 0" fill="' + C.gris2 + '"/><circle r="4" fill="' + C.encre + '"/></g>';
        return s;
      },
      bas: function (S, d) {
        var s = '';
        if (d.libre.v) s += reglage('v', 'Vent', S.v, S.v <= 0, S.v >= A.AILE.vmax);
        if (d.libre.angle) s += reglage('angle', 'Inclinaison', S.angle + '°', S.angle <= 0, S.angle >= 25);
        if (d.libre.forme) s += '<div class="formes" role="group" aria-label="Forme de l\u2019aile">' + A.AILE.formes.map(function (f) { return '<button type="button" class="forme' + (S.forme === f ? ' choisie' : '') + '" data-a="forme" data-v="' + f + '" aria-pressed="' + (S.forme === f) + '" aria-label="Aile ' + (f === 'plate' ? 'plate' : 'bombée') + '"><svg viewBox="0 0 100 40" aria-hidden="true">' + profil(50, 24, 84, 0, f) + '</svg><span>' + (f === 'plate' ? 'Plate' : 'Bombée') + '</span></button>'; }).join('') + '</div>';
        return '<div class="commandes reglages">' + s + valider() + '</div>';
      },
      action: function (S, a, v, d) {
        if (a === 'valider') { var r = A.juge(d, S); if (r.ok) gagne(d.mot); else oups(r.aide); return; }
        if (a === 'forme') { S.forme = v; sons.tic(); }
        else { var pas = a === 'plus' ? 1 : -1; if (v === 'v') S.v = borne(S.v + pas, 0, A.AILE.vmax); else S.angle = borne(S.angle + pas * 5, 0, 25); sons.tic(); if (v === 'v') sons.vent(); }
        majBas();
      },
      tic: function (S, dt, d) { S.t += dt; var veut = d.but === 'porte' && A.portance(S.v, S.angle, S.forme) > d.poids ? 1 : 0; S.haut += (veut - S.haut) * Math.min(1, dt * 4); return true; }
    };

    /* ───────── les quatre forces ───────── */
    T.forces = {
      init: function (d) { var S = A.debut(d); S.t = 0; S.dy = 0; S.vit = 1; return S; },
      vue: function (S, w, h, d) {
        var tp = Math.min(w * 0.3, h * 0.42, 210), cx = w / 2, cy = h * 0.5 - S.dy * h * 0.1, u = Math.min((h * 0.5 - tp * 0.2) / 9.5, (w * 0.5 - tp * 0.45) / 9.5, 24), s = nuages(w, h, -S.fond);
        var v = S.L > d.W ? 'monte' : S.L < d.W ? 'descend' : 'reste à la même hauteur', hh = S.T > d.D ? 'accélère' : S.T < d.D ? 'ralentit' : 'garde sa vitesse';
        s += '<g transform="rotate(' + n(-(S.L - d.W) * 2.5) + ' ' + n(cx) + ' ' + n(cy) + ')">' + im('avion', cx, cy, tp) + '</g>';
        s += fl(cx - 8, cy - tp * 0.14, cx - 8, cy - tp * 0.14 - S.L * u, C.vert2, 8) + fl(cx + 8, cy + tp * 0.14, cx + 8, cy + tp * 0.14 + d.W * u, C.rouge, 8) + fl(cx + tp * 0.44, cy - 6, cx + tp * 0.44 + S.T * u, cy - 6, C.bleu2, 8) + fl(cx - tp * 0.44, cy + 6, cx - tp * 0.44 - d.D * u, cy + 6, C.orange, 8);
        s += tx(cx - 22, cy - tp * 0.2 - S.L * u * 0.5, 'Portance ' + S.L, 14.5, C.vert2, 'end', '#fff') + tx(cx + 22, cy + tp * 0.24 + d.W * u * 0.5, 'Poids ' + d.W, 14.5, C.rouge2, 'start', '#fff') +
          tx(Math.min(w - 6, cx + tp * 0.44 + S.T * u), cy - 22, 'Poussée ' + S.T, 14.5, C.bleu2, 'end', '#fff') + tx(Math.max(6, cx - tp * 0.44 - d.D * u), cy + 34, 'Traînée ' + d.D, 14.5, '#b9721a', 'start', '#fff');
        s += '<rect x="' + n(w / 2 - Math.min(w * 0.48, 200)) + '" y="' + n(h - 34) + '" width="' + n(Math.min(w * 0.96, 400)) + '" height="28" rx="14" fill="#fff" opacity=".9"/>' + tx(w / 2, h - 14.5, 'L\u2019avion ' + v + ' et ' + hh + '.', w < 420 ? 13 : 15, C.encre);
        return s;
      },
      bas: function (S) { return '<div class="commandes reglages">' + reglage('L', 'Portance', S.L, S.L <= 1, S.L >= 9) + reglage('T', 'Poussée', S.T, S.T <= 1, S.T >= 9) + valider() + '</div>'; },
      action: function (S, a, v, d) {
        if (a === 'valider') { var r = A.juge(d, S); if (r.ok) gagne(d.mot); else oups(r.aide); return; }
        S[v] = borne(S[v] + (a === 'plus' ? 1 : -1), 1, 9); sons.tic(); majBas();
      },
      tic: function (S, dt, d) {
        S.t += dt; S.vit = borne(S.vit + (S.T - d.D) * dt * 0.25, 0.3, 3); S.fond = (S.fond || 0) + S.vit * dt * 60;
        S.dy += (borne(S.L - d.W, -2, 2) * 0.5 + Math.sin(S.t * 1.4) * 0.06 - S.dy) * Math.min(1, dt * 1.5); return true;
      }
    };

    /* ───────── lancer l'avion en papier ───────── */
    T.lancer = {
      init: function (d) { var S = A.debut(d); S.tv = 0; S.marques = []; S.pose = null; return S; },
      vue: function (S, w, h, d) {
        var LMAX = 15, m = Math.max(50, w * 0.075), ys = Math.min(h * 0.86, h - 44), e = Math.min((w - m - 10) / LMAX, (ys - 20) / 5.4), X = function (x) { return m + x * e; }, Y = function (y) { return ys - y * e; }, s = nuages(w, h * 0.6, 0) + sol(w, h, ys), i;
        var t = Math.max(38, e * 1.5), tp = Math.min(m * 1.05, Math.max(44, e * 1.5));
        // la zone verte ou le drapeau, la règle au sol
        if (!d.lire) {
          if (d.zone[1] > 50) s += '<rect x="' + n(X(d.zone[0])) + '" y="' + n(ys - 3) + '" width="' + n(w - X(d.zone[0])) + '" height="10" fill="' + C.vert + '"/><path d="M' + n(X(d.zone[0])) + ' ' + n(ys) + 'v' + n(-e * 1.3) + '" stroke="' + C.encre + '" stroke-width="3"/><path d="M' + n(X(d.zone[0])) + ' ' + n(ys - e * 1.3) + 'l' + n(e * 0.6) + ' ' + n(e * 0.2) + 'l' + n(-e * 0.6) + ' ' + n(e * 0.22) + 'z" fill="' + C.rouge + '"/>';
          else s += '<rect x="' + n(X(d.zone[0])) + '" y="' + n(ys - 5) + '" width="' + n((d.zone[1] - d.zone[0]) * e) + '" height="14" rx="4" fill="' + C.vert + '" stroke="' + C.vert2 + '" stroke-width="2"/>';
        }
        s += '<rect x="' + n(X(0)) + '" y="' + n(ys + 12) + '" width="' + n(LMAX * e) + '" height="' + n(Math.min(26, h - ys - 14)) + '" fill="' + C.jaune + '"/>';
        for (i = 0; i <= LMAX; i++) s += '<path d="M' + n(X(i)) + ' ' + n(ys + 12) + 'v8" stroke="' + C.encre + '" stroke-width="2"/>' + (e >= 30 || i % 2 === 0 ? tx(X(i), ys + 34, String(i), e >= 30 ? 13.5 : 12, C.encre) : '');
        S.marques.forEach(function (x) { s += '<path d="M' + n(X(x) - 5) + ' ' + n(ys - 5) + 'l10 10m0-10l-10 10" stroke="' + C.gris2 + '" stroke-width="2.500" stroke-linecap="round"/>'; });
        // Pilou, et la visée
        s += '<g transform="translate(' + n(X(0) - tp * 0.86) + ' ' + n(ys - tp) + ') scale(' + n(tp / 100) + ')">' + D.pilou('').replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</g>';
        var px = 0, py = A.PAPIER.h0, rot = -S.angle;
        if (S.vol) {
          var pts = S.vol.pts, f = Math.min(1, S.tv / S.vol.duree) * (pts.length - 1), k = Math.min(pts.length - 2, Math.floor(f)), a = pts[k], b = pts[k + 1];
          px = a[0] + (b[0] - a[0]) * (f - k); py = a[1] + (b[1] - a[1]) * (f - k); rot = S.tv >= S.vol.duree ? 0 : -Math.atan2(b[1] - a[1], b[0] - a[0]) * 180 / Math.PI;
          var trace = 'M' + n(X(0)) + ' ' + n(Y(A.PAPIER.h0)); for (i = 1; i <= k; i++) trace += 'L' + n(X(pts[i][0])) + ' ' + n(Y(pts[i][1]));
          s += '<path d="' + trace + '" fill="none" stroke="' + C.bleu2 + '" stroke-width="2.500" stroke-dasharray="4 7" stroke-linecap="round" opacity=".7"/>';
        } else {
          var ar = S.angle * Math.PI / 180, lg = e * (0.9 + S.force * 0.42);
          s += '<path d="M' + n(X(0)) + ' ' + n(Y(py)) + 'l' + n(Math.cos(ar) * lg) + ' ' + n(-Math.sin(ar) * lg) + '" stroke="' + C.rouge + '" stroke-width="4" stroke-dasharray="3 8" stroke-linecap="round"/>';
        }
        px = Math.min(px, LMAX + 0.3);
        s += im(d.modele, X(px) - (S.vol ? t * 0.46 : 0), Y(py) - (S.vol && S.tv >= S.vol.duree ? t * 0.06 : 0), t, { rot: rot });
        if (S.pose != null && !d.lire) s += tx(Math.min(w - 40, X(Math.min(S.pose, LMAX))), ys - 16 - (S.pose < 2 ? t * 0.5 : 0), A.nombre(S.pose, 1) + '\u00a0m', 16, C.encre, 'middle', '#fff');
        if (S.pose != null && d.lire) s += '<path d="M' + n(X(Math.min(S.pose, LMAX))) + ' ' + n(ys - 2) + 'v16" stroke="' + C.rouge + '" stroke-width="3.500" stroke-linecap="round"/>';
        s += tx(w - 10, 22, 'Modèle\u00a0: ' + A.PAPIER.modeles[d.modele].nom, 14.5, C.bleu2, 'end', '#fff');
        return s;
      },
      bas: function (S, d) {
        var opt = d.lire && S.pose != null && !S.vole ? A.optionsDistance(S.pose) : null;
        return '<div class="commandes reglages' + (opt ? ' avecReponses' : '') + '">' + reglage('angle', 'Angle', S.angle + '°', S.angle <= 0, S.angle >= 60) + reglage('force', 'Force', S.force, S.force <= 1, S.force >= 5) +
          bouton('lancer', null, 'Lancer l\u2019avion', D.p('lancer', 'ic'), 'rond grand lance') + (opt ? '<div class="reponses">' + opt.options.map(function (x) { return bouton('choix', x, x + ' mètres', '<span>' + x + '\u00a0m</span>', 'reponse'); }).join('') + '</div>' : '') + '</div>';
      },
      action: function (S, a, v, d) {
        if (S.vole) return;
        if (a === 'lancer') { if (S.pose != null) S.marques.push(S.pose); S.vol = A.vol(d.modele, S.angle, S.force); S.tv = 0; S.vole = true; S.pose = null; S.choix = null; sons.file(); majBas(); return; }
        if (a === 'choix') { S.choix = +v; var r = A.juge(d, S); if (r.ok) gagne(A.nombre(+v) + ' mètres. ' + d.mot); else oups(r.aide); return; }
        if (a !== 'plus' && a !== 'moins') return;
        var pas = a === 'plus' ? 1 : -1;
        if (v === 'angle') S.angle = borne(S.angle + pas * 10, 0, 60); else S.force = borne(S.force + pas, 1, 5);
        S.vol = null; if (S.pose != null) { S.marques.push(S.pose); S.pose = null; } sons.tic(); majBas();
      },
      tic: function (S, dt, d) {
        if (!S.vole) return false;
        S.tv += dt;
        if (S.tv >= S.vol.duree) {
          S.vole = false; S.tv = S.vol.duree; S.pose = S.vol.dist; sons.pose();
          if (d.lire) { var q = 'À combien de mètres s\u2019est-il posé\u00a0? Choisis le nombre le plus proche.'; ecrire(q); dire(q); majBas(); }
          else { var r = A.juge(d, S); if (r.ok) gagne(A.nombre(S.pose, 1) + ' mètres\u00a0! ' + d.mot); else oups(r.aide); }
        }
        return true;
      }
    };

    /* ───────── les parachutes ───────── */
    T.para = {
      init: function (d) { var S = A.debut(d); S.tc = 0; S.phase = 'haut'; return S; },
      vue: function (S, w, h, d) {
        var ys = h * 0.88, yh = h * 0.2, cols = d.ref ? [{ c: d.ref.c, t: d.ref.t, x: w * 0.3, fixe: true }, { c: d.c, t: S.t, x: w * 0.7, fixe: d.mode === 'pari' }] : [{ c: d.c, t: S.t, x: w * 0.5 }];
        var u = Math.min(w * (d.ref ? 0.2 : 0.3), h * 0.2, 150), s = nuages(w, h * 0.5, 0) + sol(w, h, ys), tch = Math.max(30, u * 0.3), i; yh = tch * 0.5 + u * 0.97 + 26;
        for (i = 0; i <= 20; i += 5) { var yy = ys - (i / 20) * (ys - yh - tch * 0.2); s += '<path d="M0 ' + n(yy) + 'h9" stroke="' + C.encre + '" stroke-width="2" opacity=".5"/>' + tx(12, yy + 4.5, i + '\u00a0m', 12.5, C.encre, 'start', '#fff'); }
        cols.forEach(function (k, i) {
          var v = A.vitesseChute(k.c, k.t), T0 = A.tempsChute(k.c, k.t), f = S.phase === 'haut' ? 0 : Math.min(1, S.tc / T0), y = yh + f * (ys - tch * 0.5 - yh), la = u * 0.27 * Math.sqrt(k.t), pose = f >= 1, casse = pose && d.but && d.but.vmax != null && v > d.but.vmax + 1e-9, charge = (k.c > 1 ? 'caisse' : 'oeuf');
          var ty = pose ? Math.min(y - tch * 0.2, ys - tch * 0.9) : y - tch * 0.5 - u * 0.34, corps = '';
          if (!pose) corps += '<path d="M' + n(k.x - la) + ' ' + n(ty) + 'L' + n(k.x) + ' ' + n(y - tch * 0.3) + 'L' + n(k.x + la) + ' ' + n(ty) + 'M' + n(k.x) + ' ' + n(ty) + 'V' + n(y - tch * 0.3) + '" fill="none" stroke="' + C.encre + '" stroke-width="1.800"/>';
          corps += pose ? '<path d="M' + n(k.x - la) + ' ' + n(ys - 3) + 'q' + n(la) + ' ' + n(-la * 0.28) + ' ' + n(la * 2) + ' 0z" fill="' + (i ? C.rouge : C.bleu) + '" opacity=".9" transform="translate(' + n(tch * 0.7) + ' 0)"/>'
            : '<path d="M' + n(k.x - la) + ' ' + n(ty) + 'C' + n(k.x - la) + ' ' + n(ty - la * 0.95) + ' ' + n(k.x + la) + ' ' + n(ty - la * 0.95) + ' ' + n(k.x + la) + ' ' + n(ty) + 'q' + n(-la / 2) + ' ' + n(-la * 0.2) + ' ' + n(-la) + ' 0q' + n(-la / 2) + ' ' + n(-la * 0.2) + ' ' + n(-la) + ' 0z" fill="' + (i || !d.ref ? C.rouge : C.bleu) + '" stroke="#fff" stroke-width="2"/>';
          corps += im(casse ? charge + (charge === 'oeuf' ? 'Casse' : 'Cassee') : charge, k.x, y, tch * (k.c > 1 ? 1.1 : 1)) + (k.c > 1 && !casse ? tx(k.x, y + 5, '×' + k.c, 14, '#fff') : '');
          s += d.mode === 'pari' && S.phase === 'haut' ? Zc('p' + i, 'le parachute ' + (i ? 'de droite' : 'de gauche') + ', ' + (k.t > cols[1 - i].t ? 'à grande toile' : 'à petite toile'), k.x, (ty - la * 0.6 + y + tch * 0.5) / 2, Math.max(la * 2, 60), y + tch * 0.5 - ty + la * 0.7, corps, 'objet carte' + (S.rep === i ? ' choisi' : '')) : corps;
          if (d.mode !== 'pari') {
            if (!pose) s += tx(k.x, ty - la * 0.75 - 8, k.t + (k.t > 1 ? ' carrés' : ' carré'), 13.5, C.encre, 'middle', '#fff');
            if (pose) s += tx(k.x, ys + Math.min(24, (h - ys) * 0.75), A.nombre(v, 1) + ' m/s', 15.5, casse ? C.rouge2 : C.encre, 'middle', '#fff');
          }
        });
        if (d.mode !== 'pari') { var Tm = A.tempsChute(d.c, S.t), tt = S.phase === 'haut' ? 0 : Math.min(S.tc, Tm); var hx = d.ref ? w / 2 : w - 52; s += '<rect x="' + n(hx - 40) + '" y="6" width="80" height="32" rx="16" fill="#fff" stroke="' + C.encre + '" stroke-width="2.500"/>' + tx(hx, 28, A.nombre(tt, 1) + '\u00a0s', 17, C.encre); }
        return s;
      },
      bas: function (S, d) {
        if (d.mode === 'pari') return '';
        return '<div class="commandes reglages">' + reglage('t', 'Toile', S.t, S.t <= 1, S.t >= 6) + bouton('lacher', null, 'Lâcher le parachute', D.p('lacher', 'ic'), 'rond grand') + '</div>';
      },
      tape: function (S, id, d) { if (d.mode !== 'pari' || S.phase !== 'haut') return; S.rep = +id.slice(1); S.phase = 'chute'; S.tc = 0; sons.lache(); },
      action: function (S, a, v) {
        if (S.phase === 'chute') return;
        if (a === 'lacher') { S.phase = 'chute'; S.tc = 0; sons.lache(); return; }
        S.t = borne(S.t + (a === 'plus' ? 1 : -1), 1, 6); S.phase = 'haut'; sons.tic(); majBas();
      },
      tic: function (S, dt, d) {
        if (S.phase !== 'chute') return false;
        S.tc += dt * 2.6;                             // le temps du chronomètre passe plus vite que le vrai, pour ne pas attendre
        var fin = Math.max(A.tempsChute(d.c, S.t), d.ref ? A.tempsChute(d.ref.c, d.ref.t) : 0);
        if (S.tc >= fin + 0.8) {
          S.phase = 'bas'; var r = A.juge(d, S), v = A.vitesseChute(d.c, S.t);
          if (r.ok) gagne(d.mode === 'pari' || d.but.egal ? d.mot : (d.but.tmin != null ? A.nombre(A.tempsChute(d.c, S.t), 1) + ' secondes. ' : A.nombre(v, 1) + ' mètres par seconde. ') + d.mot);
          else { oups(r.aide); if (d.mode === 'pari') { S.phase = 'haut'; S.rep = -1; } }
        }
        return true;
      }
    };

    /* ───────── le tableau des départs (en HTML) ───────── */
    T.tableau = {
      init: function (d) { return A.debut(d); },
      html: function (S, d) {
        var ligne = d.mode === 'ligne';
        return '<div class="tableau"><div class="entete"><b>Départs</b>' + (d.heure != null ? '<span class="horloge" aria-label="Il est ' + A.heure(d.heure) + '">' + A.heure(d.heure).replace(' h ', ':') + '</span>' : '') + '</div>' +
          '<div class="rang titres" aria-hidden="true"><span>Heure</span><span>Destination</span><span class="vol">Vol</span><span>Porte</span><span>État</span></div>' +
          d.vols.map(function (v, i) {
            var dedans = '<span class="h">' + A.heure(v.h) + '</span><span class="ville">' + esc(v.ville) + '</span><span class="vol">' + v.vol + '</span><span class="pte">' + v.porte + '</span><span class="etat ' + (v.retard ? 'retard' : 'ok') + '">' + (v.retard ? 'Retard ' + v.retard + '\u00a0min' : 'À l\u2019heure') + '</span>';
            return ligne ? '<button type="button" class="rang vrai' + (S.choix === i ? ' choisi' : '') + '" data-a="choix" data-v="' + i + '">' + dedans + '</button>' : '<div class="rang vrai">' + dedans + '</div>';
          }).join('') + '</div>';
      },
      bas: function (S, d) { return d.mode === 'options' ? '<div class="commandes">' + options(d) + '</div>' : ''; },
      action: function (S, a, v, d) { if (a !== 'choix') return; S.choix = +v; var r = A.juge(d, S); if (r.ok) gagne(d.mot); else oups(r.aide); }
    };

    /* ───────── face au vent ───────── */
    T.vent = {
      init: function (d) { var S = A.debut(d); S.t = 0; S.part = 0; return S; },
      vue: function (S, w, h, d) {
        var cx = w / 2, cy = h / 2, R = Math.min(w, h) * 0.5 - 8, L = R * 0.92, s = '<rect width="' + n(w) + '" height="' + n(h) + '" fill="' + C.herbe + '"/>', tA = Math.max(46, Math.min(R * 0.36, 84)), i, k;
        var vx = -Math.sin(d.vent * Math.PI / 180), vy = Math.cos(d.vent * Math.PI / 180);          // vers où va le vent
        d.pistes.forEach(function (p) { s += '<g transform="rotate(' + p + ' ' + n(cx) + ' ' + n(cy) + ')"><rect x="' + n(cx - tA * 0.42) + '" y="' + n(cy - L) + '" width="' + n(tA * 0.84) + '" height="' + n(L * 2) + '" rx="6" fill="' + C.piste + '"/><path d="M' + n(cx) + ' ' + n(cy - L + 14) + 'V' + n(cy + L - 14) + '" stroke="#fff" stroke-width="3" stroke-dasharray="14 12"/></g>'; });
        // le vent : des flèches qui traversent le terrain
        for (i = 0; i < 4; i++) for (k = 0; k < 2; k++) {
          var a = ((S.t * 0.22 + k / 2 + i * 0.13) % 1) - 0.5, lat = (i - 1.5) * R * 0.52, x = cx + vx * a * R * 2.1 - vy * lat, y = cy + vy * a * R * 2.1 + vx * lat;
          if (Math.abs(x - cx) < w / 2 - 20 && Math.abs(y - cy) < h / 2 - 20) s += '<g opacity="' + n(0.95 - Math.abs(a) * 1.1) + '">' + fl(x - vx * 26, y - vy * 26, x + vx * 26, y + vy * 26, '#fff', 7) + '</g>';
        }
        // la manche à air : elle pend du côté où va le vent
        var mr = Math.max(40, Math.min(58, Math.min(w, h) * 0.13)), mx = w > h ? cx - Math.min(w / 2 - mr - 8, R * 1.6) : cx - w / 2 + mr + 8, my = w > h ? cy - h / 2 + mr + 8 : cy - Math.min(h / 2 - mr - 8, R * 1.5);
        s += '<circle cx="' + n(mx) + '" cy="' + n(my) + '" r="' + n(mr) + '" fill="#fff" opacity=".9" stroke="' + C.herbe2 + '" stroke-width="3"/><g transform="translate(' + n(mx) + ' ' + n(my) + ') rotate(' + n(d.vent + 90 + Math.sin(S.t * 3) * 4) + ') scale(' + n(mr / 50) + ')"><path d="M-6 -15L38 -8V8L-6 15z" fill="' + C.rouge + '"/><path d="M6 -13.200l11 1.800v22.800l-11 1.800zM27 -9.800l11 1.800v16l-11 1.800z" fill="#fff"/><path d="M-6 -15L38 -8V8L-6 15z" fill="none" stroke="' + C.rouge2 + '" stroke-width="1.500"/></g><circle cx="' + n(mx) + '" cy="' + n(my) + '" r="5" fill="' + C.encre + '"/>' + tx(mx, my + mr - 6, 'vent', 13.5, C.encre, 'middle', '#fff');
        d.caps.forEach(function (cap, i) {
          var r = cap * Math.PI / 180, dx = Math.sin(r), dy = -Math.cos(r), av = S.choix === i && S.part ? S.part : 0, px = cx - dx * L * 0.74 + dx * av * L * 1.5, py = cy - dy * L * 0.74 + dy * av * L * 1.5, ech = 1 + av * 0.5;
          s += Zc('o' + i, 'l\u2019avion qui roule vers ' + ['le haut', 'le haut à droite', 'la droite', 'le bas à droite', 'le bas', 'le bas à gauche', 'la gauche', 'le haut à gauche'][Math.round(cap / 45) % 8], px, py, tA, tA, im('avionHaut', px, py, tA * ech, { coul: D.COULEURS[(i * 2 + 3) % 6], rot: cap - 90 }) + fl(px + dx * tA * 0.55, py + dy * tA * 0.55, px + dx * tA * 1.05, py + dy * tA * 1.05, C.jaune, 5), 'objet');
        });
        return s;
      },
      tape: function (S, id, d) { if (id.charAt(0) !== 'o') return; S.choix = +id.slice(1); var r = A.juge(d, S); if (r.ok) { S.part = 0.001; sons.file(); gagne(d.mot); } else oups(r.aide); },
      tic: function (S, dt) { S.t += dt; if (S.part) S.part = Math.min(1, S.part + dt * 0.7); return true; }
    };

    return T;
  };
})(typeof window !== 'undefined' ? window : globalThis);
