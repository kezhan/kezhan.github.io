// Le phare et les ombres : le dessin et les gestes des défis ajoutés par annees.js. Même contrat que scenes.js : dessine, poignees, prise, glisse, lache, etat…
// etat() peut dire deux choses de plus à jeu.js : progres (ce geste a servi, ce n'est pas un essai raté) et faux (le texte d'une aide à montrer tout de suite).
(function () {
  'use strict';
  var L = window.Lum, D = window.Defis, S = window.Scenes, O = S.outils, TAU = Math.PI * 2;
  function borne(v, a, b) { return v < a ? a : v > b ? b : v; }
  function sombre(c, vue) { O.table(c, vue); }

  /* ================================================================== la lampe dans le noir */
  S.chercher = function (defi, env) {
    var R = 118, ici = { x: 500, y: 345 }, vus = {}, progres = false, guide = -1, lot = defi.poses.length ? defi.poses : defi.betes.slice(0, 4).map(function (b, i) { return { b: b, x: defi.places[i * 2 + (i > 1 ? -1 : 0)][0], y: defi.places[i * 2 + (i > 1 ? -1 : 0)][1] }; });
    var memoire = {}, E = 0.62;
    function pied(p) { return p.y + 62; }
    function cherche() { lot.forEach(function (p, i) { if (!vus[i] && Math.hypot(p.x - ici.x, p.y - ici.y) < 78) { vus[i] = 1; progres = true; } }); }
    function combien() { return Object.keys(vus).length; }
    return {
      dessine: function (c, vue) {
        O.fond(c, vue, memoire, 'chambre', function (o) {
          var w = vue.x1 - vue.x0 + 4, k; o.fillStyle = '#5b6bb5'; o.fillRect(vue.x0 - 2, vue.y0 - 2, w, vue.y1 - vue.y0 + 4);
          o.fillStyle = '#6a7ac4'; for (k = Math.floor(vue.x0 / 120) * 120; k < vue.x1; k += 120) o.fillRect(k, vue.y0 - 2, 60, vue.y1 - vue.y0 + 4);
          [310, 515].forEach(function (y) { o.fillStyle = '#8a5a3c'; o.fillRect(vue.x0 - 2, y, w, 20); o.fillStyle = '#6b4226'; o.fillRect(vue.x0 - 2, y + 14, w, 8); });
          o.fillStyle = '#3c2a58'; o.fillRect(vue.x0 - 2, 575, w, Math.max(30, vue.y1 - 573));
        });
        lot.forEach(function (p) { O.objetCouleur(c, p.b, p.x, pied(p), E); });
        // la nuit, percée d'un rond de lumière
        c.save(); c.beginPath(); c.rect(vue.x0 - 2, vue.y0 - 2, vue.x1 - vue.x0 + 4, vue.y1 - vue.y0 + 4); c.arc(ici.x, ici.y, R, 0, TAU, true); c.fillStyle = 'rgba(5,7,24,.985)'; c.fill();
        var g = c.createRadialGradient(ici.x, ici.y, R * 0.55, ici.x, ici.y, R + 1); g.addColorStop(0, 'rgba(5,7,24,0)'); g.addColorStop(1, 'rgba(5,7,24,.9)'); c.fillStyle = g; O.disque(c, ici.x, ici.y, R + 1); c.fill(); c.restore();
        O.halo(c, ici.x, ici.y, R, '255,226,150', 0.32);
        lot.forEach(function (p, i) { if (!vus[i]) return; O.halo(c, p.x, p.y, 120, '255,215,106', 0.4); O.objetCouleur(c, p.b, p.x, pied(p), E, '#ffd76a'); });
        if (guide >= 0 && !vus[guide]) { c.save(); c.setLineDash([10, 9]); c.strokeStyle = '#7ef0c4'; c.lineWidth = 5; O.disque(c, lot[guide].x, lot[guide].y, 84); c.stroke(); c.restore(); }
        var a = Math.atan2(ici.y - 640, ici.x - 500), lx = 500 + Math.cos(a) * 60, ly = 640 + Math.sin(a) * 60, d = Math.hypot(ici.x - lx, ici.y - ly), q = Math.asin(borne(R * 0.92 / d, 0, 1));
        c.save(); c.globalCompositeOperation = 'lighter'; c.fillStyle = 'rgba(255,226,150,.1)'; c.beginPath(); c.moveTo(lx, ly); c.lineTo(lx + Math.cos(a - q) * d * Math.cos(q), ly + Math.sin(a - q) * d * Math.cos(q)); c.lineTo(lx + Math.cos(a + q) * d * Math.cos(q), ly + Math.sin(a + q) * d * Math.cos(q)); c.closePath(); c.fill(); c.restore();
        O.torche(c, lx, ly, a * 180 / Math.PI);
        // quatre places à remplir : on voit combien il en reste, sans lire
        lot.forEach(function (p, i) { var x = 500 + (i - 1.5) * 76; c.fillStyle = vus[i] ? '#fff4dc' : 'rgba(20,26,69,.9)'; c.strokeStyle = vus[i] ? '#ffd76a' : '#55609f'; c.lineWidth = 4; O.disque(c, x, 52, 31); c.fill(); c.stroke(); if (vus[i]) O.objetCouleur(c, p.b, x, 75, 0.29); else O.texte(c, vue, '?', x, 52, { t: 30, c: '#8c97d6' }); });
      },
      poignees: function () { return [{ id: 0, x: ici.x, y: ici.y, r: 3000 }]; },
      prise: function () { progres = false; guide = -1; },
      glisse: function (id, x, y) { ici = { x: borne(x, 20, 980), y: borne(y, 110, 560) }; cherche(); },
      lache: function () {}, pousse: function (s) { var n = Math.round((ici.x - 100) / 80) + Math.round((ici.y - 240) / 100) * 11 + s; n = (n + 33) % 33; ici = { x: 100 + (n % 11) * 80, y: 240 + Math.floor(n / 11) * 100 }; cherche(); },
      etat: function () { return { gagne: combien() === lot.length, aide: 'defaut', progres: progres }; },
      montre: function () { guide = lot.findIndex(function (p, i) { return !vus[i]; }); }, cache: function () { guide = -1; },
      lire: function () { return { suite: lot.filter(function (p, i) { return !vus[i]; }).map(function (p) { return [p.x, p.y]; }), ici: [ici.x, ici.y] }; }
    };
  };

  /* ================================================================== les caisses sur le chemin du rayon */
  S.caisses = function (defi, env) {
    var w = defi.caisse[0], h = defi.caisse[1], lieux = defi.caisses.map(function (p) { return p.slice(); }), r, sel = 0, dx = 0, dy = 0, avant = 9, guide = false, progres = false, memoire = {};
    function calc() { r = D.regles.caisses(defi, lieux); } calc();
    function caisse(c, x, y, vif) {
      var X = x - w / 2, Y = y - h / 2; c.fillStyle = 'rgba(0,0,0,.4)'; O.rrect(c, X + 5, Y + 9, w, h, 8); c.fill();
      c.fillStyle = vif ? '#e0a865' : '#c98d4f'; O.rrect(c, X, Y, w, h, 8); c.fill(); c.strokeStyle = '#7a4d26'; c.lineWidth = 9; c.beginPath(); c.moveTo(X + 14, Y + h - 14); c.lineTo(X + w - 14, Y + 14); c.stroke();
      c.lineWidth = 8; O.rrect(c, X + 6, Y + 6, w - 12, h - 12, 5); c.stroke(); c.strokeStyle = vif ? '#ffd76a' : 'rgba(255,255,255,.22)'; c.lineWidth = vif ? 5 : 2; O.rrect(c, X, Y, w, h, 8); c.stroke();
    }
    return {
      dessine: function (c, vue) {
        O.fond(c, vue, memoire, 'caisses', function (o) { sombre(o, vue); });
        O.rayon(c, r.points.map(function (p) { return [p.x, p.y]; }), '255,206,110', 1.5);
        var b = r.points[r.points.length - 1]; if (!r.cible) O.halo(c, b.x, b.y, 44, '255,214,130', 0.7);
        O.torche(c, defi.lampe.x, defi.lampe.y, defi.lampe.a); O.plumeEtLanterne(c, defi.cible, r.cible ? 1 : 0, 1, vue);
        lieux.forEach(function (p, k) { caisse(c, p[0], p[1], k === sel && env.actif); });
        if (guide) lieux.forEach(function (p) { if (Math.abs(p[1] - defi.lampe.y) > h / 2) return; c.fillStyle = '#7ef0c4'; O.fleche(c, p[0], p[1] - h / 2 - 34, -Math.PI / 2, 22); O.fleche(c, p[0], p[1] + h / 2 + 34, Math.PI / 2, 22); });
      },
      poignees: function () { return lieux.map(function (p, k) { return { id: k, x: p[0], y: p[1], r: 76 }; }); },
      prise: function (id, x, y) { sel = id; dx = x - lieux[id][0]; dy = y - lieux[id][1]; avant = r.genent; progres = false; guide = false; },
      glisse: function (id, x, y) { lieux[id] = [borne(x - dx, 60, 940), borne(y - dy, 66, 534)]; calc(); progres = r.genent < avant; },
      lache: function () {}, suivant: function () { sel = (sel + 1) % lieux.length; }, pousse: function (s) { lieux[sel][1] = borne(lieux[sel][1] - s * 22, 66, 534); calc(); },
      etat: function () { return { gagne: r.cible, aide: 'defaut', progres: progres }; },
      montre: function () { guide = true; }, cache: function () { guide = false; },
      lire: function () { return { lieux: lieux.map(function (p) { return p.slice(); }), y: defi.lampe.y, h: h }; }
    };
  };

  /* ================================================================== glisser chaque chose à sa place : sur son ombre, ou dans la bonne boîte */
  var CHOSES = {
    soleil: function (c) { c.strokeStyle = '#ffb52e'; c.lineWidth = 7; c.lineCap = 'round'; for (var k = 0; k < 10; k++) { var a = k * TAU / 10; c.beginPath(); c.moveTo(Math.cos(a) * 36, Math.sin(a) * 36); c.lineTo(Math.cos(a) * 48, Math.sin(a) * 48); c.stroke(); } c.fillStyle = '#ffd24d'; O.disque(c, 0, 0, 29); c.fill(); },
    lune: function (c) { c.fillStyle = '#e9e4d2'; O.disque(c, 0, 0, 40); c.fill(); c.fillStyle = '#cbc4ae'; [[-14, -12, 9], [12, 6, 12], [-10, 18, 6], [16, -20, 5]].forEach(function (p) { O.disque(c, p[0], p[1], p[2]); c.fill(); }); },
    etoile: function (c) { c.fillStyle = '#ffe58a'; O.etoile(c, 0, 2, 44); c.fill(); c.strokeStyle = '#f0b93a'; c.lineWidth = 4; c.lineJoin = 'round'; c.stroke(); },
    bougie: function (c, vue, eteinte) { c.fillStyle = '#e8604f'; O.rrect(c, -14, -4, 28, 50, 5); c.fill(); c.fillStyle = '#ff9485'; c.fillRect(-9, 2, 6, 40); c.strokeStyle = '#3a2a3f'; c.lineWidth = 4; c.beginPath(); c.moveTo(0, -4); c.lineTo(0, -14); c.stroke(); c.fillStyle = '#ffb52e'; c.beginPath(); c.moveTo(0, -50); c.quadraticCurveTo(20, -22, 0, -10); c.quadraticCurveTo(-20, -22, 0, -50); c.fill(); c.fillStyle = '#fff3b8'; c.beginPath(); c.moveTo(0, -36); c.quadraticCurveTo(10, -20, 0, -13); c.quadraticCurveTo(-10, -20, 0, -36); c.fill(); },
    luciole: function (c) { c.fillStyle = 'rgba(200,255,90,.35)'; O.disque(c, 20, 10, 27); c.fill(); c.fillStyle = '#d6ff5c'; O.ovale(c, 18, 8, 19, 13, 0.3); c.fill(); c.fillStyle = '#4a3a2c'; O.ovale(c, -8, -2, 24, 13, 0.3); c.fill(); c.fillStyle = '#c2543a'; O.disque(c, -31, -10, 11); c.fill(); c.strokeStyle = '#4a3a2c'; c.lineWidth = 3.5; c.lineCap = 'round'; [[-36, -19, -46, -32], [-28, -20, -30, -36], [-16, 8, -22, 20], [-4, 12, -8, 24], [6, 15, 4, 27]].forEach(function (p) { c.beginPath(); c.moveTo(p[0], p[1]); c.lineTo(p[2], p[3]); c.stroke(); }); c.fillStyle = 'rgba(255,255,255,.55)'; O.ovale(c, 2, -18, 20, 9, 0.5); c.fill(); },
    miroir: function (c) { c.strokeStyle = '#a8703a'; c.lineWidth = 11; c.lineCap = 'round'; c.beginPath(); c.moveTo(0, 26); c.lineTo(0, 48); c.stroke(); c.fillStyle = '#a8703a'; O.ovale(c, 0, -10, 31, 38); c.fill(); c.fillStyle = '#cfe4f7'; O.ovale(c, 0, -10, 24, 31); c.fill(); c.strokeStyle = '#fff'; c.lineWidth = 5; c.beginPath(); c.moveTo(-12, 0); c.lineTo(6, -28); c.moveTo(0, 8); c.lineTo(12, -12); c.stroke(); },
    reflecteur: function (c) { c.fillStyle = '#5a6070'; O.rrect(c, -7, 24, 14, 24, 3); c.fill(); c.fillStyle = '#8f1f2b'; O.disque(c, 0, -6, 37); c.fill(); c.fillStyle = '#d8394a'; O.disque(c, 0, -6, 31); c.fill(); c.strokeStyle = 'rgba(255,255,255,.35)'; c.lineWidth = 2.5; for (var k = -2; k <= 2; k++) { c.beginPath(); c.moveTo(k * 11, -32 + Math.abs(k) * 4); c.lineTo(k * 11, 20 - Math.abs(k) * 4); c.moveTo(-26 + Math.abs(k) * 4, -6 + k * 11); c.lineTo(26 - Math.abs(k) * 4, -6 + k * 11); c.stroke(); } },
    livre: function (c) { c.fillStyle = '#2f6fb5'; O.rrect(c, -46, -28, 92, 62, 6); c.fill(); c.fillStyle = '#fffaf0'; O.chemin(c, [[-40, -30], [-3, -22], [-3, 28], [-40, 22]], true); c.fill(); O.chemin(c, [[40, -30], [3, -22], [3, 28], [40, 22]], true); c.fill(); c.strokeStyle = '#8c97b8'; c.lineWidth = 3; [-14, -3, 8].forEach(function (y) { c.beginPath(); c.moveTo(-34, y - 2); c.lineTo(-9, y + 3); c.moveTo(34, y - 2); c.lineTo(9, y + 3); c.stroke(); }); }
  };
  S.ranger = function (defi, env) {
    var omb = defi.mode === 'ombres', n = defi.choses.length, pas = omb ? 215 : 152, pris = {}, ou = [], sel = 0, dx = 0, dy = 0, progres = false, faux = '', guide = false, memoire = {}, rangs = {};
    function maison(i) { return [500 + (i - (n - 1) / 2) * pas, omb ? 497 : 505]; }
    var cibles = omb ? defi.cibles.map(function (q, i) { return { q: q, x: 500 + (i - (n - 1) / 2) * pas, y: 190, w: 196, h: 250 }; }) : defi.boites.map(function (b, i) { return { q: b[0], nom: b[1], x: i ? 745 : 255, y: 215, w: 450, h: 330 }; });
    defi.choses.forEach(function (x, i) { ou[i] = maison(i); });
    function fait() { return Object.keys(pris).length === n; }
    function chose(c, vue, i, x, y, gros) {
      if (omb) { var q = defi.choses[i], b = L.etendue(D.silhouette(q)); O.objetCouleur(c, q, x - (b.z0 + b.z1) / 2 * 0.95, y + (b.y1 - b.y0) / 2 * 0.95, 0.95, gros ? '#ffd76a' : '#0a0e28'); return; }
      c.fillStyle = gros ? '#fff4dc' : '#dfe6fb'; c.strokeStyle = gros ? '#ffd76a' : '#55609f'; c.lineWidth = 5; O.disque(c, x, y, 66); c.fill(); c.stroke(); c.save(); c.translate(x, y); CHOSES[defi.choses[i]](c, vue); c.restore();
    }
    function pose(i, k) {
      var t = cibles[k]; if (D.regles.ranger(defi, defi.choses[i]) !== t.q) { faux = (defi.aides[defi.choses[i]] || 'Ce n’est pas la même forme. ' + D.FORMES[defi.choses[i]].indice); ou[i] = maison(i); return; }
      pris[i] = 1; progres = true; var m = rangs[k] = (rangs[k] || 0) + 1; ou[i] = omb ? [t.x, t.y + 8] : [t.x + ((m - 1) % 3 - 1) * 140, t.y + (m > 3 ? 90 : 0) + 25];
    }
    return {
      dessine: function (c, vue) {
        O.fond(c, vue, memoire, 'ranger', function (o) {
          sombre(o, vue);
          if (omb) { var x = cibles[0].x - 118, w = cibles[n - 1].x - cibles[0].x + 236, g = o.createRadialGradient(500, 190, 40, 500, 190, 560); g.addColorStop(0, '#fff6d8'); g.addColorStop(1, '#d3ac74'); o.fillStyle = '#6b4226'; O.rrect(o, x - 12, 34, w + 24, 322, 14); o.fill(); o.fillStyle = g; O.rrect(o, x, 46, w, 298, 8); o.fill(); }
          else cibles.forEach(function (t, k) { o.fillStyle = k ? '#232c63' : '#4b4422'; o.strokeStyle = k ? '#8fa0ea' : '#ffd76a'; o.lineWidth = 6; O.rrect(o, t.x - t.w / 2, t.y - t.h / 2, t.w, t.h, 24); o.fill(); o.stroke(); });
        });
        cibles.forEach(function (t) {
          if (omb) { var b = L.etendue(D.silhouette(t.q)), e = 1.12; c.fillStyle = '#2b2036'; D.silhouette(t.q).forEach(function (p) { O.chemin(c, p.map(function (q) { return [t.x + (q[0] - (b.z0 + b.z1) / 2) * e, t.y + 8 + (b.y1 - b.y0) / 2 * e - q[1] * e]; }), true); c.fill(); }); }
          else O.texte(c, vue, t.nom, t.x, t.y - 120, { t: 42, c: t.q === 'source' ? '#ffe79a' : '#d5dcff' });
        });
        if (guide) { var j = defi.choses.findIndex(function (x, i) { return !pris[i]; }), t = cibles.filter(function (q) { return q.q === D.regles.ranger(defi, defi.choses[j]); })[0]; c.save(); c.setLineDash([12, 10]); c.strokeStyle = '#7ef0c4'; c.lineWidth = 6; O.rrect(c, t.x - t.w / 2 + 4, t.y - t.h / 2 + 4, t.w - 8, t.h - 8, 18); c.stroke(); O.disque(c, ou[j][0], ou[j][1], 84); c.stroke(); c.restore(); }
        defi.choses.forEach(function (q, i) { if (i !== sel || !env.actif) chose(c, vue, i, ou[i][0], ou[i][1], !!pris[i]); });
        if (env.actif) chose(c, vue, sel, ou[sel][0], ou[sel][1], true);
      },
      poignees: function () { return ou.map(function (p, i) { return { id: i, x: p[0], y: p[1], r: 84 }; }).filter(function (p) { return !pris[p.id]; }); },
      prise: function (id, x, y) { sel = id; dx = x - ou[id][0]; dy = y - ou[id][1]; progres = false; faux = ''; guide = false; },
      glisse: function (id, x, y) { ou[id] = [borne(x - dx, 60, 940), borne(y - dy, 50, 550)]; },
      lache: function (id) { var p = ou[id], k = cibles.findIndex(function (t) { return Math.abs(p[0] - t.x) < t.w / 2 && Math.abs(p[1] - t.y) < t.h / 2 + 14; }); if (k >= 0) pose(id, k); else ou[id] = maison(id); },
      suivant: function () { for (var k = 0; k < n; k++) { sel = (sel + 1) % n; if (!pris[sel]) return; } },
      pousse: function (s) { progres = false; faux = ''; if (pris[sel]) this.suivant(); var l = cibles.map(function (t, k) { return k; }).filter(function (k) { return !omb || !rangs[k]; }); pose(sel, l[s < 0 ? 0 : l.length - 1]); },
      etat: function () { return { gagne: fait(), aide: 'defaut', progres: progres, faux: faux }; },
      montre: function () { guide = !fait(); }, cache: function () { guide = false; faux = ''; },
      lire: function () { return { choses: defi.choses.map(function (q, i) { var k = cibles.findIndex(function (t) { return t.q === D.regles.ranger(defi, q); }), f = cibles[(k + 1) % cibles.length]; return { fait: !!pris[i], x: ou[i][0], y: ou[i][1], va: [cibles[k].x, cibles[k].y], faux: [f.x, f.y] }; }) }; }
    };
  };

  /* ================================================================== les plaques percées */
  S.trous = function (defi, env) {
    var hauts = defi.hauts.slice(), sel = 0, dy = 0, r, guide = -1, avant = 0, progres = false, memoire = {}, l = defi.lampe;
    function passe() { var k = 0; while (k < hauts.length && Math.abs(hauts[k] - D.ligne(defi, defi.plaques[k])) < defi.trou) k++; return k; }
    function calc() { r = D.regles.trous(defi, hauts); } calc();
    function prise(k) { return hauts[k] + 92 < 560 ? hauts[k] + 92 : hauts[k] - 92; }
    return {
      reglable: true,
      dessine: function (c, vue) {
        O.fond(c, vue, memoire, 'trous', function (o) { sombre(o, vue); });
        // un pinceau de lumière entre deux plaques : il s'élargit, et sa tache montre où mettre le trou suivant
        var xs = [l.x].concat(defi.plaques, [1000]); c.save(); c.globalCompositeOperation = 'lighter';
        r.pinceaux.forEach(function (p, k) {
          if (!p) return; var x0 = xs[k], x1 = xs[k + 1], a = k ? p[0] : -1.2, b = k ? p[1] : 1.2, g = c.createRadialGradient(l.x, l.y, 10, l.x, l.y, 900); g.addColorStop(0, 'rgba(255,226,140,' + (k ? 0.85 : 0.45) + ')'); g.addColorStop(1, 'rgba(255,206,110,' + (k ? 0.6 : 0.12) + ')'); c.fillStyle = g;
          O.chemin(c, [[x0, l.y + a * (x0 - l.x)], [x1, l.y + a * (x1 - l.x)], [x1, l.y + b * (x1 - l.x)], [x0, l.y + b * (x0 - l.x)]], true); c.fill();
        }); c.restore();
        defi.plaques.forEach(function (x, k) {
          var y = hauts[k], vif = k === sel && env.actif, col = vif ? '#ffd76a' : '#8fa0ea', t = defi.trou, haut = Math.min(vue.y0, 0) - 10, bas = Math.max(vue.y1, 600) + 10;
          c.fillStyle = 'rgba(0,0,0,.4)'; c.fillRect(x - 5, haut, 18, bas - haut); c.fillStyle = '#39438a'; c.fillRect(x - 9, haut, 18, y - t - haut); c.fillRect(x - 9, y + t, 18, bas - y - t); c.fillStyle = col; c.fillRect(x - 13, y - t - 8, 26, 8); c.fillRect(x - 13, y + t, 26, 8);
          var p = prise(k); c.fillStyle = col; O.disque(c, x, p, 27); c.fill(); c.fillStyle = '#141a45'; O.fleche(c, x, p - 9, -Math.PI / 2, 10); O.fleche(c, x, p + 9, Math.PI / 2, 10);
          if (guide === k) { c.save(); c.setLineDash([9, 8]); c.strokeStyle = '#7ef0c4'; c.lineWidth = 6; O.disque(c, x, D.ligne(defi, x), t + 12); c.stroke(); c.restore(); }
        });
        O.halo(c, l.x, l.y, 110, '255,236,170', 0.8); O.lanterne(c, l.x, l.y, 38, 1); O.plumeEtLanterne(c, defi.cible, r.gagne ? 1 : 0, 1, vue);
        if (r.gagne) { c.save(); c.setLineDash([12, 9]); c.strokeStyle = '#fff'; c.lineWidth = 3; O.chemin(c, [[l.x + 40, D.ligne(defi, l.x + 40)], [defi.cible.x - 40, D.ligne(defi, defi.cible.x - 40)]]); c.stroke(); c.restore(); }
      },
      poignees: function () { return hauts.map(function (y, k) { return { id: k, x: defi.plaques[k], y: prise(k), r: 70 }; }).concat(hauts.map(function (y, k) { return { id: k, x: defi.plaques[k], y: y, r: 70 }; })); },
      prise: function (id, x, y) { sel = id; dy = y - hauts[id]; avant = passe(); progres = false; guide = -1; },
      glisse: function (id, x, y) { hauts[id] = borne(y - dy, 90, 470); calc(); progres = passe() > avant; },
      lache: function (id) { var d = D.ligne(defi, defi.plaques[id]); if (Math.abs(hauts[id] - d) < defi.trou * 0.95 && !r.gagne) { hauts[id] = (hauts[id] + d) / 2; calc(); } },
      pousse: function (s) { hauts[sel] = borne(hauts[sel] - s * 5, 90, 470); calc(); }, suivant: function () { sel = (sel + 1) % hauts.length; },
      etat: function () { return { gagne: r.gagne, aide: 'defaut', progres: progres }; },
      montre: function () { guide = passe(); sel = Math.min(guide, hauts.length - 1); }, cache: function () { guide = -1; },
      lire: function () { return { hauts: hauts.slice(), buts: defi.plaques.map(function (x) { return D.ligne(defi, x); }), x: defi.plaques, prises: hauts.map(function (y, k) { return prise(k); }) }; }
    };
  };

  /* ================================================================== l'image dans le miroir, sur un quadrillage */
  S.symetrie = function (defi, env) {
    var G = D.GRILLE, n = 0, p = defi.depart.slice(), libre = null, guide = false, dx = 0, dy = 0, memoire = {};
    function ecran(q) { return [G.x + q[0] * G.pas, G.y + q[1] * G.pas]; }
    function regle() { return D.regles.symetrie(defi.etapes[n].axe, defi.etapes[n].objet, p); }
    function bougie(c, vue, q, a, pale) { var e = Array.isArray(q) ? ecran(q) : [q.x, q.y]; c.save(); c.translate(e[0], e[1]); c.fillStyle = pale ? 'rgba(143,208,255,.3)' : 'rgba(255,215,106,.25)'; c.strokeStyle = pale ? '#8fd0ff' : '#ffd76a'; c.lineWidth = 4; if (pale) c.setLineDash([9, 7]); O.disque(c, 0, 0, 40); c.fill(); c.stroke(); c.setLineDash([]); c.rotate(a || 0); c.scale(0.62, 0.62); if (pale) c.globalAlpha = 0.75; CHOSES.bougie(c, vue); c.restore(); }
    // l'image est dessinée comme le miroir la montre : retournée de haut en bas dans l'eau, couchée dans le miroir penché
    var TOURNE = { debout: 0, couche: Math.PI, penche: -Math.PI / 2 };
    return {
      dessine: function (c, vue) {
        var e = defi.etapes[n], x1 = G.x + G.nx * G.pas, y1 = G.y + G.ny * G.pas, k;
        O.fond(c, vue, memoire, 'quadrillage', function (o) { sombre(o, vue); o.strokeStyle = 'rgba(150,170,240,.34)'; o.lineWidth = 1.6; for (k = 0; k <= G.nx; k++) { o.beginPath(); o.moveTo(G.x + k * G.pas, G.y); o.lineTo(G.x + k * G.pas, y1); o.stroke(); } for (k = 0; k <= G.ny; k++) { o.beginPath(); o.moveTo(G.x, G.y + k * G.pas); o.lineTo(x1, G.y + k * G.pas); o.stroke(); } });
        var m = e.axe === 'debout' ? [[500, 76], [500, 524]] : e.axe === 'couche' ? [[76, 300], [924, 300]] : [[282, 82], [718, 518]];
        c.save(); c.lineCap = 'round'; [['rgba(150,215,255,.25)', 24], ['#8fa7d4', 12], ['#f4faff', 5]].forEach(function (w) { c.strokeStyle = w[0]; c.lineWidth = w[1]; O.chemin(c, m); c.stroke(); }); c.restore();
        var s = regle(), juste = ecran(s.juste), o = ecran(e.objet);
        if (guide || s.gagne && !libre) { c.save(); c.setLineDash([8, 8]); c.lineWidth = 4; c.strokeStyle = '#7ef0c4'; O.chemin(c, s.gagne ? [o, juste] : [o, [(o[0] + juste[0]) / 2, (o[1] + juste[1]) / 2]]); c.stroke(); c.restore(); }
        bougie(c, vue, e.objet, 0, false); bougie(c, vue, libre || p, TOURNE[e.axe], true);
      },
      poignees: function () { var e = ecran(p); return [{ id: 0, x: e[0], y: e[1], r: 70 }]; },
      prise: function (id, x, y) { var e = ecran(p); dx = x - e[0]; dy = y - e[1]; guide = false; },
      glisse: function (id, x, y) { libre = { x: borne(x - dx, G.x, G.x + G.nx * G.pas), y: borne(y - dy, G.y, G.y + G.ny * G.pas) }; p = [Math.round((libre.x - G.x) / G.pas), Math.round((libre.y - G.y) / G.pas)]; },
      lache: function () { libre = null; }, pousse: function (s) { var k = (p[1] * 17 + p[0] + s + 153) % 153; p = [k % 17, Math.floor(k / 17)]; },
      etape: function (k) { n = k; p = D.coinSym(defi.etapes[n].axe, defi.etapes[n].objet); libre = null; guide = false; },
      etat: function () { return { gagne: !libre && regle().gagne, aide: defi.etapes[n].axe }; },
      montre: function () { guide = true; }, cache: function () { guide = false; },
      lire: function () { return { ici: ecran(p), but: ecran(regle().juste) }; }
    };
  };

  /* ================================================================== la chambre noire */
  S.stenope = function (defi, env) {
    var n = 0, e = defi.depart, XT = 640, Y = 300, K = defi.px, tenu = false, dx = 0, guide = false, memoire = {}, bouge = false;
    function r() { return D.regles.stenope(defi, n, e); }
    function montre() { return !defi.etapes[n].cache || !tenu && bouge; }
    function flamme(c, x, y, h) { c.save(); c.translate(x, y); var k = h / 96; c.scale(k, k); CHOSES.bougie(c); c.restore(); }
    function mesure(c, vue, x0, x1, y, s, vif) { c.strokeStyle = c.fillStyle = vif ? '#ffd76a' : '#fff4dc'; c.lineWidth = 2.5; c.beginPath(); c.moveTo(x0, y); c.lineTo(x1, y); c.stroke(); O.fleche(c, x1, y, 0, 8); O.fleche(c, x0, y, Math.PI, 8); O.texte(c, vue, s, (x0 + x1) / 2, y, { t: 25, fond: vif ? '#ffd76a' : 'rgba(9,12,36,.95)', c: vif ? '#141a45' : '#fff4dc' }); }
    return {
      reglable: true,
      dessine: function (c, vue) {
        var t = defi.etapes[n], h = defi.bougie * K, xb = XT - t.D * K, x = XT + e * K, v = r(), hi = v.image * K;
        O.fond(c, vue, memoire, 'noire', function (o) { sombre(o, vue); });
        c.fillStyle = '#05071a'; O.rrect(c, XT, 120, 306, 360, 10); c.fill(); c.strokeStyle = '#a8703a'; c.lineWidth = 14; c.beginPath(); c.moveTo(XT, Y - 7); c.lineTo(XT, 120); c.lineTo(946, 120); c.lineTo(946, 480); c.lineTo(XT, 480); c.lineTo(XT, Y + 7); c.stroke();
        if (montre()) { O.rayon(c, [[xb, Y - h / 2], [x, Y + hi / 2]], '255,160,120', 0.8); O.rayon(c, [[xb, Y + h / 2], [x, Y - hi / 2]], '130,200,255', 0.8); }
        flamme(c, xb, Y, h); O.texte(c, vue, defi.bougie + ' cm', xb, Y - h / 2 - 30, { t: 25 });
        c.fillStyle = tenu ? '#ffd76a' : '#dfe6fb'; c.fillRect(x - 5, 142, 10, 316); c.fillStyle = tenu ? '#ffd76a' : '#8fa0ea'; O.disque(c, x, 520, 29); c.fill(); c.fillRect(x - 4, 458, 8, 40); c.fillStyle = '#141a45'; O.fleche(c, x + 9, 520, 0, 11); O.fleche(c, x - 9, 520, Math.PI, 11);
        if (montre()) { c.save(); c.translate(x, Y); c.scale(1, -1); flamme(c, 0, 0, Math.max(12, hi)); c.restore(); O.texte(c, vue, String(Math.round(v.image * 10) / 10).replace('.', ',') + ' cm', x, 92, { t: 27, fond: v.gagne ? '#7ef0c4' : '#fff4dc', c: '#141a45' }); } else O.texte(c, vue, '?', x, 92, { t: 30, fond: '#fff4dc', c: '#141a45' });
        mesure(c, vue, xb, XT - 8, 440, t.D + ' cm'); mesure(c, vue, XT + 8, Math.max(XT + 20, x - 7), 420, e + ' cm', true);
        if (guide) { var j = XT + v.juste * K; c.save(); c.setLineDash([10, 9]); c.strokeStyle = '#7ef0c4'; c.lineWidth = 6; c.beginPath(); c.moveTo(j, 142); c.lineTo(j, 458); c.stroke(); c.restore(); }
      },
      poignees: function () { var x = XT + e * K; return [{ id: 0, x: x, y: 520, r: 80 }, { id: 0, x: x, y: Y, r: 90 }]; },
      prise: function (id, x) { dx = x - (XT + e * K); tenu = true; guide = false; },
      glisse: function (id, x) { e = borne(Math.round((x - dx - XT) / K), 3, 40); bouge = true; },
      lache: function () { tenu = false; }, pousse: function (s) { e = borne(e + s, 3, 40); bouge = true; },
      etape: function (k) { n = k; bouge = false; guide = false; if (r().gagne) e = e > 20 ? 8 : 34; },
      etat: function () { var v = r(); return { gagne: v.gagne && !(defi.etapes[n].cache && tenu), aide: v.ecart < 0 ? 'petit' : 'grand' }; },
      montre: function () { guide = true; }, cache: function () { guide = false; },
      lire: function () { return { ici: [XT + e * K, 520], but: [XT + r().juste * K, 520] }; }
    };
  };
})();
