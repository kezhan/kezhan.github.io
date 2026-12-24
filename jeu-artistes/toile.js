// L'atelier des artistes : la toile. Une œuvre est une liste de gestes (outil, couleur, taille, points), sur une feuille
// de 1000 × 750. On la redessine à volonté : c'est ce qui permet d'annuler, de garder l'œuvre et de la retoucher.
(function () {
  'use strict';
  var X = window.ARTISTES_DESSINS, L = 1000, H = 750, K = 1.2, T = {};
  T.L = L; T.H = H;
  T.couleurs = {
    rouge: ['#e23d3d', 'rouge'], orange: ['#f58a1f', 'orange'], jaune: ['#ffd92e', 'jaune'], vert: ['#3aa655', 'vert'], vertclair: ['#9bd84e', 'vert clair'],
    bleuciel: ['#1aa0e0', 'bleu ciel'], bleu: ['#2a4fb8', 'bleu'], violet: ['#8a4fc7', 'violet'], rose: ['#f27aa8', 'rose'], brun: ['#8a5a36', 'marron'],
    noir: ['#26222b', 'noir'], blanc: ['#ffffff', 'blanc']
  };
  T.fonds = { blanc: '#fffdf6', creme: '#f6e7c8', ciel: '#cfeaf7', nuit: '#232c63', rose: '#f9d5dd', vert: '#d5ecc8' };
  T.outils = { pinceau: 'Pinceau', points: 'Petits points', tache: 'Éponge', traits: 'Petits traits', tampon: 'Tampon', papier: 'Papier découpé', gomme: 'Gomme' };
  T.tailles = [14, 26, 44];
  function hex(c) { return (T.couleurs[c] || [c])[0]; }
  function alea(n) { var x = Math.sin(n * 127.1 + 311.7) * 43758.5453; return x - Math.floor(x); }
  var chemins = {};
  function chemin(d) { return chemins[d] || (chemins[d] = new Path2D(d)); }

  // ---------- les décors : ce qui est déjà peint sur la feuille (sous), le guide (par-dessus, jamais gardé), les zones ----------
  function dansEllipse(x, y, cx, cy, rx, ry) { var a = (x - cx) / rx, b = (y - cy) / ry; return a * a + b * b <= 1; }
  T.decors = {
    arbre: {
      fond: 'ciel',
      sous: function (c) {
        c.fillStyle = '#b9e2a0'; c.beginPath(); c.moveTo(0, 600); c.quadraticCurveTo(500, 540, 1000, 600); c.lineTo(1000, 750); c.lineTo(0, 750); c.fill();
        c.fillStyle = '#8a5a36'; c.beginPath(); c.moveTo(455, 640); c.quadraticCurveTo(485, 500, 470, 380); c.lineTo(530, 380); c.quadraticCurveTo(515, 500, 545, 640); c.fill();
        c.strokeStyle = '#8a5a36'; c.lineWidth = 22; c.lineCap = 'round'; c.beginPath(); c.moveTo(500, 400); c.lineTo(400, 300); c.moveTo(500, 400); c.lineTo(600, 290); c.moveTo(500, 400); c.lineTo(500, 250); c.stroke();
        c.fillStyle = '#ffd92e'; c.beginPath(); c.arc(860, 120, 60, 0, 7); c.fill();
      },
      guide: '<ellipse cx="500" cy="270" rx="290" ry="215" fill="rgba(255,255,255,.28)" stroke="#fff" stroke-width="6" stroke-dasharray="18 14"/>',
      guides: { herbe: '<path d="M10 610q490-70 980 0v130H10z" fill="rgba(255,255,255,.28)" stroke="#fff" stroke-width="6" stroke-dasharray="18 14"/>' },
      zone: function (x, y) { return dansEllipse(x, y, 500, 270, 300, 225) ? 'feuillage' : y > 575 ? 'herbe' : ''; }
    },
    colline: {
      fond: 'blanc',
      sous: function (c) {
        c.strokeStyle = '#b9ad94'; c.lineWidth = 4; c.setLineDash([14, 10]);
        c.beginPath(); c.moveTo(0, 430); c.quadraticCurveTo(300, 330, 560, 420); c.quadraticCurveTo(800, 480, 1000, 400); c.stroke(); c.setLineDash([]);
        c.fillStyle = '#7a4b2c'; c.fillRect(742, 300, 22, 150); c.fillStyle = '#2f6f3a'; c.beginPath(); c.arc(753, 250, 86, 0, 7); c.fill();
        c.fillStyle = '#c9412f'; c.beginPath(); c.moveTo(180, 330); c.lineTo(260, 270); c.lineTo(340, 330); c.fill(); c.fillStyle = '#f3ead2'; c.fillRect(196, 330, 128, 78);
      },
      guide: '<g font-size="34" font-weight="800" fill="#8a7a5c" text-anchor="middle" opacity=".8"><text x="500" y="90">le ciel du soir</text><text x="500" y="640">le pré</text></g>',
      zone: function (x, y) { return y > 445 ? 'pre' : (y < 330 && !dansEllipse(x, y, 753, 250, 96, 96) && !(x > 170 && x < 350 && y > 260) ? 'ciel' : ''); }
    },
    papillon: {
      fond: 'creme',
      sous: function (c) {
        c.save(); c.scale(2.5, 2.5); c.fillStyle = '#fff'; c.strokeStyle = '#2b2540'; c.lineWidth = 2.2; c.lineJoin = 'round';
        [0, 1].forEach(function (z) { [0, 1].forEach(function (cote) { c.save(); if (cote) { c.translate(400, 0); c.scale(-1, 1); } c.fill(chemin(X.papillon.zones[z].d)); c.stroke(chemin(X.papillon.zones[z].d)); c.restore(); }); });
        c.restore();
      },
      dessus: function (c) {
        c.save(); c.scale(2.5, 2.5); c.fillStyle = '#2b2540'; c.strokeStyle = '#2b2540'; c.lineWidth = 3.5; c.lineCap = 'round';
        c.beginPath(); c.ellipse(200, 150, 11, 62, 0, 0, 7); c.fill(); c.beginPath(); c.arc(200, 80, 14, 0, 7); c.fill();
        c.beginPath(); c.moveTo(194, 70); c.quadraticCurveTo(186, 44, 168, 40); c.moveTo(206, 70); c.quadraticCurveTo(214, 44, 232, 40); c.stroke(); c.restore();
      },
      guide: '<path d="M500 20v710" stroke="#2b2540" stroke-width="4" stroke-dasharray="14 14" opacity=".4"/>',
      zone: function () { return ''; }
    }
  };

  // ---------- dessiner un geste ----------
  function unGeste(c, op, fond) {
    var p = op.p, n = p.length / 2, s = op.s, i, x, y, a, k, d;
    c.globalAlpha = 1; c.fillStyle = c.strokeStyle = op.t === 'gomme' ? fond : hex(op.c); c.lineCap = c.lineJoin = 'round';
    if (op.t === 'pinceau' || op.t === 'gomme') {
      c.lineWidth = s;
      if (n === 1) { c.beginPath(); c.arc(p[0], p[1], s / 2, 0, 7); c.fill(); return; }
      c.beginPath(); c.moveTo(p[0], p[1]);
      for (i = 1; i < n - 1; i++) c.quadraticCurveTo(p[i * 2], p[i * 2 + 1], (p[i * 2] + p[i * 2 + 2]) / 2, (p[i * 2 + 1] + p[i * 2 + 3]) / 2);
      c.lineTo(p[n * 2 - 2], p[n * 2 - 1]); c.stroke();
    } else if (op.t === 'points') {
      for (i = 0; i < n; i++) { c.beginPath(); c.arc(p[i * 2], p[i * 2 + 1], s * (0.44 + 0.14 * alea(p[i * 2] + i * 7.3)), 0, 7); c.fill(); }
    } else if (op.t === 'tache') {
      for (i = 0; i < n; i++) for (k = 0; k < 3; k++) {
        a = alea(p[i * 2] * 3.1 + p[i * 2 + 1] + k * 17) * 6.283; d = alea(p[i * 2 + 1] * 2.3 + k * 5 + i) * s * 0.55;
        c.globalAlpha = 0.2; c.beginPath(); c.arc(p[i * 2] + Math.cos(a) * d, p[i * 2 + 1] + Math.sin(a) * d, s * (0.5 + 0.45 * alea(i * 3.7 + k)), 0, 7); c.fill();
      }
      c.globalAlpha = 1;
    } else if (op.t === 'traits') {
      c.lineWidth = Math.max(4, s * 0.4);
      for (i = 0; i < n; i++) {
        x = p[i * 2]; y = p[i * 2 + 1];
        a = n > 1 ? Math.atan2(p[Math.min(n - 1, i + 1) * 2 + 1] - p[Math.max(0, i - 1) * 2 + 1], p[Math.min(n - 1, i + 1) * 2] - p[Math.max(0, i - 1) * 2]) : -1.1;
        a += (alea(x + y * 1.7 + i) - 0.5) * 0.7; d = s * (0.9 + 0.5 * alea(i * 5.1 + x));
        c.beginPath(); c.moveTo(x - Math.cos(a) * d, y - Math.sin(a) * d); c.lineTo(x + Math.cos(a) * d, y + Math.sin(a) * d); c.stroke();
      }
    } else if (op.t === 'tampon' || op.t === 'papier') {
      var f = op.t === 'tampon' ? X.formes[op.g] : X.papiers[op.g], e = op.t === 'tampon' ? s / 26 * 1.5 : s / 26 * 2.6;
      if (!f) return;
      c.save(); c.translate(p[0], p[1]); c.rotate(op.r || 0); c.scale(e, e);
      if (op.t === 'papier') { c.save(); c.translate(2.5, 3.5); c.fillStyle = 'rgba(0,0,0,.16)'; c.fill(chemin(f.d)); c.restore(); } else c.globalAlpha = 0.92;
      c.fill(chemin(f.d)); c.restore(); c.globalAlpha = 1;
    }
  }
  function geste(c, op, fond) {
    unGeste(c, op, fond);
    if (op.m) { c.save(); c.translate(L, 0); c.scale(-1, 1); unGeste(c, op, fond); c.restore(); }
  }
  // une œuvre entière dans un canvas de n'importe quelle taille
  // o : { f: fond, d: décor, o: gestes }  ou bien { k: 'g', g: grille, cc: couleurs } pour une composition géométrique
  T.rendre = function (cv, o, jusqua) {
    var c = cv.getContext('2d'), e = cv.width / L, dec = T.decors[o.d], fond = T.fonds[o.f] || T.fonds.blanc, i, n;
    c.setTransform(e, 0, 0, e, 0, 0);
    if (o.k === 'g') { T.grille(c, o.g, o.cc); return; }
    c.fillStyle = fond; c.fillRect(0, 0, L, H);
    if (dec && dec.sous) dec.sous(c);
    n = jusqua == null ? (o.o || []).length : jusqua;
    for (i = 0; i < n; i++) geste(c, o.o[i], fond);
    if (dec && dec.dessus) dec.dessus(c);
  };
  // combien de marques répondent à un filtre (pour les buts d'une mission)
  T.compter = function (o, but) {
    var dec = T.decors[o.d], n = 0, coul = {};
    (o.o || []).forEach(function (op) {
      if (op.t === 'gomme' || (but.outil && op.t !== but.outil)) return;
      var p = op.p, i, k = 0, parPoint = op.t === 'points' || op.t === 'traits' || op.t === 'tache';
      for (i = 0; i < p.length; i += 2) if (!but.zone || (dec && dec.zone(p[i], p[i + 1]) === but.zone)) k++;
      if (!parPoint) k = k ? 1 : 0;
      n += k; if (k) coul[op.c] = (coul[op.c] || 0) + k;
    });
    return { n: n, coul: coul };
  };

  // ---------- la toile où l'on peint ----------
  // opt : { oeuvre, miroir, surChange(), surGeste(op) }
  T.creer = function (hote, opt) {
    opt = opt || {};
    var cv = document.createElement('canvas'), base = document.createElement('canvas'), c = cv.getContext('2d'), viseur = document.createElement('i'), guide = document.createElement('div');
    var o = opt.oeuvre || { d: '', o: [] }, moi = { oeuvre: o, outil: 'pinceau', couleur: 'rouge', taille: 1, forme: 'etoile', papier: 'galet', miroir: !!opt.miroir, max: 420 };
    var cours = null, id = null, attente = false, corbeille = null, kx = L / 2, ky = H / 2;
    cv.width = base.width = L * K; cv.height = base.height = H * K; cv.className = 'toile'; cv.tabIndex = 0;
    cv.setAttribute('role', 'img'); cv.setAttribute('aria-label', 'La toile. Au clavier : les flèches déplacent le pinceau, Espace pose une touche de peinture.');
    viseur.className = 'viseur'; guide.className = 'guide';
    hote.appendChild(cv); hote.appendChild(guide); hote.appendChild(viseur);
    function fond() { return T.fonds[o.f] || T.fonds.blanc; }
    function refaire() { T.rendre(base, o); c.setTransform(1, 0, 0, 1, 0, 0); c.drawImage(base, 0, 0); }
    function peindre() {
      attente = false; c.setTransform(1, 0, 0, 1, 0, 0); c.drawImage(base, 0, 0);
      if (cours) { c.setTransform(K, 0, 0, K, 0, 0); geste(c, cours, fond()); var d = T.decors[o.d]; if (d && d.dessus) d.dessus(c); }
    }
    function demander() { if (!attente) { attente = true; requestAnimationFrame(peindre); } }
    function point(ev) { var r = cv.getBoundingClientRect(); return [Math.round(Math.max(0, Math.min(L, (ev.clientX - r.left) / r.width * L))), Math.round(Math.max(0, Math.min(H, (ev.clientY - r.top) / r.height * H)))]; }
    function pas() { var s = T.tailles[moi.taille]; return moi.outil === 'points' ? s * 1.25 : moi.outil === 'traits' ? s * 1.1 : moi.outil === 'tache' ? s * 0.6 : 5; }
    function total() { return o.o.reduce(function (n, op) { return n + op.p.length; }, 0); }
    function commencer(pt) {
      if (total() > 9000) { if (opt.surPlein) opt.surPlein(); return false; }
      var t = moi.outil, op = { t: t, c: moi.couleur, s: T.tailles[moi.taille], p: [pt[0], pt[1]] };
      if (t === 'tampon') { op.g = moi.forme; op.r = +((alea(pt[0] + pt[1] * 3 + o.o.length) - 0.5) * 0.5).toFixed(2); }
      if (t === 'papier') { op.g = moi.papier; op.r = +((alea(pt[0] * 2 + pt[1] + o.o.length) - 0.5) * 1.6).toFixed(2); }
      if (moi.miroir) op.m = 1;
      cours = op; corbeille = null; demander(); return true;
    }
    function continuer(pt) {
      if (!cours) return; var p = cours.p, n = p.length;
      if (cours.t === 'tampon' || cours.t === 'papier') { p[0] = pt[0]; p[1] = pt[1]; demander(); return; }   // on le fait glisser avant de le lâcher
      var dx = pt[0] - p[n - 2], dy = pt[1] - p[n - 1], d = Math.sqrt(dx * dx + dy * dy), e = pas(), k;
      if (d < e) return;
      if (cours.t === 'pinceau' || cours.t === 'gomme') p.push(pt[0], pt[1]);
      else for (k = 1; k <= Math.floor(d / e); k++) p.push(Math.round(p[n - 2] + dx * k * e / d), Math.round(p[n - 1] + dy * k * e / d));
      if (p.length > moi.max * 2) { var suite = { t: cours.t, c: cours.c, s: cours.s, p: p.slice(-2) }; if (cours.m) suite.m = 1; finir(true); cours = suite; }
      demander();
    }
    function finir(muet) {
      if (!cours) return; var op = cours; cours = null; o.o.push(op);
      var b = base.getContext('2d'), d = T.decors[o.d]; b.setTransform(K, 0, 0, K, 0, 0); geste(b, op, fond()); if (d && d.dessus) d.dessus(b);
      demander(); if (opt.surGeste && !muet) opt.surGeste(op); if (opt.surChange) opt.surChange();
    }
    cv.addEventListener('pointerdown', function (ev) {
      if (ev.button || id !== null || moi.gele) return;
      ev.preventDefault(); if (!commencer(point(ev))) return;
      id = ev.pointerId; try { cv.setPointerCapture(id); } catch (e) { /* vieux navigateur */ }
      if (opt.surDebut) opt.surDebut(moi.outil);
    });
    cv.addEventListener('pointermove', function (ev) {
      if (ev.pointerId !== id) return;
      var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : null; if (!l || !l.length) l = [ev];
      l.forEach(function (e) { continuer(point(e)); });
    });
    function lacher(ev) { if (ev.pointerId !== id) return; id = null; finir(); }
    cv.addEventListener('pointerup', lacher); cv.addEventListener('pointercancel', lacher);
    cv.addEventListener('touchstart', function (ev) { ev.preventDefault(); }, { passive: false });
    // au clavier : un viseur que les flèches déplacent
    function viser() { viseur.style.left = kx / L * 100 + '%'; viseur.style.top = ky / H * 100 + '%'; }
    cv.addEventListener('keydown', function (ev) {
      var d = { ArrowLeft: [-40, 0], ArrowRight: [40, 0], ArrowUp: [0, -40], ArrowDown: [0, 40] }[ev.key];
      if (d) { kx = Math.max(20, Math.min(L - 20, kx + d[0])); ky = Math.max(20, Math.min(H - 20, ky + d[1])); viser(); ev.preventDefault(); }
      else if ((ev.key === ' ' || ev.key === 'Enter') && !moi.gele) { if (commencer([kx, ky])) { finir(); if (opt.surDebut) opt.surDebut(moi.outil); } ev.preventDefault(); }
    });
    viser();
    moi.el = cv;
    moi.annuler = function () {
      if (corbeille) { o.o = corbeille; corbeille = null; } else if (o.o.length) o.o.pop(); else return false;
      refaire(); if (opt.surChange) opt.surChange(); return true;
    };
    moi.vider = function () { if (!o.o.length) return false; corbeille = o.o; o.o = []; refaire(); if (opt.surChange) opt.surChange(); return true; };
    moi.fond = function (f) { o.f = f; refaire(); };
    moi.guide = function (h) { guide.innerHTML = h ? '<svg viewBox="0 0 1000 750" aria-hidden="true">' + h + '</svg>' : ''; };
    moi.refaire = refaire;
    moi.poser = function (x, y) { if (commencer([x, y])) finir(); };   // pour les essais
    var dec = T.decors[o.d]; if (dec && dec.fond && !o.f) o.f = dec.fond;
    moi.guide(dec && dec.guide);
    refaire();
    return moi;
  };

  // ---------- abstraction géométrique : des grilles de rectangles (unités : 12 × 9) ----------
  T.grilles = [
    [[0, 0, 3, 4], [3, 0, 6, 2], [9, 0, 3, 3], [3, 2, 4, 5], [7, 2, 2, 3], [9, 3, 3, 4], [0, 4, 3, 5], [7, 5, 2, 4], [3, 7, 4, 2], [9, 7, 3, 2]],
    [[0, 0, 5, 3], [5, 0, 3, 5], [8, 0, 4, 2], [8, 2, 4, 4], [0, 3, 2, 6], [2, 3, 3, 4], [5, 5, 3, 4], [2, 7, 3, 2], [8, 6, 2, 3], [10, 6, 2, 3]],
    [[0, 0, 2, 5], [2, 0, 5, 3], [7, 0, 5, 4], [2, 3, 3, 4], [5, 3, 2, 3], [7, 4, 2, 2], [9, 4, 3, 3], [0, 5, 2, 4], [2, 7, 3, 2], [5, 6, 4, 3], [9, 7, 3, 2]]
  ];
  T.voisins = function (g) {
    var r = T.grilles[g], v = [], i, j, a, b;
    function recouvre(a0, a1, b0, b1) { return Math.min(a1, b1) - Math.max(a0, b0) > 0; }
    for (i = 0; i < r.length; i++) for (j = i + 1; j < r.length; j++) {
      a = r[i]; b = r[j];
      if (((a[0] + a[2] === b[0] || b[0] + b[2] === a[0]) && recouvre(a[1], a[1] + a[3], b[1], b[1] + b[3])) || ((a[1] + a[3] === b[1] || b[1] + b[3] === a[1]) && recouvre(a[0], a[0] + a[2], b[0], b[0] + b[2]))) v.push([i, j]);
    }
    return v;
  };
  T.grille = function (c, g, cc) {
    var u = L / 12;
    c.fillStyle = '#fffdf6'; c.fillRect(0, 0, L, H);
    T.grilles[g].forEach(function (r, i) { c.fillStyle = cc && cc[i] ? hex(cc[i]) : '#fffdf6'; c.fillRect(r[0] * u, r[1] * u, r[2] * u, r[3] * u); });
    c.strokeStyle = '#17141c'; c.lineWidth = 16; c.lineJoin = 'miter';
    T.grilles[g].forEach(function (r) { c.strokeRect(r[0] * u, r[1] * u, r[2] * u, r[3] * u); });
    c.strokeRect(8, 8, L - 16, H - 16);
  };

  // ---------- quatre manières de peindre le même sujet (7 ans : reconnaître un style) ----------
  // Le sujet est d'abord peint en aplats ; les autres styles reprennent ses couleurs, point par point.
  var SUJETS = {
    arbre: function (c) {
      c.fillStyle = '#9fd4ee'; c.fillRect(0, 0, 400, 300); c.fillStyle = '#ffd22e'; rond(c, 320, 60, 30);
      c.fillStyle = '#3f8fd0'; c.fillRect(0, 170, 400, 60); c.fillStyle = '#5fb24a'; c.fillRect(0, 222, 400, 78);
      c.fillStyle = '#6b4226'; c.fillRect(128, 130, 26, 120); c.fillStyle = '#2f7f3a'; rond(c, 141, 100, 66); rond(c, 96, 136, 36); rond(c, 188, 136, 36);
      c.fillStyle = '#e2453c'; rond(c, 300, 262, 13); rond(c, 250, 276, 11); rond(c, 340, 280, 10);
    },
    bateau: function (c) {
      c.fillStyle = '#f7c98a'; c.fillRect(0, 0, 400, 150); c.fillStyle = '#f2693a'; rond(c, 290, 110, 36);
      c.fillStyle = '#2d6fb8'; c.fillRect(0, 150, 400, 150); c.fillStyle = '#4f9bd6'; c.fillRect(0, 150, 400, 26);
      c.fillStyle = '#b02a2a'; c.beginPath(); c.moveTo(90, 196); c.lineTo(250, 196); c.lineTo(222, 240); c.lineTo(116, 240); c.fill();
      c.fillStyle = '#fffaf0'; c.beginPath(); c.moveTo(172, 60); c.lineTo(240, 184); c.lineTo(172, 184); c.fill();
      c.fillStyle = '#ffd22e'; c.beginPath(); c.moveTo(160, 84); c.lineTo(160, 184); c.lineTo(104, 184); c.fill();
    },
    maison: function (c) {
      c.fillStyle = '#bfe3f2'; c.fillRect(0, 0, 400, 300); c.fillStyle = '#7fbf5a'; c.fillRect(0, 206, 400, 94);
      c.fillStyle = '#f4ead0'; c.fillRect(120, 120, 160, 110); c.fillStyle = '#c9412f'; c.beginPath(); c.moveTo(100, 124); c.lineTo(200, 50); c.lineTo(300, 124); c.fill();
      c.fillStyle = '#5a7fc0'; c.fillRect(140, 146, 40, 40); c.fillRect(226, 146, 40, 40); c.fillStyle = '#7a4b2c'; c.fillRect(184, 172, 34, 58);
      c.fillStyle = '#2f7f3a'; rond(c, 54, 150, 44); c.fillStyle = '#6b4226'; c.fillRect(46, 180, 16, 60);
      c.fillStyle = '#f2c230'; rond(c, 346, 250, 14); rond(c, 314, 268, 12); c.fillStyle = '#fff'; c.beginPath(); c.ellipse(320, 60, 44, 18, 0, 0, 7); c.fill();
    },
    fleurs: function (c) {
      c.fillStyle = '#f1dfb8'; c.fillRect(0, 0, 400, 300); c.fillStyle = '#9a5f3a'; c.fillRect(0, 226, 400, 74);
      c.fillStyle = '#2f6fb8'; c.beginPath(); c.moveTo(160, 150); c.lineTo(240, 150); c.lineTo(256, 250); c.lineTo(144, 250); c.fill();
      c.strokeStyle = '#2f7f3a'; c.lineWidth = 8; [[200, 150, 200, 70], [186, 150, 140, 90], [214, 150, 262, 86]].forEach(function (l) { c.beginPath(); c.moveTo(l[0], l[1]); c.lineTo(l[2], l[3]); c.stroke(); });
      c.fillStyle = '#e2453c'; rond(c, 200, 62, 30); c.fillStyle = '#f2c230'; rond(c, 134, 84, 28); c.fillStyle = '#e86aa0'; rond(c, 268, 80, 28);
      c.fillStyle = '#c8cf3c'; rond(c, 320, 240, 20);
    }
  };
  function rond(c, x, y, r) { c.beginPath(); c.arc(x, y, r, 0, 7); c.fill(); }
  function hasard(g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; }
  T.sujets = Object.keys(SUJETS);
  T.styles = {
    pointillisme: { n: 'Pointillisme', quoi: 'De petits points de couleur, posés côte à côte.' },
    impressionnisme: { n: 'Impressionnisme', quoi: 'Des touches rapides : on voit les coups de pinceau.' },
    decoupes: { n: 'Papiers découpés', quoi: 'De grandes formes unies, découpées et collées.' },
    geometrique: { n: 'Abstraction géométrique', quoi: 'Des lignes droites et des rectangles : on ne reconnaît rien, exprès.' }
  };
  T.styler = function (cv, style, sujet, graine) {
    var c = cv.getContext('2d'), e = cv.width / 400, r = hasard((graine || 1) + 3), src = document.createElement('canvas'), s, img, x, y, i, k, t;
    function ton(x, y, jeu) { var j = (Math.min(299, Math.max(0, y | 0)) * 400 + Math.min(399, Math.max(0, x | 0))) * 4; return 'rgb(' + [0, 1, 2].map(function (q) { return Math.max(0, Math.min(255, Math.round(img[j + q] + (r() - 0.5) * jeu))); }).join(',') + ')'; }
    c.setTransform(e, 0, 0, e, 0, 0);
    if (style === 'geometrique') {
      c.save(); c.scale(0.4, 0.4); var g = Math.floor(r() * T.grilles.length), cc = [], pal = ['rouge', 'jaune', 'bleu'], v = T.voisins(g);
      T.grilles[g].forEach(function (_, i) { var ch = r() < 0.5 ? '' : pal[Math.floor(r() * 3)]; if (ch && v.some(function (p) { return (p[0] === i && cc[p[1]] === ch) || (p[1] === i && cc[p[0]] === ch); })) ch = ''; cc[i] = ch; });
      if (!cc.some(Boolean)) cc[0] = 'rouge';
      T.grille(c, g, cc); c.restore(); return;
    }
    src.width = 400; src.height = 300; s = src.getContext('2d'); SUJETS[sujet](s);
    if (style === 'decoupes') {   // les aplats, avec un léger décalage des formes comme des papiers posés
      c.drawImage(src, 0, 0); c.strokeStyle = 'rgba(255,255,255,.5)'; c.lineWidth = 10; c.strokeRect(0, 0, 400, 300); return;
    }
    img = s.getImageData(0, 0, 400, 300).data;
    if (style === 'pointillisme') {
      c.fillStyle = '#f7f0dc'; c.fillRect(0, 0, 400, 300);
      for (y = 3; y < 300; y += 6.2) for (x = 3 + ((y / 6.2 | 0) % 2) * 3; x < 400; x += 6.2) { c.fillStyle = ton(x, y, 90); rond(c, x + (r() - 0.5) * 2, y + (r() - 0.5) * 2, 2.7); }
    } else {
      c.drawImage(src, 0, 0);
      for (i = 0; i < 2600; i++) {
        x = r() * 400; y = r() * 300; t = (y > 150 ? 0 : -0.5) + (r() - 0.5) * 0.9; k = 7 + r() * 7;
        c.strokeStyle = ton(x, y, 70); c.lineWidth = 4 + r() * 3; c.lineCap = 'round'; c.globalAlpha = 0.85;
        c.beginPath(); c.moveTo(x - Math.cos(t) * k, y - Math.sin(t) * k); c.lineTo(x + Math.cos(t) * k, y + Math.sin(t) * k); c.stroke();
      }
      c.globalAlpha = 1;
    }
  };

  window.ARTISTES_TOILE = T;
})();
