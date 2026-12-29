/* Les cordes du monde : la toile où l'on joue. Elle dessine les cordes, suit les doigts et fait sonner ; elle ne connaît ni les étoiles, ni les textes (cordes.js s'en charge).
 * Repère d'une corde : a = le long de la corde (0 au sillet), b = en travers. Debout, a descend ; en largeur, a va vers la droite. Les écarts du manche sont les vrais : le doigt au demi-ton n laisse 2^(-n/12) de la corde.
 * Une corde qui sonne se voit trembler, même sans le son ; mouvement réduit : le fuseau de la corde apparaît et s'efface, sans trembler. */
(function (racine) {
  'use strict';
  var C = racine.Cordes, S = racine.CordesSon, F = racine.Fabrique, TAU = Math.PI * 2, borne = function (x, a, b) { return Math.max(a, Math.min(b, x)); };
  // corps, manche, corde, ce qu'il y a derrière
  var PEAU = {
    violon: ['#c0602a', '#2a1c1a', '#e9e4d8', '#6b2b1e'], violoncelle: ['#a94c1e', '#281a18', '#e6dfd0', '#57241a'], guitare: ['#e6b878', '#4d2d1f', '#f4efe0', '#8a4f2c'], oud: ['#dba765', '#3b2418', '#f3ead6', '#7b4527'], sitar: ['#9a5524', '#8a4a1f', '#f0d58e', '#5a2a18'],
    erhu: ['#5a2320', '#3a1615', '#e9e4d8', '#8d3b32'], morin: ['#2f6b74', '#b0773c', '#f7efda', '#1f4850'], harpe: ['#e9c878', '#c8963a', '#fdf6e3', '#4b2a4d'], piano: ['#c99a4a', '#1d1a20', '#e8c77a', '#3a2a22'], kora: ['#f0dcb4', '#7a4a26', '#e9f0ea', '#9a5b2a'], guzheng: ['#d9a767', '#6b3a22', '#f5f5ef', '#8a5230'], berimbau: ['#d98a3a', '#7d4a22', '#dfe5ea', '#2f5d4a']
  };
  racine.CordesScene = function (toile, calme) {
    var g = toile.getContext('2d'), Z = { note: null, essai: null, touche: null }, W = 0, H = 0, x = null, n = 0, haut = true, A = 0, B = 0, sil = 0, L = 0, bout = 0, pas = 0, amp = [], age = [], phase = [], doigts = [], vif = [], mart = [], but = null, fort = 0, frise = null, ptr = {}, boucle = 0, avant = 0, onde = null, libre = null;
    var archetVu = null, marge = 0, pierre = 0, baguette = 0;

    /* ---------- la mesure ---------- */
    Z.mesurer = function () {
      var r = toile.getBoundingClientRect(), d = Math.min(3, window.devicePixelRatio || 1); W = r.width; H = r.height; if (!W || !H) return; if (toile.width !== Math.round(W * d) || toile.height !== Math.round(H * d)) { toile.width = Math.round(W * d); toile.height = Math.round(H * d); } g.dpr = d;
      if (x) { haut = !x.manche || H > W; marge = !haut && frise ? 46 : 0; A = haut ? H : W; B = haut ? W : H - marge; pas = B / n; sil = x.manche ? 40 : 0; var part = 1 - C.reste(x.manche); L = x.manche ? Math.min(Math.max(A - sil - 56, 26 * x.manche / part), (A - sil - 120) / part) : A; bout = x.manche ? sil + L * (1 - C.reste(x.manche + 0.6)) : 0; }
      Z.peindre();
    };
    function local(e) { var r = toile.getBoundingClientRect(), px = e.clientX - r.left, py = e.clientY - r.top; return haut ? [py, px] : [px, py - marge]; }
    function rang(b) { return borne(Math.floor(b / pas), 0, n - 1); }
    function centre(i) { return (i + 0.5) * pas; }
    function lieu(demi) { return sil + L * (1 - C.reste(demi)); }      // où tombe le demi-ton, le long de la corde
    function pont(i) { return A * (0.3 + 0.24 * (1 - i / (n - 1))); }      // guzheng : le chevalet de chaque corde
    function cible() { if (!but) return null; var b = centre(but.voie), a; if (x.id === 'berimbau') a = A * 0.76; else if (x.id === 'piano') a = A * 0.84; else if (but.demi) a = x.cases ? (lieu(but.demi) + lieu(but.demi - 1)) / 2 : lieu(but.demi); else a = x.plier ? A * 0.76 : x.manche ? Math.min(A - 40, (bout + A) / 2) : A * 0.6; return [a, b]; }
    Z.cible = function () { var c = cible(), r = toile.getBoundingClientRect(); return c ? { x: r.left + (haut ? c[1] : c[0]), y: r.top + (haut ? c[0] : c[1] + marge) } : null; };
    Z.lieu = function (voie, demi) { var a = demi === null ? Math.min(A - 40, (bout + A) / 2) : lieu(demi), b = centre(voie), r = toile.getBoundingClientRect(); return { x: r.left + (haut ? b : a), y: r.top + (haut ? a : b + marge) }; };

    /* ---------- faire sonner ---------- */
    function hauteur(i) { return x.voies[i] === 'tch' ? 'tch' : x.voies[i] + (doigts[i] || 0); }
    function vibrer(i, v) { amp[i] = v; age[i] = 0; phase[i] = 0; Z.vivre(); }
    function dire(i) { if (Z.note) Z.note(hauteur(i), i, doigts[i] || 0); }
    // une note jouée : la corde i, telle que le doigt la laisse
    Z.frapper = function (i, v, o) {
      o = o || {}; if (x.id === 'berimbau') { pierre = i; baguette = 1; for (var k = 0; k < n; k++) amp[k] = 0; } mart[i] = 1; vibrer(i, v); dire(i); var m = hauteur(i);
      vif[i] = S.jouer(x.id, m, { v: v, voie: x.id === 'berimbau' ? 0 : i, d: o.d, hz: m === 'tch' ? 0 : F.hz(m), place: x.geste === 'frotter' ? 0 : o.place || 0 }); if (o.d && x.geste === 'frotter') age[i] = 1.4 - Math.min(1.4, o.d); };
    Z.poser = function (i, demi) { doigts[i] = demi; Z.vivre(); };
    Z.lever = function () { doigts = []; Z.vivre(); };
    function place(a) { if (x.geste !== 'pincer' || x.jawari) return 0; var f = x.manche ? borne((sil + L - a) / L, 0.05, 0.5) : borne(1 - a / A, 0.08, 0.5); return f < 0.16 ? 0.1 : f < 0.3 ? 0.22 : 0.42; }
    function essayer(ok, i) { if (Z.essai) Z.essai(ok, i); }

    function appuyer(e) {
      if (e.button > 0) return; e.preventDefault(); if (toile.focus) toile.focus({ preventScroll: true }); try { toile.setPointerCapture(e.pointerId); } catch (z) { /* pointeur parti */ }
      if (libre) { var r = toile.getBoundingClientRect(); S.ouvrir(); ptr[e.pointerId] = { libre: true }; libre.appuyer(e.clientX - r.left, e.clientY - r.top); return; }
      if (!x) return; S.ouvrir(); if (Z.touche) Z.touche(); var p = local(e), a = p[0], b = p[1], i = rang(b), q = { a: a, b: b, i: i, t: e.timeStamp, genre: '' }, bon, demi; ptr[e.pointerId] = q;
      if (x.id === 'piano') { bon = !but || but.voie === i; q.genre = 'corde'; Z.frapper(i, 0.35 + 0.6 * borne((a / A - 0.62) / 0.34, 0, 1)); if (but) essayer(bon, i); return; }
      if (x.id === 'berimbau') { bon = but && but.voie === i; Z.frapper(i, 0.8); if (but) essayer(bon, i); return; }
      if (x.manche && a < bout) {      // sur le manche : le doigt raccourcit la corde
        q.genre = 'manche'; demi = a < sil ? 0 : 12 * Math.log(L / (L - (a - sil))) / Math.LN2; demi = x.cases ? borne(Math.ceil(demi - 0.02), 0, x.manche) : borne(demi, 0, x.manche);
        if (but) { var c = cible(), tol = Math.max(24, L * 0.03); bon = but.voie === i && but.demi > 0 && Math.abs(a - c[0]) <= tol; demi = bon ? but.demi : Math.round(demi); if (!bon && but.voie === i && demi === but.demi) bon = but.demi > 0; doigts = []; }
        doigts[i] = demi; if (but) { Z.frapper(i, 0.8, { d: Z.duree || 0.6 }); essayer(bon, i); return; }
        if (x.geste === 'frotter') { q.arc = S.archet(x.id, F.hz(hauteur(i))); if (q.arc) q.arc.force(0.65); q.tient = true; q.ne = performance.now(); vibrer(i, 0.7); dire(i); } else Z.frapper(i, 0.8); return;
      }
      if (x.plier && a < pont(i) - 8) {      // guzheng : à gauche du chevalet, la main appuie et la note se plie
        q.genre = 'plier'; if (but) { essayer(false, i); return; } if (!vif[i] || amp[i] < 0.12) Z.frapper(i, 0.5); plier(q, 2); return; }
      if (but) { bon = but.voie === i && (!but.demi || Math.abs((doigts[i] || 0) - but.demi) < 0.01); if (but.voie === i && !but.demi) doigts = []; q.genre = 'fait'; Z.frapper(i, 0.8, { d: Z.duree || 0.6, place: place(a) }); essayer(bon, i); return; }
      if (x.geste === 'frotter') { q.genre = 'archet'; q.arc = S.archet(x.id, F.hz(hauteur(i))); q.v = 0.5; if (q.arc) q.arc.force(0.5); q.bouge = performance.now() + 220; vibrer(i, 0.5); archetVu = { i: i, a: a, b: b }; dire(i); Z.vivre(); return; }
      q.genre = 'corde'; Z.frapper(i, 0.8, { place: place(a) });
    }
    function plier(q, k) { q.pli = k; doigts[q.i] = k; if (vif[q.i]) vif[q.i].plier(Math.pow(2, k / 12), 0.05); dire(q.i); Z.vivre(); }
    function bouger(e) {
      var q = ptr[e.pointerId]; if (!q) return; if (q.libre) { var r = toile.getBoundingClientRect(); if (libre) libre.bouger(e.clientX - r.left, e.clientY - r.top); return; }
      var p = local(e), a = p[0], b = p[1], i = rang(b), d, demi;
      if (q.genre === 'archet') { d = Math.hypot(a - q.a, b - q.b); var dt = Math.max(4, e.timeStamp - q.t), v = d / dt; if (d < 1) return; q.v += 0.35 * (borne(0.25 + v * 0.9, 0.25, 1) - q.v); if (q.arc) q.arc.force(q.v); q.bouge = performance.now() + 90; amp[q.i] = Math.max(amp[q.i] || 0, q.v); age[q.i] = 0; archetVu = { i: q.i, a: a, b: b }; q.a = a; q.b = b; q.t = e.timeStamp; Z.vivre(); return; }
      if (but) return;
      if (q.genre === 'manche') { a = borne(a, 0, bout); demi = a < sil ? 0 : 12 * Math.log(L / (L - (a - sil))) / Math.LN2; if (x.cases) { demi = borne(Math.ceil(demi - 0.02), 0, x.manche); if (demi !== doigts[q.i]) { doigts[q.i] = demi; Z.frapper(q.i, 0.7); } return; } demi = borne(demi, 0, x.manche); var de = q.demi === undefined ? doigts[q.i] : q.demi; if (q.demi === undefined) q.demi = de; doigts[q.i] = demi; if (q.arc) q.arc.hauteur(F.hz(x.voies[q.i] + demi)); else if (vif[q.i]) vif[q.i].plier(Math.pow(2, (demi - q.demi) / 12), 0.02); dire(q.i); Z.vivre(); return; }
      if (q.genre === 'plier') { plier(q, borne(2 + Math.abs(b - q.b) / 30 * (b > q.b ? 1 : -1), 0, 3)); return; }
      if (q.genre === 'corde' && i !== q.i) { var s = i > q.i ? 1 : -1; for (var k = q.i + s; k !== i + s; k += s) Z.frapper(k, 0.72, { place: place(a) }); q.i = i; }      // le doigt traverse les cordes : l'arpège
    }
    function lacher(e) {
      var q = ptr[e.pointerId]; if (!q) return; delete ptr[e.pointerId]; if (q.libre) { if (libre) libre.lacher(); return; }
      if (q.genre === 'archet') { if (q.arc) q.arc.stop(); archetVu = null; Z.vivre(); }
      if (q.genre === 'manche' && q.arc) { var arc = q.arc, i = q.i; q.tient = false; setTimeout(function () { arc.stop(); if (amp[i]) age[i] = Math.max(age[i], 0.8); }, Math.max(0, 380 - (performance.now() - q.ne))); }
      if (q.genre === 'plier') { doigts[q.i] = 0; if (vif[q.i]) vif[q.i].plier(1, 0.06); dire(q.i); Z.vivre(); }
    }
    toile.addEventListener('pointerdown', appuyer); toile.addEventListener('pointermove', bouger); toile.addEventListener('pointerup', lacher); toile.addEventListener('pointercancel', lacher); toile.addEventListener('contextmenu', function (e) { e.preventDefault(); });
    var dernier = 0;
    toile.addEventListener('keydown', function (e) {
      if (e.ctrlKey || e.metaKey || e.altKey) return; if (libre) { if (libre.touche && libre.touche(e.key)) e.preventDefault(); return; } if (!x) return; var k = +e.key - 1, v = e.key === ' ' || e.key === 'Enter' ? dernier : k; if (e.repeat) return; S.ouvrir();
      if (/^Arrow(Left|Right|Up|Down)$/.test(e.key) && x.manche && !but) { e.preventDefault(); doigts[dernier] = borne(Math.round(doigts[dernier] || 0) + (/Right|Down/.test(e.key) ? 1 : -1), 0, x.manche); Z.frapper(dernier, 0.7, { d: 0.6 }); return; }
      if (!(v >= 0 && v < n)) return; e.preventDefault(); if (Z.touche) Z.touche(); dernier = v; if (but) { var bon = but.voie === v; doigts = []; if (bon) doigts[v] = but.demi; Z.frapper(v, 0.8, { d: Z.duree || 0.6 }); essayer(bon, v); } else Z.frapper(v, 0.8, { d: 0.6 });
    });

    /* ---------- vivre : on ne redessine que si quelque chose bouge ---------- */
    Z.vivre = function () { if (!boucle) { avant = performance.now(); boucle = requestAnimationFrame(pas1); } };
    function pas1(t) {
      var dt = Math.min(0.05, Math.max(0, (t - avant) / 1000)), encore = false, i, k; avant = t; boucle = 0; fort += dt;
      for (k in ptr) { var q = ptr[k]; if (q.genre === 'archet' && performance.now() > q.bouge) { if (q.arc) q.arc.force(0); q.v = 0.25; } else if (q.tient) { age[q.i] = 0; amp[q.i] = 0.7; } }
      for (i = 0; i < n; i++) { if (amp[i]) { age[i] += dt; phase[i] += dt * (7 + 5 * i / n); amp[i] *= Math.exp(-dt * (x && x.geste === 'frotter' ? (age[i] > 1.4 ? 7 : age[i] > 0.12 ? 1.2 : 0) : 1.5)); if (amp[i] < 0.03) amp[i] = 0; else encore = true; } if (mart[i]) { mart[i] = Math.max(0, mart[i] - dt * 4); encore = true; } }
      if (baguette) { baguette = Math.max(0, baguette - dt * 5); encore = true; } if (libre) encore = libre.vivre(dt) || encore; Z.peindre(); if (encore || but && !calme || archetVu) boucle = requestAnimationFrame(pas1);
    }

    /* ---------- dessiner ---------- */
    function repere() { var d = g.dpr || 1; if (haut) g.setTransform(0, d, d, 0, 0, 0); else g.setTransform(d, 0, 0, d, 0, marge * d); }
    function droit() { var d = g.dpr || 1; g.setTransform(d, 0, 0, d, 0, 0); }
    function rect(a, b, da, db, c) { g.fillStyle = c; g.fillRect(a, b, da, db); }
    function rond(a, b, r, c) { g.fillStyle = c; g.beginPath(); g.arc(a, b, r, 0, TAU); g.fill(); }
    function trait(l, c, e) { g.strokeStyle = c; g.lineWidth = e; g.lineCap = 'round'; g.beginPath(); l.forEach(function (p, i) { if (i) g.lineTo(p[0], p[1]); else g.moveTo(p[0], p[1]); }); g.stroke(); }
    function rampe(c1, c2, le) { var h = le ? g.createLinearGradient(0, 0, A, 0) : g.createLinearGradient(0, 0, 0, B); h.addColorStop(0, c1); h.addColorStop(0.5, c2); h.addColorStop(1, c1); return h; }
    function veines(a0, a1, c) { g.save(); g.globalAlpha = 0.16; for (var i = 1; i < 14; i++) { var b = B * i / 14; g.strokeStyle = c; g.lineWidth = 1 + i % 3; g.beginPath(); g.moveTo(a0, b); g.bezierCurveTo(a0 + (a1 - a0) * 0.3, b + (i % 2 ? 7 : -5), a0 + (a1 - a0) * 0.7, b + (i % 3 ? -6 : 6), a1, b); g.stroke(); } g.restore(); }
    // une corde qui tremble : son fuseau, et le fil dedans
    function corde(a0, a1, b, i, e, c, o) {
      var v = amp[i] || 0, h = v * Math.min(17, pas * 0.3), k = calme || !h ? 0 : Math.cos(TAU * phase[i]) * h, m = (a0 + a1) / 2; o = o || {};
      if (h > 0.6) { g.fillStyle = 'rgba(255,240,190,' + (0.2 + 0.32 * v) + ')'; g.beginPath(); g.moveTo(a0, b); g.quadraticCurveTo(m, b - 2 * h, a1, b); g.quadraticCurveTo(m, b + 2 * h, a0, b); g.fill(); }
      g.lineCap = 'round'; g.strokeStyle = 'rgba(20,8,8,.35)'; g.lineWidth = e; g.beginPath(); g.moveTo(a0 + 2, b + 3); g.quadraticCurveTo(m, b + 3 + 2 * k, a1 + 2, b + 3); g.stroke();
      for (var j = 0; j < (o.brins || 1); j++) { var z = o.brins ? (j - (o.brins - 1) / 2) * o.ecart : 0; g.strokeStyle = c; g.lineWidth = e; g.beginPath(); g.moveTo(a0, b + z); g.quadraticCurveTo(m, b + z + 2 * k, a1, b + z); g.stroke(); }
    }
    function ouie(a, b, s, r) { g.save(); g.translate(a, b); g.scale(r, s * r); g.strokeStyle = '#1d0e0a'; g.lineWidth = 5; g.lineCap = 'round'; g.beginPath(); g.moveTo(-34, 9); g.bezierCurveTo(-46, -8, -18, -12, 0, 0); g.bezierCurveTo(18, 12, 46, 8, 34, -9); g.stroke(); rond(-33, 7, 5.5, '#1d0e0a'); rond(33, -7, 5.5, '#1d0e0a'); g.restore(); }
    function rosace(a, b, r, c) { rond(a, b, r * 1.2, '#7b4a22'); rond(a, b, r * 1.13, '#f0d49a'); rond(a, b, r, '#24120d'); if (!c) return; g.strokeStyle = c; g.lineWidth = 2.4; for (var i = 0; i < 8; i++) { var t = i * TAU / 8; g.beginPath(); g.arc(a + Math.cos(t) * r * 0.5, b + Math.sin(t) * r * 0.5, r * 0.48, 0, TAU); g.stroke(); } }

    function peindreManche(P) {
      var corps = sil + L * (x.id === 'erhu' ? 0.86 : x.id === 'sitar' ? 0.8 : 0.5), fin = sil + L, i, touche = Math.min(A, sil + L * (x.id === 'guitare' ? 0.66 : x.id === 'oud' ? 0.53 : x.id === 'sitar' ? 0.83 : 0.74)), seul = x.id === 'erhu';
      if (corps > A - 90) corps = A - 90;
      rect(0, 0, A, B, rampe('#40202a', '#5d3036')); if (seul) {      // l'erhu : pas de touche, les cordes sont en l'air devant un manche rond
        rect(0, B * 0.41, corps, B * 0.18, rampe('#240d0d', '#7a3029')); rect(corps, B * 0.06, A - corps, B * 0.88, P[0]); g.save(); g.beginPath(); g.rect(corps + 12, B * 0.1, A - corps, B * 0.8); g.clip(); rect(corps, 0, A, B, '#cdb98a'); for (var u = 0, lu; (lu = corps + u * 13) < A + 26; u++) for (var w = -1, lw; (lw = w * 26 + (u % 2) * 13) < B + 26; w++) { g.fillStyle = (w * 2 + u % 2 + u) % 7 < 3 ? '#4f3d22' : '#a58d58'; g.beginPath(); g.moveTo(lu - 11.5, lw); g.lineTo(lu, lw - 11.5); g.lineTo(lu + 11.5, lw); g.lineTo(lu, lw + 11.5); g.fill(); } g.restore();
      } else {
        g.fillStyle = P[0]; g.beginPath(); var c0 = corps; if (x.id === 'morin') { g.moveTo(c0, B * 0.12); g.lineTo(A + 9, -6); g.lineTo(A + 9, B + 6); g.lineTo(c0, B * 0.88); } else { g.moveTo(A + 9, -9); g.lineTo(c0 + 46, -9); g.quadraticCurveTo(c0 - 2, B * 0.1, c0, B * 0.5); g.quadraticCurveTo(c0 - 2, B * 0.9, c0 + 46, B + 9); g.lineTo(A + 9, B + 9); } g.closePath(); g.fill(); g.strokeStyle = P[3]; g.lineWidth = 6; g.stroke(); g.save(); g.clip(); veines(c0, A, P[3]); g.restore();
        if (x.id === 'morin') { g.strokeStyle = '#f0c75a'; g.lineWidth = 3; g.strokeRect(c0 + 14, B * 0.16, A, B * 0.68); }
        if (x.id === 'guitare') rosace(sil + L * 0.76, B / 2, Math.min(B * 0.27, L * 0.1)); if (x.id === 'oud') { rosace(sil + L * 0.62, B / 2, Math.min(B * 0.24, L * 0.1), '#c89a55'); }
        if (x.id === 'violon' || x.id === 'violoncelle') { var q = Math.min(1.5, L / 420), oa = Math.min(sil + L * 0.94, A - 46); ouie(oa, B * 0.1, 1, q); ouie(oa, B * 0.9, -1, q); }
        var e0 = x.id === 'morin' ? 0.2 : 0.03; rect(0, B * e0, touche, B * (1 - 2 * e0), rampe(P[1], x.id === 'sitar' ? '#b46a30' : x.id === 'morin' ? '#d39a5a' : '#58403a')); if (x.id === 'sitar') for (i = 0; i < 9; i++) trait([[sil, B * (0.12 + i * 0.095)], [Math.min(A, fin), B * (0.12 + i * 0.095)]], 'rgba(255,226,150,.5)', 1);      // les cordes d'en dessous
      }
      if (x.cases) for (i = 1; i <= 14 && lieu(i) < touche; i++) { g.strokeStyle = 'rgba(0,0,0,.3)'; g.lineWidth = 5; g.beginPath(); g.moveTo(lieu(i) + 2, B * 0.03); g.quadraticCurveTo(lieu(i) + (x.id === 'sitar' ? 12 : 2), B / 2, lieu(i) + 2, B * 0.97); g.stroke(); g.strokeStyle = x.id === 'sitar' ? '#f2d98b' : '#e8e2d2'; g.lineWidth = 3.5; g.beginPath(); g.moveTo(lieu(i), B * 0.03); g.quadraticCurveTo(lieu(i) + (x.id === 'sitar' ? 10 : 0), B / 2, lieu(i), B * 0.97); g.stroke(); if (x.id === 'guitare' && (i === 5 || i === 7 || i === 9)) rond((lieu(i) + lieu(i - 1)) / 2, B / 2, 5, '#f4e9cf'); }
      else if (!but) for (i = 1; i <= x.manche; i++) if ([2, 4, 5, 7].indexOf(i) >= 0) { g.setLineDash([3, 9]); trait([[lieu(i), B * 0.08], [lieu(i), B * 0.92]], 'rgba(255,240,205,.32)', 2); g.setLineDash([]); }      // rien n'est écrit sur ces manches : de simples repères pour nous
      rect(sil - 8, B * (seul ? 0.12 : 0.03), 8, B * (seul ? 0.76 : 0.94), seul ? '#d8433b' : '#fbf3df');
      if (fin < A) { rect(fin, B * 0.1, 9, B * 0.8, x.id === 'guitare' || x.id === 'oud' ? '#3a2015' : '#edc98d'); rect(fin + 9, B * 0.1, 3, B * 0.8, 'rgba(0,0,0,.3)'); }
      for (i = 0; i < n; i++) {
        var b = centre(i), d = doigts[i] || 0, a = d ? lieu(d) : sil, e = x.geste === 'frotter' ? 4.2 - 2.2 * i / Math.max(1, n - 1) : 4.4 - 2.8 * i / Math.max(1, n - 1), col = x.id === 'guitare' && i < 3 ? '#d6b26a' : P[2], o = x.doubles && x.doubles[i] ? { brins: 2, ecart: 8 } : x.id === 'morin' ? { brins: i ? 5 : 7, ecart: 1.7 } : null; if (x.id === 'morin') e = 1.2;
        if (d) trait([[0, b], [a, b]], 'rgba(233,228,216,.55)', e); else trait([[0, b], [sil, b]], col, e); corde(a, fin, b, i, e, col, o); if (d && !(but && but.voie === i && but.demi === d)) doigt(a, b);
      }
      if (archetVu) archet(archetVu);
    }
    function doigt(a, b, r) { r = r || 19; rond(a + 1, b + 4, r, 'rgba(0,0,0,.3)'); rond(a, b, r, '#f7c59b'); g.strokeStyle = '#7a4227'; g.lineWidth = 2.5; g.stroke(); g.fillStyle = '#ffe9d8'; g.beginPath(); g.ellipse(a - r * 0.2, b, r * 0.45, r * 0.55, 0, 0, TAU); g.fill(); }
    function archet(v) { var a = v.a, b = v.b, l = Math.max(B * 0.9, 220); g.save(); trait([[a, b - l], [a, b + l]], 'rgba(0,0,0,.25)', 16); trait([[a, b - l], [a, b + l]], '#fbf6ea', 10); trait([[a - 15, b - l], [a - 11, b], [a - 15, b + l]], '#7a3a1c', 6); g.restore(); }

    function peindreLibres(P) {
      var i, b, e, c; rect(0, 0, A, B, rampe(P[3], P[3], true)); g.lineCap = 'round';
      if (x.id === 'harpe') {
        var h = rampe('#2b1730', '#6d3f66'); rect(0, 0, A, B, h); g.fillStyle = '#e2b95c'; g.beginPath(); g.moveTo(A + 5, -5); g.lineTo(A * 0.97, -5); g.lineTo(A * 0.72, B + 5); g.lineTo(A + 5, B + 5); g.closePath(); g.fill(); trait([[A * 0.965, 0], [A * 0.715, B]], '#fff0c0', 6);
        g.fillStyle = '#c8963a'; g.beginPath(); g.moveTo(-5, -5); g.lineTo(30, -5); g.bezierCurveTo(30, B * 0.3, A * 0.2, B * 0.5, A * 0.12, B * 0.78); g.quadraticCurveTo(A * 0.08, B * 0.95, A * 0.12, B + 5); g.lineTo(-5, B + 5); g.closePath(); g.fill(); g.strokeStyle = '#7b5216'; g.lineWidth = 3; g.stroke();
        for (i = 0; i < n; i++) { b = centre(i); var hh = 24 + A * 0.13 * Math.sin(Math.PI * 0.62 * i / (n - 1)); c = x.voies[i] % 12 === 0 ? '#ff5a4d' : x.voies[i] % 12 === 5 ? '#5d7fe0' : '#fdf6e3'; corde(hh, A * (0.965 - 0.25 * b / B), b, i, 4.4 - 2.4 * i / (n - 1), c); rond(hh, b, 5, '#f8ecc6'); }
      } else if (x.id === 'piano') {
        rect(0, 0, A * 0.6, B, rampe('#8a5a22', '#c9943f')); for (i = 0; i < 4; i++) trait([[A * 0.02, B * (0.1 + 0.26 * i)], [A * 0.5, B * (0.16 + 0.26 * i)]], 'rgba(90,50,10,.35)', 10); rect(A * 0.5, 0, A * 0.1, B, '#2b1a18'); rect(A * 0.04, 0, 9, B, '#5c3a12');
        for (i = 0; i < n; i++) { b = centre(i); corde(A * 0.06, A * 0.52, b, i, 2, '#fbe9b8', { brins: 3, ecart: 5 }); var m = mart[i] || 0, ma = A * (0.47 - 0.05 * Math.min(1, m * 1.4)), pl = m > 0.4 ? 5 : 0; trait([[A * 0.6, b], [ma + 14, b]], '#caa36c', 5); g.fillStyle = '#c23b36'; g.beginPath(); g.ellipse(ma + 6, b, 13, pas * 0.26, 0, 0, TAU); g.fill(); g.fillStyle = '#f7efe2'; g.beginPath(); g.ellipse(ma, b, 9, pas * 0.23, 0, 0, TAU); g.fill();
          g.fillStyle = m > 0.4 ? '#efe3cf' : '#fffdf8'; g.fillRect(A * 0.6 + pl, i * pas + 1.5, A * 0.4, pas - 3); g.fillStyle = 'rgba(60,30,20,.16)'; g.fillRect(A * 0.97 + pl, i * pas + 1.5, A * 0.03, pas - 3); }
        rect(A * 0.585, 0, 7, B, '#a5282a'); [0, 1, 3, 4, 5].forEach(function (k) { rect(A * 0.6, (k + 1) * pas - pas * 0.27, A * 0.13, pas * 0.54, '#1d1a20'); rect(A * 0.6, (k + 1) * pas - pas * 0.18, A * 0.118, pas * 0.36, '#3a3540'); });      // les touches noires : un décor, on joue ici les blanches
      } else if (x.id === 'kora') {
        rect(0, 0, A, B, '#6e3c1c'); g.fillStyle = P[0]; g.beginPath(); g.ellipse(A * 0.66, B / 2, A * 0.42, B * 0.62, 0, 0, TAU); g.fill(); g.strokeStyle = '#c99656'; g.lineWidth = 9; g.stroke(); rond(A * 0.86, B * 0.86, Math.min(20, B * 0.05), '#4a2614'); rect(0, B / 2 - 13, A * 0.86, 26, rampe('#5e3517', '#a56a33')); [0.29, 0.71].forEach(function (k) { rect(A * 0.2, B * k - 5, A * 0.62, 10, '#a0632e'); });
        for (i = 0; i < 5; i++) trait([[A * (0.03 + i * 0.028), B / 2 - 17], [A * (0.03 + i * 0.028), B / 2 + 17]], '#e4c79a', 5); rect(A * 0.74, B / 2 - 20, 16, 40, '#4a2614');
        for (i = 0; i < n; i++) { b = centre(i); var g1 = i < 4, som = B / 2 + (g1 ? -13 : 13); trait([[A * 0.04 + (g1 ? i : 7 - i) * A * 0.028, som], [A * 0.22, b]], '#e9f0ea', 2.4); corde(A * 0.22, A * 0.8, b, i, 3.6 - (g1 ? i : 7 - i) * 0.45, '#fbfff6'); trait([[A * 0.8, b], [A * 0.95, som]], '#e9f0ea', 2.4); rond(A * 0.22, b, 4.5, '#7a4a26'); rond(A * 0.8, b, 4.5, '#7a4a26'); }
      } else {      // le guzheng, vu d'au-dessus : en haut la main qui appuie, en bas la main qui pince
        rect(0, 0, A, B, rampe('#b9803f', '#e4b878')); veines(0, A, '#7a4520'); g.fillStyle = 'rgba(70,30,20,.2)'; g.beginPath(); g.moveTo(0, 0); g.lineTo(pont(0) - 4, 0); g.lineTo(pont(n - 1) - 4, B); g.lineTo(0, B); g.fill(); rect(0, 0, 18, B, '#5a2b1a'); rect(A - 20, 0, 20, B, '#5a2b1a'); for (i = 0; i < 5; i++) rond(A - 10, B * (i + 0.5) / 5, 4, '#e8c98a');
        for (i = 0; i < n; i++) { b = centre(i); var p = pont(i), k = doigts[i] || 0; c = x.voies[i] % 12 === 9 ? '#4fae74' : '#fbf8ee'; e = 4 - 2 * i / (n - 1); g.strokeStyle = c; g.lineWidth = e; g.beginPath(); g.moveTo(18, b); if (k) g.quadraticCurveTo(p * 0.6, b + k * 7, p, b); else g.lineTo(p, b); g.stroke(); corde(p, A - 20, b, i, e, c); g.fillStyle = '#fff3d8'; g.strokeStyle = '#7a4520'; g.lineWidth = 2; g.beginPath(); g.moveTo(p - 5, b); g.lineTo(p + 8, b - 13); g.lineTo(p + 8, b + 13); g.closePath(); g.fill(); g.stroke(); if (k) doigt(p * 0.6, b + k * 3.5, 16); }
      }
    }
    function peindreArc(P) {      // le berimbau : l'arc couché en haut, et trois façons de le frapper en bas
      droit(); var h = g.createLinearGradient(0, 0, 0, H); h.addColorStop(0, '#2f6b52'); h.addColorStop(1, '#17392e'); g.fillStyle = h; g.fillRect(0, 0, W, H); var y = H * 0.4, x0 = W * 0.07, x1 = W * 0.93, v = Math.max(amp[0] || 0, amp[1] || 0, amp[2] || 0), k = calme ? 0 : Math.cos(TAU * (phase[pierre] || 0) * 1.3) * v * 10, cx = W * 0.27, r = Math.min(H * 0.13, W * 0.13);
      g.strokeStyle = '#e9b45f'; g.lineWidth = 11; g.lineCap = 'round'; g.beginPath(); g.moveTo(x0 - 6, y + 5); g.quadraticCurveTo(W / 2, y - H * 0.6, x1 + 6, y + 5); g.stroke(); g.strokeStyle = '#8a5320'; g.lineWidth = 3; g.setLineDash([12, 26]); g.stroke(); g.setLineDash([]);
      var haut0 = y - H * 0.6 * 0.5 * 4 * 0.24 * 0.76 - r * 0.55; g.fillStyle = '#d98a3a'; g.beginPath(); g.arc(cx, haut0 - r * 0.2, r, 0, TAU); g.fill(); g.strokeStyle = '#7d4212'; g.lineWidth = 3; g.stroke(); g.strokeStyle = '#b8431f'; g.lineWidth = 5; g.beginPath(); g.arc(cx, haut0 - r * 0.2, r * 0.72, 0.4, 2.7); g.stroke(); g.strokeStyle = '#f7efda'; g.lineWidth = 3; g.beginPath(); g.moveTo(cx, haut0 + r * 0.7); g.lineTo(cx, y); g.stroke();
      if (v > 0.04) { g.fillStyle = 'rgba(255,240,190,' + (0.2 + 0.3 * v) + ')'; g.beginPath(); g.moveTo(x0, y); g.quadraticCurveTo(W / 2, y - 22 * v, x1, y); g.quadraticCurveTo(W / 2, y + 22 * v, x0, y); g.fill(); } g.strokeStyle = '#eef3f6'; g.lineWidth = 3; g.beginPath(); g.moveTo(x0, y); g.quadraticCurveTo(W / 2, y + 2 * k, x1, y); g.stroke();
      if (pierre > 0) { g.fillStyle = '#8f9aa0'; g.strokeStyle = '#4b555a'; g.lineWidth = 2.5; g.beginPath(); g.ellipse(cx + r * 0.9, y + (pierre === 1 ? 11 : 15), 20, 12, 0.1, 0, TAU); g.fill(); g.stroke(); } var bx = W * 0.6, inc = baguette * 26; g.strokeStyle = '#f0d49a'; g.lineWidth = 6; g.beginPath(); g.moveTo(bx - 40, y + 34 - inc); g.lineTo(bx + W * 0.2, y + 50); g.stroke();
      ['#f3c063', '#9fc7d9', '#e98a63'].forEach(function (c, i) { var px = i * W / 3 + 6, pw = W / 3 - 12, py = H * 0.56, ph = H * 0.44 - 8, m = mart[i] ? 4 : 0; g.fillStyle = 'rgba(0,0,0,.35)'; boite(px, py + 5, pw, ph, 18); g.fill(); g.fillStyle = c; boite(px, py + m, pw, ph - 2, 18); g.fill(); g.save(); g.translate(px + pw / 2, py + ph * 0.38 + m); g.lineCap = 'round'; g.strokeStyle = '#3a2230'; g.lineWidth = 3; g.beginPath(); g.moveTo(-pw * 0.36, 0); g.lineTo(pw * 0.36, 0); g.stroke(); if (i) { g.fillStyle = '#7f8b92'; g.beginPath(); g.ellipse(-pw * 0.16, i === 1 ? 9 : 13, 14, 9, 0, 0, TAU); g.fill(); g.stroke(); } g.strokeStyle = '#8a5320'; g.lineWidth = 5; g.beginPath(); g.moveTo(pw * 0.08, 5); g.lineTo(pw * 0.32, 26); g.stroke(); g.restore(); mots(x.boutons[i], px + pw / 2, py + ph * 0.72 + m, pw - 10); });
    }
    function boite(a, b, w, h, r) { g.beginPath(); g.moveTo(a + r, b); g.arcTo(a + w, b, a + w, b + h, r); g.arcTo(a + w, b + h, a, b + h, r); g.arcTo(a, b + h, a, b, r); g.arcTo(a, b, a + w, b, r); g.closePath(); }
    function mots(t, cx, cy, w, s, c) { if (window.Langues) t = Langues.t(t); s = s || 17; g.fillStyle = c || '#2b1a24'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.font = '800 ' + s + 'px "Baloo 2", sans-serif'; var l = [''], m = t.split(' '); m.forEach(function (q) { var k = l.length - 1, z = l[k] ? l[k] + ' ' + q : q; if (l[k] && g.measureText(z).width > w) l.push(q); else l[k] = z; }); l.forEach(function (q, i) { g.fillText(q, cx, cy + (i - (l.length - 1) / 2) * s * 1.05); }); }
    Z.outils = { g: g, boite: boite, mots: mots, trait: trait, rond: rond, doigt: doigt, taille: function () { return [W, H]; } };

    // la frise de l'air : une perle par note, sa longueur est sa durée, sa hauteur est sa hauteur
    function peindreFrise() {
      var l = frise.l, w = Math.min(W - 20, 560), x0 = (W - w) / 2, t = l[l.length - 1].t + l[l.length - 1].d, h = 34, m = l.filter(function (q) { return q.m !== 'tch'; }).map(function (q) { return q.m; }), lo = Math.min.apply(0, m), hi = Math.max.apply(0, m); g.fillStyle = 'rgba(43,26,36,.82)'; boite(x0 - 6, 5, w + 12, h + 8, 14); g.fill();
      l.forEach(function (q, i) { var a = x0 + q.t / t * w, b = Math.max(6, q.d / t * w - 3), y = q.m === 'tch' ? h : 10 + (h - 10) * (1 - (q.m - lo) / Math.max(1, hi - lo)); g.fillStyle = i < frise.i ? '#7fd79b' : i === frise.i ? '#ffcf55' : 'rgba(255,248,234,.6)'; boite(a, y, b, 8, Math.min(4, b / 2)); g.fill(); });
    }
    Z.peindre = function () {
      if (!W) return; droit(); g.clearRect(0, 0, W, H); if (libre) { haut = false; libre.peindre(g, W, H); return; } if (!x) return; var P = PEAU[x.id]; repere(); if (x.id === 'berimbau') peindreArc(P); else if (x.manche) peindreManche(P); else peindreLibres(P); droit();
      var c = cible(); if (c) { var px = haut ? c[1] : c[0], py = haut ? c[0] : c[1] + marge, r = 23 + (calme ? 2 : 3 * Math.sin(fort * 5)); g.fillStyle = 'rgba(255,207,85,.35)'; g.beginPath(); g.arc(px, py, r + 9, 0, TAU); g.fill(); g.fillStyle = '#ffcf55'; g.beginPath(); g.arc(px, py, r, 0, TAU); g.fill(); g.strokeStyle = '#6b3b06'; g.lineWidth = 3; g.stroke(); mots(but.m === 'tch' ? 'tch' : C.nom(but.m).split(' ')[0] + (/dièse/.test(C.nom(but.m)) ? '♯' : /bémol/.test(C.nom(but.m)) ? '♭' : ''), px, py + 1, 60, 17); }
      if (frise) peindreFrise();
    };

    /* ---------- ce que la page demande ---------- */
    function raz() { S.silence(); ptr = {}; doigts = []; amp = []; age = []; phase = []; mart = []; vif = []; but = null; frise = null; archetVu = null; pierre = 0; }
    Z.monter = function (y) { raz(); libre = null; x = y; n = y.voies.length; Z.mesurer(); S.preparer(y.id, y.voies); };
    Z.monterLibre = function (o) { raz(); x = null; n = 0; libre = o; Z.mesurer(); Z.vivre(); };
    Z.vider = function () { raz(); x = null; n = 0; libre = null; };
    Z.viser = function (q, l, i) { var avant = !!frise; but = q; frise = l ? { l: l, i: i } : null; if (avant !== !!frise) Z.mesurer(); Z.vivre(); };
    Z.arreter = function () { for (var k in ptr) if (ptr[k].arc) ptr[k].arc.stop(true); ptr = {}; archetVu = null; if (libre && libre.arreter) libre.arreter(); Z.vivre(); };
    Z.etat = function () { return { amp: amp.slice(), doigts: doigts.slice(), haut: haut, pas: pas, L: L, sil: sil, bout: bout, A: A }; };
    window.addEventListener('resize', Z.mesurer); if (window.ResizeObserver) new ResizeObserver(function () { Z.mesurer(); }).observe(toile);      // les boutons changent, la toile aussi
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { Z.peindre(); });
    return Z;
  };
})(window);
