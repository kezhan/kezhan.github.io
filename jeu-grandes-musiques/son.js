/* Le son des grandes musiques. Tout est fabriqué ici : ce sont des instruments de synthèse, et la page le dit. Rien n'est téléchargé, rien n'est enregistré.
 * Les notes frappées et pincées sont calculées une fois (Fabrique, sans navigateur : le vérificateur les écoute aussi) ; les notes tenues sont faites d'ondes.
 * Son.joue(partition, morceau, options) joue avec une horloge à part : son coupé, la musique avance quand même et le dessin la montre. */
(function (racine) {
  'use strict';
  var N = typeof module === 'object' && module.exports, G = N ? require('./moteur.js') : racine.Moteur, F = {}, TAU = Math.PI * 2;
  function hasard(x) { return function () { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; return x / 1073741824 - 1; }; }
  function fini(d, sr, v) { var i, m = 0, n = d.length, q = Math.min(n, sr * 0.04 | 0), a = Math.min(n, sr * 0.0015 | 0); for (i = 0; i < n; i++) m = Math.max(m, Math.abs(d[i])); for (i = 0; i < n; i++) d[i] = d[i] / (m || 1) * (v || 1) * (i < a ? i / a : 1) * (n - i < q ? (n - i) / q : 1); return d; }
  // des sons purs qui s'éteignent, chacun à sa vitesse : [rapport, force, durée]
  function partiels(sr, f, l, duree) {
    var n = sr * duree | 0, d = new Float32Array(n);
    l.forEach(function (p) { var w = TAU * f * p[0] / sr, c = 2 * Math.cos(w), a = 0, b = Math.sin(w), k = Math.exp(-6.9 / (p[2] * sr)), e = p[1], i, x; if (f * p[0] > sr * 0.45) return; for (i = 0; i < n; i++) { d[i] += a * e; e *= k; x = c * b - a; a = b; b = x; } });
    return d;
  }
  function bruit(d, sr, force, duree, doux) { var r = hasard(77), n = Math.min(d.length, sr * duree | 0), y = 0, i; for (i = 0; i < n; i++) { y += doux * (r() - y); d[i] += y * force * Math.pow(1 - i / n, 2); } return d; }
  // la corde pincée : un grain de bruit qui tourne en rond et s'adoucit (Karplus et Strong)
  function corde(sr, f, duree, clair, place) {
    var per = sr / f, M = Math.floor(per - 0.5), frac = per - 0.5 - M, n = sr * duree | 0, d = new Float32Array(n), l = new Float32Array(M + 1), r = hasard(4321), y = 0, s = 0, i, p = 0, prec = 0, perte = Math.pow(0.001, 1 / (f * duree * 0.85));
    for (i = 0; i <= M; i++) { y += clair * (r() - y); l[i] = y; } var g = l.slice(), z = Math.max(1, Math.round(M * place)); for (i = 0; i <= M; i++) { l[i] -= g[(i + z) % (M + 1)]; s += l[i] / (M + 1); } for (i = 0; i <= M; i++) l[i] -= s;
    for (i = 0; i < n; i++) { var q = (p + 1) % (M + 1), a = l[p]; d[i] = a; var x = a * (1 - frac) + prec * frac; prec = a; l[p] = perte * 0.5 * (x + l[q] * (1 - frac) + a * frac); p = q; }
    return d;
  }
  F.piano = function (sr, m) {
    var f = G.hz(m), l = [], k, long = Math.max(0.9, 3.4 - (m - 36) * 0.035), clair = 1.25 + (m - 36) * 0.012, raide = 0.00012 * Math.pow(2, (m - 48) / 18);
    for (k = 1; k <= 14; k++) l.push([k * Math.sqrt(1 + raide * k * k), Math.pow(k, -clair) * (k % 7 ? 1 : 0.3), long / (0.6 + 0.4 * k)]);
    return fini(bruit(partiels(sr, f, l, long), sr, 0.16, 0.025, 0.25), sr);
  };
  F.oud = function (sr, m) { return fini(bruit(corde(sr, G.hz(m), 1.7, 0.45, 0.16), sr, 0.12, 0.012, 0.6), sr); };
  F.guitare = function (sr, m) { return fini(corde(sr, G.hz(m), 1.9, 0.4, 0.28), sr); };
  F.zheng = function (sr, m) { return fini(corde(sr, G.hz(m), 2.6, 0.8, 0.12), sr); };
  F.pizz = function (sr, m) { return fini(partiels(sr, G.hz(m), [[1, 1, 0.55], [2, 0.5, 0.34], [3, 0.3, 0.24], [4, 0.14, 0.16], [5, 0.08, 0.12]], 0.6), sr); };
  // le bourdon indien : beaucoup d'harmoniques qui s'allument l'une après l'autre
  F.tanpura = function (sr, m) { var f = G.hz(m), n = sr * 3.6 | 0, d = new Float32Array(n), k, i; for (k = 1; k <= 14; k++) { var w = TAU * f * k / sr, h = 0.1 + k * 0.1, v = Math.pow(k, -0.75); for (i = 0; i < n; i++) { var t = i / sr; d[i] += Math.sin(w * i) * v * (1 - Math.exp(-t / (h * 0.25))) * Math.exp(-t / 1.15); } } return fini(d, sr); };
  var COUPS = {

    aigu: function (sr) { return partiels(sr, 840, [[1, 1, 0.42], [2.68, 0.55, 0.28], [4.2, 0.25, 0.16], [5.6, 0.15, 0.1]], 0.5); },
    pa: function (sr) { return bruit(bruit(new Float32Array(sr * 0.16 | 0), sr, 1, 0.14, 0.9), sr, 1.2, 0.05, 0.12); },
    ti: function (sr) { return bruit(new Float32Array(sr * 0.09 | 0), sr, 1, 0.08, 0.95); },
    kagan: function (sr) { return bruit(partiels(sr, 395, [[1, 1, 0.16], [1.59, 0.6, 0.1], [2.14, 0.4, 0.08]], 0.24), sr, 0.4, 0.02, 0.5); },
    mains: function (sr) { var d = new Float32Array(sr * 0.14 | 0), r = hasard(9), i, y = 0, z = 0; for (i = 0; i < d.length; i++) { var t = i / sr, e = (t < 0.011 ? 0.7 : 1) * Math.exp(-(t % 0.011) * (t < 0.022 ? 260 : 60)) * Math.exp(-t * 26); y += 0.32 * (r() - y); z += 0.06 * (y - z); d[i] = (y - z) * e; } return d; },
    dum: function (sr) { var n = sr * 0.5 | 0, d = new Float32Array(n), a = 0, i; for (i = 0; i < n; i++) { var t = i / sr; a += TAU * (92 + 55 * Math.exp(-t * 28)) / sr; d[i] = Math.sin(a) * Math.exp(-t * 11); } return bruit(d, sr, 0.25, 0.012, 0.3); },
    tak: function (sr) { return bruit(partiels(sr, 610, [[1, 0.5, 0.09], [1.6, 0.4, 0.07], [2.3, 0.3, 0.05]], 0.13), sr, 0.9, 0.05, 0.7); },
    ka: function (sr) { return bruit(partiels(sr, 760, [[1, 0.3, 0.05], [1.7, 0.3, 0.04]], 0.08), sr, 0.6, 0.03, 0.8); },
    timb: function (sr) { var n = sr * 1.1 | 0, d = new Float32Array(n), a = 0, i; for (i = 0; i < n; i++) { var t = i / sr; a += TAU * (73 + 16 * Math.exp(-t * 30)) / sr; d[i] = (Math.sin(a) + 0.4 * Math.sin(a * 1.5)) * Math.exp(-t * 5); } return bruit(d, sr, 0.3, 0.02, 0.2); },
    cymb: function (sr) { var d = new Float32Array(sr * 1.3 | 0), r = hasard(5), p = 0, i; for (i = 0; i < d.length; i++) { var x = r(); d[i] = (x - p) * Math.exp(-i / sr * 4.5); p = x; } return d; }
  };
  F.coup = function (sr, m) { return fini(COUPS[m](sr), sr); };
  F.COUPS = Object.keys(COUPS);
  // les notes tenues : forme de l'onde, montée, descente, vibrato, filtre
  var TENUS = {
    flute: { h: [1, 0.28, 0.12, 0.05], monte: 0.05, tombe: 0.1, vib: 0.0045, souffle: 0.035, v: 0.62 },
    violons: { h: [1, 0.62, 0.45, 0.33, 0.25, 0.19, 0.14, 0.1, 0.08, 0.06], monte: 0.05, tombe: 0.13, vib: 0.004, deux: 7, filtre: 3400, v: 0.42 },
    altos: { h: [1, 0.7, 0.42, 0.3, 0.2, 0.15, 0.1, 0.07], monte: 0.05, tombe: 0.13, vib: 0.0035, deux: 6, filtre: 2300, v: 0.46 },
    violoncelles: { h: [1, 0.8, 0.52, 0.34, 0.22, 0.15, 0.1, 0.07], monte: 0.05, tombe: 0.15, vib: 0.003, deux: 5, filtre: 1700, v: 0.55 },
    basson: { h: [0.5, 1, 0.85, 0.5, 0.28, 0.18, 0.1, 0.06], monte: 0.03, tombe: 0.06, vib: 0.0015, filtre: 1900, v: 0.5 },
    clarinette: { h: [1, 0.08, 0.6, 0.06, 0.3, 0.04, 0.12], monte: 0.035, tombe: 0.07, vib: 0.001, filtre: 3000, v: 0.5 },
    trompette: { h: [0.7, 1, 0.9, 0.7, 0.5, 0.34, 0.22, 0.14, 0.09, 0.06], monte: 0.025, tombe: 0.06, vib: 0.003, filtre: 3200, v: 0.4 },
    veena: { h: [1, 0.55, 0.5, 0.3, 0.24, 0.16, 0.12, 0.08], monte: 0.035, tombe: 0.09, vib: 0.005, filtre: 2600, v: 0.5 },
    chant: { h: [1, 0.75, 0.5, 0.36, 0.26, 0.2, 0.15, 0.11, 0.08, 0.06, 0.05, 0.04], monte: 0.07, tombe: 0.14, vib: 0.006, voix: true, v: 0.5 },
    choeur: { h: [1, 0.75, 0.5, 0.36, 0.26, 0.2, 0.15, 0.11, 0.08, 0.06], monte: 0.1, tombe: 0.2, vib: 0.004, deux: 9, voix: true, v: 0.4 }
  };
  F.TENUS = TENUS; F.FRAPPES = ['piano', 'oud', 'guitare', 'zheng', 'pizz', 'tanpura', 'coup'];
  if (N) { module.exports = F; return; }

  /* ---------- la sortie ---------- */
  var S = { muet: false, niveau: 0.84 }, ctx = null, maitre = null, voixFr = null, tampons = {}, ondes = {}, jeu = null, minuteur = 0;
  function table(c, dest) {      // une salle, et un limiteur doux au bout
    var e = c.createGain(), l = c.createDynamicsCompressor(), r = c.createConvolver(), p = c.createGain(), n = c.sampleRate * 1.3 | 0, b = c.createBuffer(2, n, c.sampleRate), k, i; for (k = 0; k < 2; k++) { var d = b.getChannelData(k), h = hasard(31 + k), y = 0; for (i = 0; i < n; i++) { y += 0.4 * (h() - y); d[i] = y * Math.pow(1 - i / n, 3); } }
    r.buffer = b; p.gain.value = 0.16; l.threshold.value = -10; l.knee.value = 10; l.ratio.value = 12; l.attack.value = 0.004; l.release.value = 0.22; e.gain.value = 0.5; e.connect(l); e.connect(r); r.connect(p); p.connect(l); var f = c.createGain(); f.gain.value = c === ctx ? S.niveau : 0.84; l.connect(f); f.connect(dest); return { e: e, f: f };
  }
  function tampon(c, t, m) { var k = t + '/' + m + '/' + c.sampleRate; if (!tampons[k]) { var d = F[t](c.sampleRate, m), b = c.createBuffer(1, d.length, c.sampleRate); b.getChannelData(0).set(d); tampons[k] = b; } return tampons[k]; }
  function onde(c, t) { var k = t; if (!ondes[k] || ondes[k].c !== c) { var h = TENUS[t].h, r = new Float32Array(h.length + 1), i = new Float32Array(h.length + 1); h.forEach(function (x, j) { i[j + 1] = x; }); ondes[k] = { c: c, o: c.createPeriodicWave(r, i) }; } return ondes[k].o; }
  // une note, à l'instant t du contexte c ; rend ce qu'il faut pour l'arrêter
  S.pose = function (c, sortie, timbre, m, t, d, v) {
    var g = c.createGain(), l = [];
    if (F.FRAPPES.indexOf(timbre) >= 0) {
      var s = c.createBufferSource(), b = tampon(c, timbre, m), f = c.createBiquadFilter(), fin = timbre === 'coup' || timbre === 'tanpura' || timbre === 'zheng' ? b.duration : Math.min(b.duration, Math.max(0.16, d + 0.04));
      s.buffer = b; f.type = 'lowpass'; f.frequency.value = timbre === 'coup' ? 12000 : 1100 + 9000 * v; g.gain.setValueAtTime(v * 0.6, t); g.gain.setValueAtTime(v * 0.6, t + fin); g.gain.setTargetAtTime(0, t + fin, 0.05); s.connect(f); f.connect(g); s.start(t); s.stop(Math.min(t + b.duration, t + fin + 0.35)); l.push(s);
    } else {
      var q = TENUS[timbre], h = G.hz(m), dure = Math.max(q.monte + 0.03, d * 0.96), bout = t + dure + q.tombe * 2.2, e = g; v *= 0.3 * q.v * (m < 55 ? 1.15 : 1);
      g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + q.monte); if (d > 0.7) g.gain.linearRampToValueAtTime(v * 0.86, t + dure); else g.gain.setValueAtTime(v, t + dure); g.gain.setTargetAtTime(0, t + dure, q.tombe * 0.38);
      if (q.voix) { var a = c.createGain(); a.gain.value = 0.55; a.connect(g); [[650, 5, 1.2], [1080, 7, 0.7], [2650, 9, 0.28]].forEach(function (x) { var y = c.createBiquadFilter(), z = c.createGain(); y.type = 'bandpass'; y.frequency.value = x[0]; y.Q.value = x[1]; z.gain.value = x[2] * 2; a.connect(y); y.connect(z); z.connect(g); }); e = a; }
      else if (q.filtre) { var p = c.createBiquadFilter(); p.type = 'lowpass'; p.frequency.value = q.filtre * (0.55 + 1.5 * v / (0.3 * q.v)); p.connect(g); e = p; }
      (q.deux ? [-q.deux, q.deux] : [0]).forEach(function (dec) { var o = c.createOscillator(); o.setPeriodicWave(onde(c, timbre)); o.frequency.value = h; o.detune.value = dec; if (d > 0.35 && q.vib) { var w = c.createOscillator(), x = c.createGain(); w.frequency.value = 5.1 + dec * 0.03; x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(h * q.vib, t + 0.4); w.connect(x); x.connect(o.frequency); w.start(t); w.stop(bout); l.push(w); } o.connect(e); o.start(t); o.stop(bout); l.push(o); });
    }
    g.connect(sortie); return { l: l, g: g };
  };
  function pret() { if (document.hidden) return false; try { if (!ctx) { ctx = new (window.AudioContext || window.webkitAudioContext)(); maitre = table(ctx, ctx.destination); } if (ctx.state === 'suspended') ctx.resume(); return true; } catch (e) { ctx = null; return false; } }
  // ?vite=16 : l'horloge va plus vite, pour outils/jouer.js ; le son est alors coupé
  var VITE = +(/[?&]vite=(\d+)/.exec(location.search) || [0, 1])[1] || 1; S.regler = function (v) { if (VITE > 1 && v > 1) VITE = v; };
  function ici() { return performance.now() / 1000 * VITE; }

  /* ---------- jouer une partition ---------- */
  // o : { de, a, force: fonction, vite: fonction, muets: {voix:1}, solo, quand: fonction(note), fini: fonction, boucle }
  S.joue = function (P, m, o) {
    S.stop(); o = o || {}; var j = jeu = { P: P, m: m, o: o, pas: o.de || 0, fin: o.a === undefined ? P.fin : o.a, t: ici() + 0.12, traces: [], posees: [], sorties: {}, k: {}, vif: true }; j.traces.push([j.t, j.pas]);
    P.voix.forEach(function (v) { j.k[v.id] = 0; while (v.ev[j.k[v.id]] && v.ev[j.k[v.id]].t < j.pas - 1e-6) j.k[v.id]++; }); if (!S.muet && VITE === 1) brancher(j); avance(); minuteur = setInterval(avance, 40); return j;
  };
  function brancher(j) { if (j.sortie || !pret()) return; j.sortie = ctx.createGain(); j.sortie.gain.value = 1; j.sortie.connect(maitre.e); j.dec = ctx.currentTime - ici(); j.P.voix.forEach(function (v) { var g = ctx.createGain(); g.gain.value = j.o.muets && j.o.muets[v.id] ? 0 : 1; g.connect(j.sortie); j.sorties[v.id] = g; }); }
  function avance() {
    var j = jeu; if (!j || !j.vif) return; var n = ici(), sonne = !S.muet && j.sortie && ctx; if (sonne) { var r = ctx.currentTime - n; if (Math.abs(r - j.dec) > 0.06) j.dec = r; }
    while (j.t < n + 0.2 && j.pas < j.fin - 1e-6) {
      var dp = G.pas(j.m, j.pas) / (j.o.vite ? j.o.vite(j.pas) : 1), fo = G.force(j.m, j.pas) * (j.o.force ? j.o.force(j.pas) : 1);
      j.P.voix.forEach(function (v) { var e; while ((e = v.ev[j.k[v.id]]) && e.t < j.pas + 1 - 1e-6) { j.k[v.id]++; var q = j.t + (e.t - j.pas) * dp; if (sonne) e.n.forEach(function (h, i) { if (j.posees.length > 400) j.posees.splice(0, 200); j.posees.push(S.pose(ctx, j.sorties[v.id], v.timbre, h, Math.max(ctx.currentTime + 0.002, q + j.dec), G.tenue(j.m, e.t, e.d) / (j.o.vite ? j.o.vite(j.pas) : 1), Math.min(1, v.vol * fo * G.poids(j.m, e.t) / Math.pow(e.n.length, 0.35)))); }); } });
      j.t += dp; j.pas++; j.traces.push([j.t, j.pas]); if (j.traces.length > 60) j.traces.shift();
    }
    if (j.pas >= j.fin - 1e-6 && n > j.t + (j.o.reste === undefined ? 0.5 : j.o.reste)) { j.vif = false; clearInterval(minuteur); if (j === jeu && j.o.fini) j.o.fini(); }
  }
  S.ou = function () { var j = jeu; if (!j) return 0; var n = ici(), l = j.traces, i; for (i = l.length - 1; i > 0; i--) if (l[i - 1][0] <= n) return l[i - 1][1] + Math.min(1, (n - l[i - 1][0]) / (l[i][0] - l[i - 1][0])) * (l[i][1] - l[i - 1][1]); return l[0][1]; };
  S.vif = function () { return !!(jeu && jeu.vif); };
  S.voix = function (id, oui) { var j = jeu; if (!j) return; j.o.muets = j.o.muets || {}; j.o.muets[id] = oui ? 0 : 1; if (j.sorties[id]) j.sorties[id].gain.setTargetAtTime(oui ? 1 : 0, ctx.currentTime, 0.04); };
  S.stop = function () { var j = jeu; clearInterval(minuteur); jeu = null; if (!j) return; j.vif = false; if (j.sortie && ctx) { var g = j.sortie; g.gain.setTargetAtTime(0, ctx.currentTime, 0.025); setTimeout(function () { j.posees.forEach(function (x) { x.l.forEach(function (o) { try { o.stop(); } catch (e) { /* déjà fini */ } }); }); g.disconnect(); }, 200); } };
  // une note seule, pour le clavier
  S.note = function (timbre, m, d, v) { if (S.muet || !pret()) return; try { if (!S.libre) { S.libre = ctx.createGain(); S.libre.connect(maitre.e); } S.pose(ctx, S.libre, timbre, m, ctx.currentTime + 0.01, d || 0.6, v || 0.6); } catch (e) { /* sans son */ } };
  S.bruit = function (b) { var l = { oui: [[72, 0], [76, 0.08], [79, 0.16], [84, 0.24]], non: [[50, 0], [48, 0.12]], goutte: [[79, 0]] }[b]; if (S.muet || !l || !pret()) return; l.forEach(function (x) { S.pose(ctx, maitre.e, 'pizz', x[0], ctx.currentTime + 0.01 + x[1], 0.3, 0.3); }); };
  S.preparer = function (P, fini) { if (S.muet || !pret()) { if (fini) fini(); return; } var l = []; P.voix.forEach(function (v) { if (F.FRAPPES.indexOf(v.timbre) >= 0) v.ev.forEach(function (e) { e.n.forEach(function (h) { l.push([v.timbre, h]); }); }); }); (function suite() { var t = performance.now(); while (l.length && performance.now() - t < 8) { var x = l.shift(); tampon(ctx, x[0], x[1]); } if (l.length) setTimeout(suite, 12); else if (fini) fini(); })(); };
  // tout le morceau d'un coup, pour l'analyse (outils/ecouter.js) : rend les deux canaux
  S.rendre = function (P, m, sr, a, b, seule) { a = a || 0; b = b === undefined ? P.fin : b; var dur = G.duree(m, a, b) + 2, c = new OfflineAudioContext(2, dur * sr | 0, sr), M = seule ? { e: c.createGain() } : table(c, c.destination); if (seule) { M.e.gain.value = 0.5; M.e.connect(c.destination); } var vo = ondes; ondes = {}; P.voix.forEach(function (v) { if (seule && seule !== v.id) return; v.ev.forEach(function (e) { if (e.t < a || e.t >= b) return; e.n.forEach(function (h) { S.pose(c, M.e, v.timbre, h, 0.05 + G.duree(m, a, Math.floor(e.t)) + (e.t % 1) * G.pas(m, e.t), G.tenue(m, e.t, e.d), Math.min(1, v.vol * G.force(m, e.t) * G.poids(m, e.t) / Math.pow(e.n.length, 0.35))); }); }); }); return c.startRendering().then(function (r) { ondes = vo; return r; }); };

  /* ---------- la voix qui parle ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voixFr = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voixFr) u.voice = voixFr; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  // plus ou moins fort, sans à-coup : la radio de la ville baisse quand quelqu'un parle
  S.volume = function (v) { S.niveau = v; if (maitre && !S.muet) maitre.f.gain.setTargetAtTime(v, ctx.currentTime, 0.15); };
  // couper ou remettre pendant que ça joue : la musique ne perd pas sa place
  S.couper = function (oui) { S.muet = oui; if (oui) { S.taire(); if (maitre) maitre.f.gain.setTargetAtTime(0, ctx.currentTime, 0.02); } else { if (pret()) maitre.f.gain.setTargetAtTime(S.niveau, ctx.currentTime, 0.02); if (jeu && jeu.vif && VITE === 1) brancher(jeu); } };
  function partir() { S.taire(); var v = jeu && jeu.vif; S.stop(); if (v && S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  racine.Son = S;
})(typeof window !== 'undefined' ? window : this);
