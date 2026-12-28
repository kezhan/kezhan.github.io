/* Les sons et la voix. Tout est fabriqué ici (Web Audio) : ce sont des sons de synthèse, pas de vrais instruments, et le jeu le dit. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, sortie = null, voix = null, bruit = null, actives = [];
  /* ---------- la voix ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) {
    S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return;
    try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ }
  };
  /* ---------- la sortie ---------- */
  function ouvrir() {
    try {
      ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume();
      if (!sortie) {
        var g = ctx.createGain(), l = ctx.createDynamicsCompressor(), e = ctx.createConvolver(), p = ctx.createGain(), n = ctx.sampleRate * 0.7 | 0, b = ctx.createBuffer(2, n, ctx.sampleRate), c, i, d, bas;
        for (c = 0; c < 2; c++) { d = b.getChannelData(c); bas = 0; for (i = 0; i < n; i++) { bas += 0.4 * (Math.random() * 2 - 1 - bas); d[i] = bas * Math.pow(1 - i / n, 3.5); } }
        e.buffer = b; p.gain.value = 0.16; g.gain.value = 0.8; g.connect(l); g.connect(e); e.connect(p); p.connect(l); l.connect(ctx.destination); sortie = g;      // une petite salle, et un limiteur
        n = ctx.sampleRate | 0; bruit = ctx.createBuffer(1, n, ctx.sampleRate); d = bruit.getChannelData(0); for (i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
      }
      return true;
    } catch (e) { ctx = null; return false; }
  }
  S.ouvrir = ouvrir;
  function garder(o, g) { var x = { o: o, g: g }; actives.push(x); o.onended = function () { var i = actives.indexOf(x); if (i >= 0) actives.splice(i, 1); }; }
  S.silence = function () { var t = ctx && ctx.currentTime; actives.splice(0).forEach(function (x) { try { x.g.gain.cancelScheduledValues(t); x.g.gain.setTargetAtTime(0, t, 0.02); x.o.stop(t + 0.15); } catch (e) { /* déjà fini */ } }); };
  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  function quand(d) { return ctx.currentTime + 0.005 + Math.max(0, d || 0); }
  function onde(type, f, t, duree, v, monte, f2) {      // une onde frappée, qui s'éteint
    var o = ctx.createOscillator(), g = ctx.createGain(); o.type = type; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + Math.min(0.12, duree));
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(v, t + (monte || 0.003)); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.02); garder(o, g);
  }
  function souffle(type, f, q, t, duree, v) {
    var s = ctx.createBufferSource(), p = ctx.createBiquadFilter(), g = ctx.createGain(); s.buffer = bruit; s.loop = true; p.type = type; p.frequency.value = f; p.Q.value = q; g.gain.setValueAtTime(v, t); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    s.connect(p); p.connect(g); g.connect(sortie); s.start(t, Math.random() * 0.4); s.stop(t + duree + 0.02); garder(s, g);
  }
  /* ---------- les instruments ---------- */
  // une lame : le son de base, et un partiel proche de la double octave, comme sur les lames creusées
  S.lame = function (m, d, v) { if (S.muet || !ouvrir()) return; var f = hz(m + 12), t = quand(d); v = v || 1; onde('sine', f, t, 0.95, 0.42 * v); onde('sine', f * 3.98, t, 0.14, 0.12 * v, 0.002); onde('triangle', f, t, 0.18, 0.1 * v); souffle('bandpass', 2600, 1, t, 0.025, 0.1 * v); };
  S.flute = function (m, d, duree, v) {      // une note tenue, presque pure, avec un peu de souffle
    if (S.muet || !ouvrir()) return; var f = hz(m + 12), t = quand(d), fin = t + Math.max(0.18, duree || 0.6), g = ctx.createGain(), i; v = 0.2 * (v || 1);
    g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(v, t + 0.045); g.gain.setValueAtTime(v, fin - 0.03); g.gain.linearRampToValueAtTime(0.0001, fin + 0.05); g.connect(sortie);
    [[1, 1], [2, 0.11], [3, 0.16], [5, 0.03]].forEach(function (h) { var o = ctx.createOscillator(), x = ctx.createGain(); o.frequency.setValueAtTime(f * h[0] * 0.988, t); o.frequency.linearRampToValueAtTime(f * h[0], t + 0.05); x.gain.value = h[1]; o.connect(x); x.connect(g); o.start(t); o.stop(fin + 0.08); garder(o, g); });
    souffle('bandpass', f * 2, 0.8, t, Math.min(0.5, fin - t), 0.035);
  };
  S.air = function () { if (S.muet || !ouvrir()) return; souffle('bandpass', 1500, 0.6, quand(0), 0.4, 0.16); };      // des trous qui ne font pas une note : on n'entend que le souffle
  S.piece = function (p, d, v) {
    if (S.muet || !ouvrir()) return; var t = quand(d); v = v || 1;
    if (p === 'g') { onde('sine', 150, t, 0.34, 0.95 * v, 0.002, 48); souffle('lowpass', 900, 0.7, t, 0.03, 0.4 * v); }
    else if (p === 'c') { souffle('highpass', 1500, 0.7, t, 0.18, 0.42 * v); onde('triangle', 210, t, 0.12, 0.4 * v, 0.002, 160); }
    else if (p === 'h') { souffle('highpass', 7500, 0.8, t, 0.06, 0.32 * v); }
    else if (p === 't') { onde('sine', 210, t, 0.36, 0.7 * v, 0.002, 105); souffle('lowpass', 1400, 0.7, t, 0.03, 0.2 * v); }
    else { souffle('highpass', 5200, 0.6, t, 1.1, 0.26 * v); souffle('bandpass', 8000, 2, t, 0.5, 0.2 * v); }
  };
  // une corde pincée : le son est calculé une fois par note (musique.js), puis passe dans une petite caisse. Une corde pincée à nouveau s'arrête d'abord.
  var pincees = {}, caisses = {}, tenues = {};
  function caisse(ins) {
    if (caisses[ins]) return caisses[ins]; var u = ins === 'ukulele', a = ctx.createBiquadFilter(), b = ctx.createBiquadFilter(), g = ctx.createGain(); a.type = b.type = 'peaking';
    a.frequency.value = u ? 420 : 115; a.Q.value = 1.1; a.gain.value = 5; b.frequency.value = u ? 900 : 230; b.Q.value = 1.4; b.gain.value = 4; g.gain.value = 0.5; a.connect(b); b.connect(g); g.connect(sortie); return (caisses[ins] = a);
  }
  // violon, erhu, guzheng : les voix de fabrique.js. L'archet tient la note le temps qu'il faut, et une seule corde chante à la fois ; au guzheng, la main qui appuie fait monter la note. La porte p coupe sans toucher à la courbe : pas de clic.
  function autreCorde(ins, c, m, d, v, o) {
    var F = window.Fabrique, archet = window.Musique.CORDES[ins].archet, t = quand(d), k = ins + m, x = ctx.createBufferSource(), g = ctx.createGain(), p = ctx.createGain(), f = tenues[ins + (archet ? '' : c)], duree = Math.max(0.3, o.duree || 0.6); if (f) try { f.gain.setTargetAtTime(0, t, 0.018); } catch (e) { /* déjà éteinte */ }
    if (!pincees[k]) { var s = archet ? F.boucle(ctx.sampleRate, ins, hz(m)) : F.note(ctx.sampleRate, ins, hz(m)), b = ctx.createBuffer(1, s.length, ctx.sampleRate); b.getChannelData(0).set(s); pincees[k] = b; }
    x.buffer = pincees[k]; v = (v || 1) * 0.8; if (archet) { x.loop = true; g.gain.value = 0; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + 0.06); g.gain.linearRampToValueAtTime(v * 0.85, t + duree); g.gain.setTargetAtTime(0, t + duree, 0.05); } else { g.gain.value = v; if (o.monte) { x.playbackRate.setValueAtTime(Math.pow(2, -o.monte / 12), t); x.playbackRate.setTargetAtTime(1, t + 0.09, 0.035); } }
    x.connect(g); g.connect(p); p.connect(sortie); x.start(t); if (archet) x.stop(t + duree + 0.4); tenues[ins + (archet ? '' : c)] = p; garder(x, p);
  }
  S.corde = function (ins, c, m, d, v, o) {
    if (S.muet || !ouvrir()) return; if (window.Musique.CORDES[ins].voix) { autreCorde(ins, c, m, d, v, o || {}); return; } var t = quand(d), k = ins + m, x = ctx.createBufferSource(), g = ctx.createGain(), f = tenues[ins + c]; if (f) try { f.gain.setTargetAtTime(0, t, 0.012); } catch (e) { /* déjà éteinte */ }
    if (!pincees[k]) { var s = window.Musique.pincer(hz(ins === 'guitare' ? m - 12 : m), ctx.sampleRate, ins === 'guitare' ? 2.4 : 1.6, ins === 'guitare' ? 0.45 : 0.3), b = ctx.createBuffer(1, s.length, ctx.sampleRate); b.getChannelData(0).set(s); pincees[k] = b; }
    x.buffer = pincees[k]; g.gain.setValueAtTime(v || 1, t); x.connect(g); g.connect(caisse(ins)); x.start(t); tenues[ins + c] = g; garder(x, g);
  };
  S.gratter = function (ins, notes, d) { var i = 0; notes.forEach(function (m, c) { if (m) S.corde(ins, c, m, (d || 0) + 0.02 * i++, 0.55); }); };      // du haut vers le bas ; 0 : la corde qu'on ne touche pas
  // l'accompagnement : une basse douce et deux notes de l'accord
  S.accord = function (basse, notes, d, duree, v) {
    if (S.muet || !ouvrir()) return; var t = quand(d); v = v || 1; duree = Math.min(2.4, Math.max(0.5, duree)); onde('triangle', hz(48 + basse), t, duree, 0.2 * v, 0.012); notes.slice(0, 3).forEach(function (n) { onde('sine', hz(60 + n), t + 0.01, duree * 0.8, 0.05 * v, 0.02); });
  };
  S.chant = function (m, d, duree, v) { if (S.muet || !ouvrir()) return; var t = quand(d), f = hz(m); v = v || 1; onde('triangle', f, t, Math.max(0.35, duree * 1.1), 0.24 * v, 0.008); onde('sine', f * 2, t, Math.max(0.25, duree * 0.7), 0.08 * v, 0.006); };
  S.tic = function (d, fort) { if (S.muet || !ouvrir()) return; onde('triangle', fort ? 1500 : 1100, quand(d), 0.06, fort ? 0.3 : 0.18, 0.001); };
  S.fete = function () { [60, 64, 67, 72].forEach(function (m, i) { S.lame(m, i * 0.12, 0.7); }); };
  function partir() { S.taire(); S.silence(); if (S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  return S;
})();
