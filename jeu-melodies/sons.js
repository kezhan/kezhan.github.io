// La boîte à mélodies : les sons. Tout est fabriqué ici (Web Audio), rien n'est téléchargé. Les mêmes fonctions servent au jeu
// et au contrôle hors ligne (outils/ecouter.js, avec un OfflineAudioContext).
//   var table = Sons.table(ctx)                          la table de mixage : volume, un peu d'écho, limiteur
//   Sons.note(ctx, sortie, timbre, midi, t, duree, vol)  une note ; t et duree en secondes, vol de 0 à 1
(function (racine) {
  'use strict';
  var S = {}, cordes = {};
  function freq(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  S.freq = freq;
  S.table = function (ctx) {
    var entree = ctx.createGain(), volume = ctx.createGain(), limite = ctx.createDynamicsCompressor(), echo = ctx.createConvolver(), part = ctx.createGain();
    var n = Math.floor(ctx.sampleRate * 1.1), b = ctx.createBuffer(2, n, ctx.sampleRate), c, i, d, x = 7, bas;
    for (c = 0; c < 2; c++) { d = b.getChannelData(c); bas = 0; for (i = 0; i < n; i++) { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; bas += 0.35 * (x / 1073741824 - 1 - bas); d[i] = bas * Math.pow(1 - i / n, 3.2); } }
    echo.buffer = b; part.gain.value = 0.22;
    limite.threshold.value = -12; limite.knee.value = 10; limite.ratio.value = 10; limite.attack.value = 0.003; limite.release.value = 0.2;
    volume.gain.value = 0.55;
    entree.connect(volume); entree.connect(echo); echo.connect(part); part.connect(volume); volume.connect(limite); limite.connect(ctx.destination);
    return { entree: entree, volume: volume };
  };
  // une onde qui s'éteint (lame, bois, cloche)
  function frappe(ctx, out, type, f, t, dur, v, attaque) {
    if (f > ctx.sampleRate * 0.45) return;
    var o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type; o.frequency.value = f;
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(v, t + (attaque || 0.004)); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(out); o.start(t); o.stop(t + dur + 0.03);
  }
  // une onde tenue (flûte, accordéon)
  function tenue(ctx, out, t, dur, v, attaque, relache) {
    var g = ctx.createGain(); g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(v, t + attaque); g.gain.setValueAtTime(v, Math.max(t + attaque, t + dur - 0.02)); g.gain.linearRampToValueAtTime(0.0001, Math.max(t + attaque, t + dur - 0.02) + relache);
    g.connect(out); return { g: g, fin: Math.max(t + attaque, t + dur) + relache + 0.03 };
  }
  function osc(ctx, out, type, f, t, fin, desaccord) { var o = ctx.createOscillator(); o.type = type; o.frequency.value = f; if (desaccord) o.detune.value = desaccord; o.connect(out); o.start(t); o.stop(fin); return o; }
  // la corde pincée (Karplus et Strong), calculée une fois par note
  function corde(ctx, m) {
    var cle = m + '/' + ctx.sampleRate; if (cordes[cle]) return cordes[cle];
    var sr = ctx.sampleRate, f = freq(m), per = sr / f, N = Math.floor(per - 0.5), frac = per - 0.5 - N, n = Math.floor(sr * 1.7), b = ctx.createBuffer(1, n, sr), d = b.getChannelData(0), l = new Float32Array(N + 1), i, p = 0, x = 12345, y = 0, k, a, prec = 0, max = 0, k0 = 0;
    for (i = 0; i <= N; i++) { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; y += 0.5 * (x / 1073741824 - 1 - y); l[i] = y; k0 += y / (N + 1); }
    for (i = 0; i <= N; i++) l[i] -= k0;      // pas de composante continue
    var perte = Math.pow(0.001, 1 / (f * (m < 60 ? 2.6 : 1.9)));
    for (i = 0; i < n; i++) { a = l[p]; k = (p + 1) % (N + 1); d[i] = a; var s = l[p] * (1 - frac) + prec * frac; prec = l[p]; l[p] = perte * 0.5 * (s + (l[k] * (1 - frac) + a * frac)); p = k; if (Math.abs(a) > max) max = Math.abs(a); }
    for (i = 0; i < n; i++) d[i] = d[i] / max * (i > n - 2000 ? (n - i) / 2000 : 1);
    return (cordes[cle] = b);
  }
  var T = S.TIMBRES = {
    boite: { nom: 'boîte à musique', jouer: function (ctx, out, m, t, dur, v) {
      var f = freq(m), l = m < 66 ? 1.9 : 1.5;
      frappe(ctx, out, 'sine', f, t, l, 0.34 * v); frappe(ctx, out, 'sine', f * 2.003, t, l * 0.45, 0.10 * v); frappe(ctx, out, 'triangle', f, t, 0.35, 0.10 * v);
      frappe(ctx, out, 'sine', f * 5.9, t, 0.11, 0.05 * v, 0.002); if (m < 66) frappe(ctx, out, 'sine', f * 3.01, t, 0.6, 0.08 * v);
    } },
    flute: { nom: 'flûte', jouer: function (ctx, out, m, t, dur, v) {
      var f = freq(m), e = tenue(ctx, out, t, Math.max(0.14, dur * 0.94), 0.3 * v, 0.05, 0.09), g2 = ctx.createGain(), vib = ctx.createOscillator(), p = ctx.createGain(), o;
      g2.gain.value = 0.22; g2.connect(e.g); o = osc(ctx, e.g, 'sine', f, t, e.fin); osc(ctx, g2, 'triangle', f * 2, t, e.fin);
      vib.frequency.value = 5; p.gain.setValueAtTime(0, t); p.gain.linearRampToValueAtTime(f * 0.006, t + 0.35); vib.connect(p); p.connect(o.frequency); vib.start(t); vib.stop(e.fin);
    } },
    xylo: { nom: 'xylophone', jouer: function (ctx, out, m, t, dur, v) {
      var f = freq(m), l = m < 66 ? 0.8 : 0.55; frappe(ctx, out, 'sine', f, t, l, 0.5 * v, 0.003); frappe(ctx, out, 'sine', f * 3.98, t, 0.12, 0.13 * v, 0.002); frappe(ctx, out, 'triangle', f, t, 0.16, 0.12 * v, 0.003);
    } },
    guitare: { nom: 'guitare', jouer: function (ctx, out, m, t, dur, v) {
      var s = ctx.createBufferSource(), g = ctx.createGain(); s.buffer = corde(ctx, m); g.gain.value = 0.62 * v * (m > 62 ? 1 + (m - 62) / 26 : 1); s.connect(g); g.connect(out); s.start(t);
    } },
    accordeon: { nom: 'accordéon', jouer: function (ctx, out, m, t, dur, v) {
      var f = freq(m), e = tenue(ctx, out, t, Math.max(0.14, dur * 0.94), 0.12 * v, 0.045, 0.08), p = ctx.createBiquadFilter(); p.type = 'lowpass'; p.frequency.value = Math.min(6000, 900 + f * 3); p.connect(e.g);
      osc(ctx, p, 'sawtooth', f, t, e.fin, -6); osc(ctx, p, 'sawtooth', f, t, e.fin, 6); osc(ctx, p, 'square', f * 2, t, e.fin, 2);
    } }
  };
  S.note = function (ctx, out, timbre, m, t, dur, vol) { (T[timbre] || T.boite).jouer(ctx, out, m, t, dur, vol === undefined ? 0.8 : vol); };
  function souffle(ctx, out, t, dur, f, v) {
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i, s = ctx.createBufferSource(), p = ctx.createBiquadFilter(), g = ctx.createGain();
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / k);
    s.buffer = b; p.type = 'bandpass'; p.frequency.value = f; p.Q.value = 1.4; g.gain.value = v; s.connect(p); p.connect(g); g.connect(out); s.start(t);
  }
  // les petits bruits du jeu
  S.EFFETS = {
    tic: function (c, o, t) { souffle(c, o, t, 0.035, 3000, 0.5); },
    clic: function (c, o, t) { frappe(c, o, 'triangle', 330, t, 0.08, 0.16); souffle(c, o, t, 0.03, 2200, 0.12); },
    plop: function (c, o, t) { var x = c.createOscillator(), g = c.createGain(); x.frequency.setValueAtTime(260, t); x.frequency.exponentialRampToValueAtTime(620, t + 0.1); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.2, t + 0.01); g.gain.exponentialRampToValueAtTime(0.0001, t + 0.14); x.connect(g); g.connect(o); x.start(t); x.stop(t + 0.16); },
    tiroir: function (c, o, t) { souffle(c, o, t, 0.12, 700, 0.2); frappe(c, o, 'triangle', 170, t + 0.08, 0.1, 0.16); },
    oups: function (c, o, t) { S.note(c, o, 'guitare', 55, t, 0.2, 0.5); S.note(c, o, 'guitare', 52, t + 0.17, 0.3, 0.5); },
    oui: function (c, o, t) { [79, 84, 88, 91].forEach(function (m, i) { S.note(c, o, 'boite', m, t + i * 0.075, 0.3, 0.5); }); },
    piece: function (c, o, t) { souffle(c, o, t, 0.05, 1500, 0.3); [60, 67, 72, 76, 79, 84].forEach(function (m, i) { S.note(c, o, 'boite', m, t + 0.12 + i * 0.09, 0.3, 0.55); }); }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = S; else racine.Sons = S;
})(typeof window !== 'undefined' ? window : this);
