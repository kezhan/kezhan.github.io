/* Ce qui s'entend : la voix du film, les petits bruits, et une musique très douce, inventée au fur et à mesure par l'appareil (rien n'est téléchargé).
 *   Son.dire(texte, { calme, fin }) : la voix ; fin() à la dernière syllabe. Rend faux si aucune voix ne peut parler.   Son.parle() : la voix est-elle en train de parler ?
 *   Son.bruit('juste')   Son.musique({ gamme, tempo, base, timbre }) ou null   Son.muet, Son.sansMusique
 * La musique reste loin sous la voix, et baisse encore quand elle parle. Quitter ou cacher la page fait tout taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false, sansMusique: false }, ctx = null, voix = null, fil = null, tapis = null, air = null, prochaine = 0, pas = 0, horloge = 0, graine = 5;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { fil = null; try { speechSynthesis.cancel(); } catch (e) { /* rien */ } baisser(); };
  S.dire = function (t, o) {
    o = o || {}; S.taire(); if (S.muet || document.hidden || !t || !window.speechSynthesis || !window.SpeechSynthesisUtterance) return false;
    try {
      var u = new SpeechSynthesisUtterance(t), moi = fil = { u: u, t: performance.now(), dit: false }; u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = o.calme ? 0.78 : 0.95; u.onstart = function () { moi.dit = true; };
      u.onend = u.onerror = function () { if (fil !== moi) return; fil = null; baisser(); if (o.fin) o.fin(moi.dit); }; speechSynthesis.speak(u); baisser(); return true;
    } catch (e) { fil = null; return false; }
  };
  // une voix annoncée qui ne commence pas (aucune voix installée) ne retient pas le film
  S.parle = function () { return !!fil && (fil.dit || performance.now() - fil.t < 1500); };
  function pret() { if (S.muet || document.hidden) return false; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); return ctx.state !== 'closed'; } catch (e) { return false; } }
  function note(f, r, d, a, type, vers, douce) { var t = Math.max(ctx.currentTime, r), g = ctx.createGain(), o = ctx.createOscillator(); g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(a, t + (douce || 0.008)); g.gain.exponentialRampToValueAtTime(0.0002, t + d); o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); o.connect(g); g.connect(vers || ctx.destination); o.start(t); o.stop(t + d + 0.05); return o; }
  function souffle(d, f, a) { var n = Math.floor(ctx.sampleRate * d), b = ctx.createBuffer(1, n, ctx.sampleRate), x = b.getChannelData(0), i, s = ctx.createBufferSource(), p = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime; for (i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n); s.buffer = b; p.type = 'lowpass'; p.frequency.setValueAtTime(f, t); p.frequency.linearRampToValueAtTime(f * 2.4, t + d * 0.5); g.gain.value = a; s.connect(p); p.connect(g); g.connect(ctx.destination); s.start(t); }
  var BRUITS = {
    juste: function (t) { [523, 659, 784, 1047].forEach(function (f, i) { note(f, t + i * 0.08, 0.5, 0.06); }); }, trouve: function (t) { note(784, t, 0.35, 0.07); note(1175, t + 0.07, 0.4, 0.05); }, non: function (t) { note(220, t, 0.2, 0.06, 'triangle'); note(196, t + 0.1, 0.22, 0.05, 'triangle'); },
    clic: function (t) { note(620, t, 0.07, 0.05, 'triangle'); }, goutte: function (t) { note(480, t, 0.2, 0.08).frequency.exponentialRampToValueAtTime(1100, t + 0.09); }, vague: function () { souffle(1.8, 420, 0.22); }, vent: function () { souffle(1.4, 700, 0.12); }, lever: function (t) { [262, 330, 392, 523, 659].forEach(function (f, i) { note(f, t + i * 0.11, 0.8, 0.05, 'sine', null, 0.04); }); }
  };
  // une corde pincée : la note, et ses harmoniques de plus en plus faibles, qui s'éteignent les premières
  BRUITS.corde = function (t, f) { for (var n = 1; n <= 7; n++) if (f * n < 9000) note(f * n, t, 2.6 / Math.sqrt(n), 0.13 / Math.pow(n, 1.25), 'sine', null, 0.004); }; BRUITS.ferme = function (t) { note(150, t, 0.14, 0.12, 'triangle'); note(95, t + 0.02, 0.18, 0.1, 'triangle'); };
  S.bruits = Object.keys(BRUITS); S.bruit = function (n) { var q = String(n).split(':'); if (pret()) try { BRUITS[q[0]](ctx.currentTime, +q[1] || 220); } catch (e) { /* sans son */ } };

  /* ---------- la musique : une note de temps en temps, sur la gamme du film, et un accord long dessous ---------- */
  function alea() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  function volume() { return S.muet || S.sansMusique || !air ? 0 : fil ? 0.16 : 0.4; }
  function baisser() { if (tapis && ctx) try { tapis.gain.setTargetAtTime(volume(), ctx.currentTime, 0.35); } catch (e) { /* rien */ } }
  function jouer() {
    if (!air || S.muet || S.sansMusique || !ctx || document.hidden) return; var G = air.gamme, d = 60 / air.tempo;
    while (prochaine < ctx.currentTime + 1.2) {
      var t = Math.max(prochaine, ctx.currentTime + 0.05), n = G.length;
      if (pas % 8 === 0) { var r = [0, 3, 4, 0, 1, 4][Math.floor(pas / 8) % 6]; [0, 2, 4].forEach(function (k) { note(hz(air.base - 12 + G[(r + k) % n] + 12 * Math.floor((r + k) / n)), t, d * 9, 0.035, 'sine', tapis, d * 2); }); }
      if (alea() < (pas % 2 ? 0.35 : 0.7)) { air.ou = Math.max(0, Math.min(2 * n - 1, (air.ou === undefined ? n : air.ou) + Math.round(alea() * 4 - 2))); var h = hz(air.base + G[air.ou % n] + 12 * Math.floor(air.ou / n)); note(h, t, d * (air.timbre === 'corde' ? 2.2 : 3.4), 0.06, air.timbre === 'corde' ? 'triangle' : 'sine', tapis, air.timbre === 'flute' ? 0.12 : 0.01); if (air.timbre === 'boite') note(h * 3, t, d * 1.2, 0.012, 'sine', tapis); }
      pas++; prochaine = t + d;
    }
  }
  S.musique = function (a) { air = a; pas = 0; graine = 5; if (tapis) try { var v = tapis; v.gain.setTargetAtTime(0, ctx.currentTime, 0.3); setTimeout(function () { v.disconnect(); }, 1500); } catch (e) { /* rien */ } tapis = null; clearInterval(horloge); if (!a || !pret()) return; try { tapis = ctx.createGain(); tapis.gain.value = 0; tapis.connect(ctx.destination); prochaine = ctx.currentTime + 0.2; baisser(); horloge = setInterval(jouer, 400); } catch (e) { /* sans son */ } };
  S.regler = function () { if (S.muet) S.taire(); if (air && !S.muet && !S.sansMusique && !tapis) { var a = air; S.musique(a); } baisser(); };
  S.volume = volume;
  function dormir() { S.taire(); if (ctx && ctx.state === 'running') ctx.suspend(); } window.addEventListener('pagehide', dormir); document.addEventListener('visibilitychange', function () { if (document.hidden) dormir(); else if (air && ctx) ctx.resume(); });
  return S;
})();
