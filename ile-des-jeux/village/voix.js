/* The voice of the village and its small noises (same pattern as jeu-habiter/voix.js). One button silences everything; leaving the page too.
 * Son.dire(text) ; Son.redire() says the last text again ; Son.bruit(name). A browser refuses to speak before the first touch: the text waits for it. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  var dernier = '', touche = false, attend = '';
  S.redire = function () { if (dernier) S.dire(dernier); };
  window.addEventListener('pointerup', function () { if (touche) return; touche = true; var t = attend; attend = ''; if (t) setTimeout(function () { if (dernier === t) S.dire(t); }, 60); }, true); window.addEventListener('keydown', function () { touche = true; }, true);
  S.dire = function (t) { dernier = t; if (!touche) attend = t; S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  function souffle(t, d, a, f) { var n = Math.floor(ctx.sampleRate * d), b = ctx.createBuffer(1, n, ctx.sampleRate), x = b.getChannelData(0), i, s = ctx.createBufferSource(), q = ctx.createBiquadFilter(), g = ctx.createGain(); for (i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n); s.buffer = b; q.type = 'bandpass'; q.frequency.value = f; g.gain.value = a; s.connect(q); q.connect(g); g.connect(ctx.destination); s.start(ctx.currentTime + t); }
  var BRUITS = {
    pas: function () { note(330, 0, 0.1, 0.04); }, coupe: function () { souffle(0, 0.14, 0.12, 3800); }, eau: function () { souffle(0, 0.7, 0.1, 700); souffle(0.3, 0.8, 0.07, 1200); }, pate: function () { souffle(0, 0.16, 0.09, 320); }, tic: function () { note(1200, 0, 0.04, 0.03, 'triangle'); }, four: function () { souffle(0, 0.5, 0.1, 240); },
    piece: function () { note(1480, 0, 0.25, 0.04); note(2217, 0.02, 0.3, 0.025); }, non: function () { note(240, 0, 0.16, 0.05, 'triangle'); note(200, 0.1, 0.18, 0.05, 'triangle'); }, porte: function () { note(392, 0, 0.14, 0.05, 'triangle'); note(523, 0.09, 0.2, 0.05, 'triangle'); }, juste: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.09, 0.3, 0.05); }); }, fete: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.4, 0.05); }); }
  };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
