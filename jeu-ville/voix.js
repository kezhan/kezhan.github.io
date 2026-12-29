/* The voice of the city and its small noises (same pattern as ile-des-jeux/village/voix.js). One button silences everything; leaving the page too.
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
    pas: function () { souffle(0, 0.05, 0.03, 900); }, klaxon: function () { note(415, 0, 0.16, 0.05, 'square'); note(523, 0, 0.16, 0.04, 'square'); note(415, 0.2, 0.22, 0.05, 'square'); note(523, 0.2, 0.22, 0.04, 'square'); }, boing: function () { [220, 330, 250, 300, 270].forEach(function (f, i) { note(f, i * 0.06, 0.12, 0.07 - i * 0.012, 'triangle'); }); },
    portiere: function () { souffle(0, 0.12, 0.2, 260); note(98, 0.02, 0.12, 0.09); }, moteur: function () { [70, 92, 118].forEach(function (f, i) { note(f, i * 0.1, 0.3, 0.05, 'sawtooth'); }); }, portail: function () { [262, 330, 392, 523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.07, 0.7, 0.03); }); }, tic: function () { note(1200, 0, 0.04, 0.03, 'triangle'); }, saut: function () { note(300, 0, 0.1, 0.04); note(450, 0.05, 0.12, 0.03); },
    piece: function () { note(1480, 0, 0.25, 0.04); note(2217, 0.02, 0.3, 0.025); }, non: function () { note(240, 0, 0.16, 0.05, 'triangle'); note(200, 0.1, 0.18, 0.05, 'triangle'); }, porte: function () { note(392, 0, 0.14, 0.05, 'triangle'); note(523, 0.09, 0.2, 0.05, 'triangle'); }, juste: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.09, 0.3, 0.05); }); }, fete: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.4, 0.05); }); }
  };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
