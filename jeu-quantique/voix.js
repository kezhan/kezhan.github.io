/* La voix du chat et les petits bruits. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  var BRUITS = {
    pose: function () { note(330, 0, 0.12, 0.06); note(660, 0.01, 0.07, 0.03); }, tac: function () { note(990, 0, 0.09, 0.06, 'triangle'); }, pluie: function () { for (var i = 0; i < 14; i++) note(700 + 90 * ((i * 5) % 7), i * 0.05, 0.05, 0.025, 'triangle'); },
    claire: function () { note(1319, 0, 0.7, 0.05); }, grave: function () { note(392, 0, 0.9, 0.09); note(784, 0, 0.5, 0.03); }, tombe: function () { [300, 240, 180, 120].forEach(function (f, i) { note(f, i * 0.07, 0.12, 0.06, 'triangle'); }); },
    ploc: function () { note(240, 0, 0.16, 0.05, 'triangle'); note(200, 0.1, 0.2, 0.05, 'triangle'); }, bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 0.05); }); }
  };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
