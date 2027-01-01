/* La voix du conteur et les petits bruits du théâtre. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t.replace(/Māui/g, 'Maoui').replace(/ā/g, 'a').replace(/ × (?=\d)/g, ' fois ').replace(/ − (?=\d)/g, ' moins ').replace(/ = (?=\d)/g, ' égale ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  var BRUITS = { pose: function () { note(330, 0, 0.12, 0.07); note(495, 0.02, 0.12, 0.03); }, pas: function () { note(240, 0, 0.07, 0.04, 'triangle'); }, non: function () { note(200, 0, 0.14, 0.04, 'triangle'); }, eau: function () { note(300, 0, 0.18, 0.04); note(220, 0.1, 0.22, 0.04); }, trait: function () { note(900, 0, 0.09, 0.04); note(500, 0.08, 0.12, 0.04); }, toc: function () { note(150, 0, 0.07, 0.09, 'triangle'); note(130, 0.09, 0.07, 0.07, 'triangle'); }, foudre: function () { [90, 70, 55, 80].forEach(function (f, i) { note(f, i * 0.09, 0.32, 0.09, 'sawtooth'); }); }, magie: function () { [660, 880, 990, 1320].forEach(function (f, i) { note(f, i * 0.08, 0.35, 0.035); }); }, juste: function () { [392, 494, 587, 784].forEach(function (f, i) { note(f, i * 0.11, 0.4, 0.05); }); } };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
