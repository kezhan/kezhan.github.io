/* La voix de Minerve et les petits bruits. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null;
  function choisir() { try { var a = window.Langues && Langues.active ? Langues.langue : 'fr', l = speechSynthesis.getVoices().filter(function (v) { return v.lang.slice(0, 2).toLowerCase() === a; }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  var BRUITS = { roule: function () { for (var i = 0; i < 9; i++) note(260 + 70 * ((i * 5) % 4), i * 0.075, 0.06, 0.035, 'triangle'); },  pose: function () { note(330, 0, 0.12, 0.07); note(660, 0.01, 0.07, 0.03); }, enleve: function () { note(520, 0, 0.1, 0.06); note(780, 0.05, 0.09, 0.04); }, droit: function () { note(660, 0, 0.22, 0.05); note(990, 0.09, 0.26, 0.04); }, part: function () { [440, 550, 660].forEach(function (f, i) { note(f, i * 0.07, 0.16, 0.05); }); }, non: function () { note(200, 0, 0.16, 0.05, 'triangle'); note(170, 0.1, 0.18, 0.05, 'triangle'); }, juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 0.05); }); }, machine: function () { [150, 190, 150].forEach(function (f, i) { note(f, i * 0.12, 0.1, 0.04, 'triangle'); }); note(880, 0.42, 0.2, 0.05); } };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
