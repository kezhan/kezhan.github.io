/* La voix de Zita, les petits bruits et les musiques. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, air = null, suivi = 0;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.tais = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.taire = function () { S.tais(); S.musique(null); };
  S.dire = function (t) { S.tais(); if (S.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  // une musique à la fois ; avance(part) pendant, fin(manquee) après
  S.musique = function (f, avance, fin) {
    clearInterval(suivi); if (air) { air.onended = air.onerror = null; air.pause(); air = null; } if (!f) return; S.tais();
    var a = air = new Audio(f), fini = false; a.muted = S.muet; function bout(rate) { if (fini || air !== a) return; fini = true; clearInterval(suivi); air = null; if (!rate) avance(1); fin(rate); }
    a.onended = function () { bout(false); }; a.onerror = function () { bout(true); }; suivi = setInterval(function () { if (a.duration) avance(a.currentTime / a.duration); }, 120); var p = a.play(); if (p && p.catch) p.catch(function () { bout(true); });
  };
  S.reglerMuet = function (m) { S.muet = m; if (m) S.tais(); if (air) air.muted = m; };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  var BRUITS = { pose: function () { note(330, 0, 0.12, 0.07); note(660, 0.01, 0.07, 0.03); }, roule: function () { [520, 430, 350].forEach(function (f, i) { note(f, i * 0.06, 0.1, 0.04, 'triangle'); }); }, droit: function () { note(660, 0, 0.22, 0.05); note(990, 0.09, 0.26, 0.04); }, non: function () { note(200, 0, 0.16, 0.05, 'triangle'); note(170, 0.1, 0.18, 0.05, 'triangle'); }, juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 0.05); }); }, timbre: function () { note(120, 0, 0.16, 0.12, 'triangle'); note(784, 0.14, 0.3, 0.05); note(1047, 0.24, 0.4, 0.05); } };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); BRUITS[n](); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
