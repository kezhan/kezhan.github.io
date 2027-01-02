/* La voix de Margot et les petits sons, fabriqués ici. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, sortie = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return (S.langue === 'en' ? /^en/i : /^fr/i).test(v.lang); }); voix = l.filter(function (v) { return (S.langue === 'en' ? /en[-_]GB/i : /fr[-_]FR/i).test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  S.langue = 'fr'; try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } if (sortie && ctx) try { sortie.gain.setTargetAtTime(0, ctx.currentTime, 0.02); } catch (e) { /* rien */ } sortie = null; };
  S.dire = function (t) {
    try { speechSynthesis.cancel(); } catch (e) { return false; } if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return false;
    try { var u = new SpeechSynthesisUtterance(t); u.lang = S.langue === 'en' ? 'en-GB' : 'fr-FR'; if (S.entier) u.consigne = ''; choisir(); if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); return true; } catch (e) { return false; }
  };
  function pret() { if (S.muet || document.hidden) return false; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createGain(); sortie.connect(ctx.destination); } return true; } catch (e) { return false; } }
  function note(f, r, d, a, type) { var t = ctx.currentTime + r, g = ctx.createGain(), o = ctx.createOscillator(); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(a, t + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, t + d); g.connect(sortie); o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); o.connect(g); o.start(t); o.stop(t + d + 0.05); return o; }
  var BRUITS = {
    goutte: function () { note(587, 0, 0.18, 0.06); note(784, 0.07, 0.24, 0.05); }, papier: function () { note(260, 0, 0.07, 0.05, 'triangle'); note(390, 0.05, 0.07, 0.04, 'triangle'); },
    non: function () { note(230, 0, 0.16, 0.04, 'triangle'); note(200, 0.1, 0.18, 0.04, 'triangle'); }, juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.4, 0.05); }); }
  };
  S.bruit = function (n) { if (!pret()) return; try { BRUITS[n](); } catch (e) { /* sans son */ } };
  S.note = function (f, force) { if (!pret()) return; force = force || 1; try { note(f, 0, 1.1, 0.09 * force, 'triangle'); note(f * 2, 0, 0.5, 0.025 * force * force); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
