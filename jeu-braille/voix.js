/* La voix, et le toucher rendu en sons : un point levé tinte (aigu en haut, grave en bas ; à gauche ou à droite dans les oreilles), un creux ne fait presque rien. Un seul bouton coupe tout. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(String(t).replace(/ × /g, ' fois ').replace(/ = /g, ' égale ').replace(/[«»]/g, '')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type, cote) {
    ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume();
    var o = ctx.createOscillator(), g = ctx.createGain(), p = ctx.createStereoPanner ? ctx.createStereoPanner() : null, T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T);
    g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.008); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); if (p) { p.pan.value = cote || 0; g.connect(p); p.connect(ctx.destination); } else g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03);
  }
  var BRUITS = { pas: function () { note(520, 0, 0.1, 0.05); }, non: function () { note(220, 0, 0.16, 0.05, 'triangle'); note(196, 0.1, 0.18, 0.05, 'triangle'); }, juste: function () { [523.25, 659.26, 783.99].forEach(function (f, i) { note(f, i * 0.09, 0.32, 0.05); }); }, fini: function () { [523.25, 659.26, 783.99, 1046.5, 1318.5, 1568].forEach(function (f, i) { note(f, i * 0.1, 0.5, 0.05); }); } };
  S.bruit = function (n) { if (S.muet || document.hidden) return; try { BRUITS[n](); } catch (e) { /* sans son */ } };
  S.point = function (p, leve) { try { if (navigator.vibrate && leve) navigator.vibrate(22); } catch (e) { /* sans vibreur */ } if (S.muet || document.hidden) return; try { if (leve) note([880, 659.26, 493.88][(p - 1) % 3], 0, 0.22, 0.11, 'triangle', p > 3 ? 0.7 : -0.7); else note(120, 0, 0.05, 0.03, 'sine', p > 3 ? 0.7 : -0.7); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
