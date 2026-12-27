/* La voix et les petits bruits : tout est fabriqué ici (Web Audio). La voix s'arrête dès qu'on quitte la page, qu'on la cache ou qu'on coupe le son. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, sortie = null, voix = null, tic = 0;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) {
    S.taire(); if (S.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return;
    try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ }
  };
  S.ouvrir = function () { try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createDynamicsCompressor(); sortie.connect(ctx.destination); } return true; } catch (e) { ctx = null; return false; } };
  function verre(f, d, v, duree) {      // un tintement
    if (S.muet || !S.ouvrir()) return; var t = ctx.currentTime + 0.01 + (d || 0); [[1, 1], [2.76, 0.35], [5.4, 0.12]].forEach(function (h) { var o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.value = f * h[0]; g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(v * h[1], t + 0.004); g.gain.exponentialRampToValueAtTime(0.0001, t + duree / h[0] + 0.05); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.1); });
  }
  S.range = function (n) { var t = Date.now(); if (t - tic < 110) return; tic = t; verre([1047, 1175, 1319, 1568, 1760][n % 5], 0, 0.035, 0.35); };      // une particule se range
  S.touche = function () { verre(880, 0, 0.09, 0.25); };
  S.naissance = function () { verre(523, 0, 0.1, 0.5); };
  S.oui = function () { verre(1047, 0, 0.14, 0.5); verre(1568, 0.09, 0.14, 0.7); };
  S.non = function () { verre(294, 0, 0.12, 0.3); };
  S.fete = function () { [784, 988, 1175, 1568].forEach(function (f, i) { verre(f, i * 0.12, 0.13, 0.9); }); };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
