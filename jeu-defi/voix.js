/* La voix du défi du jour, ses petits sons, et son oreille. Un seul bouton coupe tout ; quitter la page fait taire et ferme le micro.
 * Le micro : le son est mesuré sur l'appareil, au moment même (Physique.mesurer, de jeu-son). Il n'est ni gardé, ni envoyé. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, micro = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  // une question écrite en anglais (« Derrière un mot ») se dit avec une voix anglaise
  function anglaise() { var l = speechSynthesis.getVoices().filter(function (v) { return /^en/i.test(v.lang); }); return l.filter(function (v) { return /en[-_]GB/i.test(v.lang); })[0] || l[0] || null; }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  function contexte() { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); return ctx; }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t, lg) { S.taire(); if (S.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = lg === 'en' ? 'en-GB' : 'fr-FR'; var v = lg === 'en' ? anglaise() : voix; if (v) u.voice = v; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, t, d, a, type) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.01); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  var BRUITS = { pas: function () { note(520, 0, 0.1, 0.05); }, choix: function () { note(440, 0, 0.12, 0.05); note(660, 0.06, 0.14, 0.04); }, non: function () { note(220, 0, 0.16, 0.05, 'triangle'); note(196, 0.1, 0.18, 0.05, 'triangle'); }, juste: function () { [523.25, 659.26, 783.99, 1046.5].forEach(function (f, i) { note(f, i * 0.09, 0.32, 0.05); }); }, fini: function () { [784, 784, 1046.5].forEach(function (f, i) { note(f, i * 0.22, 0.4, 0.08); }); },
    tic: function () { note(1050, 0, 0.06, 0.08, 'triangle'); },
    'do': function () { [[1, 0.2], [2, 0.08], [3, 0.04], [4, 0.018]].forEach(function (h) { note(261.63 * h[0], 0, 2.6 / Math.sqrt(h[0]), h[1]); }); } };      // le do du milieu du piano, et ses premiers harmoniques
  S.bruit = function (n) { if (S.muet || document.hidden) return false; try { contexte(); BRUITS[n](); return true; } catch (e) { return false; } };

  /* ---------- l'oreille ---------- */
  S.entend = function () { return !!micro; };
  S.fermer = function () { if (!micro) return; clearInterval(micro.minuteur); micro.flux.getTracks().forEach(function (t) { t.stop(); }); try { micro.source.disconnect(); } catch (e) { /* déjà fermé */ } micro = null; };
  // chaque dixième de seconde : suivi(fréquence, ou 0 si l'on n'entend pas de note claire). refus() si le micro est refusé ou absent
  S.ecouter = function (suivi, refus) {
    S.fermer(); S.taire(); var encore = true; S.annuler = function () { encore = false; };
    try { contexte(); navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false } }).then(function (flux) {
      if (!encore || document.hidden) { flux.getTracks().forEach(function (t) { t.stop(); }); return; }
      var source = ctx.createMediaStreamSource(flux), a = ctx.createAnalyser(), b; a.fftSize = 4096; b = new Float32Array(a.fftSize); source.connect(a);
      micro = { flux: flux, source: source, minuteur: setInterval(function () { a.getFloatTimeDomainData(b); var i, s = 0; for (i = 0; i < b.length; i++) s += b[i] * b[i]; suivi(Math.sqrt(s / b.length) < 0.004 ? 0 : window.Physique.mesurer(b, ctx.sampleRate, 70, 2200)); }, 100) };
    }, refus); } catch (e) { refus(e); }
  };
  S.partir = function () { S.taire(); if (S.annuler) S.annuler(); S.fermer(); };
  window.addEventListener('pagehide', S.partir); document.addEventListener('visibilitychange', function () { if (document.hidden) S.partir(); });
  return S;
})();
