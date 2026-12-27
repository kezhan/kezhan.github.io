/* La voix du labo, et deux petits bruits doux. Une seule phrase à la fois ; tout se tait quand on quitte ou qu'on cache la page. */
window.Voix = (function () {
  'use strict';
  var V = { muet: false }, voix = null, ctx = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  V.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  V.dire = function (t) { V.taire(); if (V.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function note(f, d, r) { try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); var t = ctx.currentTime + (r || 0), o = ctx.createOscillator(), g = ctx.createGain(); o.type = 'sine'; o.frequency.setValueAtTime(f, t); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.07, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0004, t + d); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + d + 0.03); } catch (e) { /* sans son */ } }
  V.clic = function () { if (!V.muet && !document.hidden) note(420, 0.12); };
  V.bravo = function () { if (!V.muet && !document.hidden) [392, 494, 587, 784].forEach(function (f, i) { note(f, 0.4, i * 0.11); }); };
  function partir() { V.taire(); if (ctx) try { ctx.suspend(); } catch (e) { /* rien */ } }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  return V;
})();
