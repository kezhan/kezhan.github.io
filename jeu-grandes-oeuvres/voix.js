/* La voix qui lit, et trois petits bruits. S.dire(phrase), S.taire(), S.couper(vrai ou faux), S.bruit('oui' | 'non' | 'pose'). Rien ne sonne quand le son est coupé ou la page cachée. */
(function () {
  'use strict';
  var S = { muet: false }, fr = null, ctx = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); fr = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance || !t) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (fr) u.voice = fr; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  S.couper = function (m) { S.muet = m; if (m) { S.taire(); try { if (ctx) ctx.suspend(); } catch (e) { /* rien */ } } };
  S.bruit = function (q) {
    var l = { oui: [[523, 0], [659, 0.09], [784, 0.18]], non: [[196, 0]], pose: [[262, 0]] }[q]; if (S.muet || document.hidden || !l) return;
    try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (n) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + 0.01 + n[1]; o.type = 'triangle'; o.frequency.value = n[0]; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.09, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0006, t + 0.45); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + 0.5); }); } catch (e) { /* sans son */ }
  };
  document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); }); window.addEventListener('pagehide', S.taire);
  window.Voix = S;
})();
