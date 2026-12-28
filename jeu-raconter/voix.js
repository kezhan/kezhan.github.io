/* La voix de Blabla le toucan, et les petits bruits de la salle. Un seul bouton coupe tout ; quitter la page fait taire. Rien n'est enregistré : le jeu parle, il n'écoute pas. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = {}, tour = 0, garde = 0, RAPIDE = /[?&]presse/.test(location.search);
  function trouver(lg) { if (voix[lg]) return voix[lg]; try { var l = speechSynthesis.getVoices().filter(function (v) { return v.lang.slice(0, 2).toLowerCase() === lg.slice(0, 2).toLowerCase(); }); voix[lg] = l.filter(function (v) { return v.lang.replace('_', '-') === lg; })[0] || l[0] || null; } catch (e) { /* sans voix */ } return voix[lg] || null; }
  try { speechSynthesis.addEventListener('voiceschanged', function () { voix = {}; }); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { tour++; clearTimeout(garde); try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  // le temps qu'il faut pour dire un texte, quand la voix est coupée ou absente
  S.duree = function (t, vite) { return RAPIDE ? 15 : Math.max(1300, 500 + t.length * 72 / (vite || 1)); };
  // o : lg la langue, vite, haut (la voix qui monte), fin : appelée quand c'est dit, même sans voix
  S.dire = function (t, o) {
    o = o || {}; S.taire(); var ici = tour, fini = false, fin = function () { if (fini || ici !== tour) return; fini = true; clearTimeout(garde); if (o.fin) o.fin(); };
    var parle = !(S.muet || document.hidden || !window.SpeechSynthesisUtterance); if (parle) try { var u = new SpeechSynthesisUtterance(t), v = trouver(o.lg || 'fr-FR'); u.lang = o.lg || 'fr-FR'; if (v) u.voice = v; u.rate = 0.95 * (o.vite || 1); u.pitch = o.haut || 1; u.onend = fin; speechSynthesis.speak(u); } catch (e) { parle = false; }
    if (o.fin) garde = setTimeout(fin, S.duree(t, o.vite) * (parle && trouver(o.lg || 'fr-FR') && !RAPIDE ? 2.2 : 1));      // une voix peut oublier de dire qu'elle a fini
  };
  function note(f, t, d, a, type, g2) { var o = ctx.createOscillator(), g = ctx.createGain(), T = ctx.currentTime + t; o.type = type || 'sine'; o.frequency.setValueAtTime(f, T); if (g2) o.frequency.exponentialRampToValueAtTime(g2, T + d); g.gain.setValueAtTime(0.0001, T); g.gain.exponentialRampToValueAtTime(a, T + 0.012); g.gain.exponentialRampToValueAtTime(0.0005, T + d); o.connect(g); g.connect(ctx.destination); o.start(T); o.stop(T + d + 0.03); }
  function clap(t, a) { var l = Math.floor(ctx.sampleRate * 0.04), b = ctx.createBuffer(1, l, ctx.sampleRate), z = b.getChannelData(0), i; for (i = 0; i < l; i++) z[i] = (Math.random() * 2 - 1) * Math.pow(1 - i / l, 3); var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(); s.buffer = b; f.type = 'bandpass'; f.frequency.value = 1100 + Math.random() * 900; g.gain.value = a; s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(ctx.currentTime + t); }
  var BRUITS = {
    pose: function () { note(330, 0, 0.12, 0.06); note(660, 0.01, 0.07, 0.03); }, juste: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.08, 0.26, 0.05); }); }, non: function () { note(210, 0, 0.16, 0.05, 'triangle'); note(180, 0.1, 0.18, 0.05, 'triangle'); },
    chapeau: function () { [392, 523, 659, 880].forEach(function (f, i) { note(f, i * 0.06, 0.18, 0.045, 'triangle'); }); }, dore: function () { note(1046, 0, 0.5, 0.05); note(1318, 0.05, 0.5, 0.035); }, souffle: function () { note(420, 0, 0.7, 0.05, 'triangle', 110); },
    rit: function () { [[250, 0], [330, 0.12], [430, 0.05], [560, 0.2]].forEach(function (v) { for (var i = 0; i < 5; i++) note(v[0] * (1.18 - i * 0.06), v[1] + i * 0.16, 0.12, 0.028, 'sawtooth', v[0] * (0.98 - i * 0.05)); }); BRUITS.bravo(0.55); }, bravo: function (d) { for (var i = 0; i < 34; i++) clap((d || 0) + i * 0.042 + Math.random() * 0.03, 0.16 * (1 - i / 44)); }, oh: function () { note(300, 0, 0.6, 0.05, 'triangle', 420); note(240, 0.05, 0.6, 0.04, 'triangle', 330); }
  };
  function jouer(f) { if (S.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); f(); } catch (e) { /* sans son */ } }
  S.bruit = function (n) { jouer(function () { BRUITS[n](); }); };
  S.perle = function (i) { jouer(function () { note(330 * Math.pow(2, i * 2 / 12), 0, 0.3, 0.05); }); };      // la voix monte d'une marche à chaque perle
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
