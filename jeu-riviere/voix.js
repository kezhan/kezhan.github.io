/* La voix d'Ondine et les petits sons, fabriqués ici. Un seul bouton coupe tout ; quitter la page fait taire.
 * Ce que l'enfant écrit (dire(t, true)) n'est lu que par une voix installée sur l'appareil : certaines voix des navigateurs envoient le texte par Internet. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, locale = null, sortie = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }), f = function (z) { return z.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || z[0] || null; }; voix = f(l); locale = f(l.filter(function (v) { return v.localService === true; })); } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } if (sortie && ctx) try { sortie.gain.setTargetAtTime(0, ctx.currentTime, 0.02); } catch (e) { /* rien */ } sortie = null; };
  // la page de l'enfant se lit dans la langue du jeu, toujours par une voix de l'appareil
  function autre() { var L = window.Langues; return L && L.active ? L.langue : ''; }
  function dIci(l) { try { return speechSynthesis.getVoices().filter(function (v) { return v.localService === true && v.lang.slice(0, 2).toLowerCase() === l.slice(0, 2); })[0] || null; } catch (e) { return null; } }
  S.locale = function () { choisir(); return !!(autre() ? dIci(autre()) : locale); };
  S.dire = function (t, intime) {
    try { speechSynthesis.cancel(); } catch (e) { return false; } if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return false; if (intime && !S.locale()) return false;
    try { var u = new SpeechSynthesisUtterance(t), v = !intime ? voix : autre() ? dIci(autre()) : locale; u.lang = intime && autre() ? v.lang : 'fr-FR'; if (v) u.voice = v; u.rate = 0.95; speechSynthesis.speak(u); return true; } catch (e) { return false; }
  };
  function pret() { if (S.muet || document.hidden) return false; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createGain(); sortie.connect(ctx.destination); } return true; } catch (e) { return false; } }
  function note(f, r, d, a, type, monte) { var t = ctx.currentTime + r, g = ctx.createGain(), o = ctx.createOscillator(); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(a, t + (monte || 0.008)); g.gain.exponentialRampToValueAtTime(0.0005, t + d); g.connect(sortie); o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); o.connect(g); o.start(t); o.stop(t + d + 0.05); return o; }
  var GAMME = [523, 587, 659, 784, 880, 1047], pas = 0, BRUITS = {
    goutte: function () { var o = note(GAMME[pas++ % 6], 0, 0.3, 0.07); o.frequency.exponentialRampToValueAtTime(GAMME[pas % 6] * 1.5, ctx.currentTime + 0.12); }, papier: function () { note(260, 0, 0.07, 0.05, 'triangle'); note(390, 0.05, 0.07, 0.04, 'triangle'); }, non: function () { note(210, 0, 0.16, 0.05, 'triangle'); note(180, 0.1, 0.18, 0.05, 'triangle'); },
    tonnerre: function () { [55, 62, 48, 70].forEach(function (f, i) { note(f, i * 0.13, 0.9, 0.14, 'sawtooth', 0.05); }); }, juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.4, 0.05); }); }
  };
  S.bruit = function (n) { if (!pret()) return; try { BRUITS[n](); } catch (e) { /* sans son */ } };
  S.note = function (type, f) { if (!pret()) return; try { if (type === 'violon') { note(f, 0, 1.3, 0.05, 'sawtooth', 0.25); note(f * 1.005, 0, 1.3, 0.04, 'sawtooth', 0.3); } else if (type === 'koto') [1, 1.25, 1.5, 2].forEach(function (k, i) { note(f * k, i * 0.12, 0.9, 0.06, 'triangle'); }); else if (type === 'corde') { note(f, 0, 1.6, 0.08, 'triangle'); note(f * 2, 0, 0.7, 0.03); note(f * 1.5, 0.16, 1.2, 0.05, 'triangle'); } else [0, 1, 2].forEach(function (i) { note(f / (1 + i % 2 * 0.25), i * 0.2, 0.16, 0.06); }); } catch (e) { /* sans son */ } };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
