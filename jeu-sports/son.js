/* La voix et les bruits : tout est fabriqué ici (Web Audio). La voix s'arrête dès qu'on quitte la page, qu'on la cache ou qu'on coupe le son. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, sortie = null, voix = null, bruitB = null;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !t || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  S.ouvrir = function () { try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createDynamicsCompressor(); sortie.connect(ctx.destination); } return true; } catch (e) { ctx = null; return false; } };
  function note(f, d, v, duree, forme, vers) { if (S.muet || !S.ouvrir()) return; var t = ctx.currentTime + 0.01 + (d || 0), o = ctx.createOscillator(), g = ctx.createGain(); o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(v, t + 0.008); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05); }
  function souffle(f, v, duree, sorte) { if (S.muet || !S.ouvrir()) return; var t = ctx.currentTime + 0.01, i; if (!bruitB) { bruitB = ctx.createBuffer(1, ctx.sampleRate, ctx.sampleRate); var d = bruitB.getChannelData(0); for (i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; } var b = ctx.createBufferSource(), q = ctx.createBiquadFilter(), g = ctx.createGain(); b.buffer = bruitB; q.type = sorte || 'bandpass'; q.frequency.value = f; g.gain.setValueAtTime(v, t); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); b.connect(q); q.connect(g); g.connect(sortie); b.start(t); b.stop(t + duree); }
  S.touche = function () { note(660, 0, 0.07, 0.12, 'triangle'); };
  S.pas = function () { note(220, 0, 0.13, 0.12, 'sine', 120); };
  S.coup = function () { note(130, 0, 0.3, 0.22, 'sine', 55); souffle(500, 0.12, 0.12, 'lowpass'); };
  S.vole = function () { souffle(900, 0.12, 0.35); };
  S.tir = function () { note(180, 0, 0.26, 0.12, 'sine', 70); souffle(1400, 0.09, 0.2); };
  S.rebond = function () { note(150, 0, 0.26, 0.13, 'sine', 80); note(150, 0.36, 0.18, 0.12, 'sine', 80); };
  S.eau = function () { souffle(1100, 0.2, 0.6, 'lowpass'); };
  S.sifflet = function () { [0, 0.16].forEach(function (d) { note(2350, d, 0.05, 0.13, 'square', 2300); }); };
  S.berimbau = function (i) { note(i % 2 ? 196 : 175, 0, 0.2, 0.42, 'sawtooth'); note(i % 2 ? 392 : 350, 0, 0.09, 0.3, 'triangle'); souffle(4200, 0.05, 0.09, 'highpass'); };
  S.note = function (i) { note([523, 587, 659, 784, 880, 1047, 1175, 1319][i % 8], 0, 0.06, 0.4, 'triangle'); };
  S.oui = function () { note(784, 0, 0.12, 0.25, 'triangle'); note(1175, 0.1, 0.12, 0.45, 'triangle'); };
  S.non = function () { note(262, 0, 0.11, 0.25, 'triangle', 208); };
  S.fete = function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.11, 0.12, 0.6, 'triangle'); }); };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
