/* Ce qui s'entend : la voix de Camille, les petits bruits, et l'air. Un seul bouton coupe tout ; quitter la page fait taire.
 * Les instruments sont ceux de ../jeu-melodies/sons.js, fabriqués par l'appareil : rien n'est téléchargé. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, table = null, sortie = null, depart = -1e9, attente = 0;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  function couper() { if (sortie && ctx) try { sortie.gain.setTargetAtTime(0, ctx.currentTime, 0.02); var v = sortie; setTimeout(function () { try { v.disconnect(); } catch (e) { /* déjà */ } }, 200); } catch (e) { /* rien */ } sortie = null; depart = -1e9; }
  S.taire = function () { clearTimeout(attente); try { speechSynthesis.cancel(); } catch (e) { /* rien */ } couper(); };
  // apres : on attend que l'air soit fini, sinon la voix le couvre
  S.dire = function (t, apres) { clearTimeout(attente); try { speechSynthesis.cancel(); } catch (e) { return; } if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; if (apres > 0) { attente = setTimeout(function () { S.dire(t); }, apres * 1000); return; } try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  function pret() { if (S.muet || document.hidden) return false; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!table) table = window.Sons.table(ctx); return true; } catch (e) { return false; } }
  function note(f, r, d, a, type) { var t = ctx.currentTime + r, g = ctx.createGain(), o = ctx.createOscillator(); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(a, t + 0.008); g.gain.exponentialRampToValueAtTime(0.0005, t + d); g.connect(table.entree); o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); o.connect(g); o.start(t); o.stop(t + d + 0.05); return o; }
  function grain(t, d, f, a, vers) { var n = Math.floor(ctx.sampleRate * d), b = ctx.createBuffer(1, n, ctx.sampleRate), x = b.getChannelData(0), i, s = ctx.createBufferSource(), p = ctx.createBiquadFilter(), g = ctx.createGain(); for (i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.pow(1 - i / n, 2); s.buffer = b; p.type = 'bandpass'; p.frequency.value = f; p.Q.value = 0.9; g.gain.value = a; s.connect(p); p.connect(g); g.connect(vers); s.start(t); }
  var pas = 0, G = [523, 587, 659, 784, 880, 1047], BRUITS = {
    goutte: function () { var o = note(G[pas++ % 6], 0, 0.3, 0.1); o.frequency.exponentialRampToValueAtTime(G[pas % 6] * 1.5, ctx.currentTime + 0.12); }, papier: function () { grain(ctx.currentTime, 0.12, 2400, 0.3, table.entree); }, souffle: function () { grain(ctx.currentTime, 0.4, 900, 0.35, table.entree); },
    tampon: function () { note(130, 0, 0.18, 0.4); grain(ctx.currentTime, 0.08, 700, 0.5, table.entree); }, non: function () { note(210, 0, 0.16, 0.08, 'triangle'); note(180, 0.1, 0.18, 0.08, 'triangle'); }, juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.4, 0.08); }); }
  };
  S.bruit = function (n) { if (pret()) try { BRUITS[n](); } catch (e) { /* sans son */ } };
  function frappe(b, t, vers) { if (b === 'tambour') { var o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.setValueAtTime(170, t); o.frequency.exponentialRampToValueAtTime(70, t + 0.12); g.gain.setValueAtTime(0.5, t); g.gain.exponentialRampToValueAtTime(0.001, t + 0.22); o.connect(g); g.connect(vers); o.start(t); o.stop(t + 0.25); } else if (b === 'clave') { var k = ctx.createOscillator(), h = ctx.createGain(); k.frequency.value = 2400; h.gain.setValueAtTime(0.25, t); h.gain.exponentialRampToValueAtTime(0.001, t + 0.06); k.connect(h); h.connect(vers); k.start(t); k.stop(t + 0.08); } else grain(t, 0.07, 5200, 0.22, vers); }
  S.duree = function (l) { return l.reduce(function (m, n) { return Math.max(m, n.t + (n.d || 0.1)); }, 0); };
  S.joue = function (l, garde) {      // garde : une note de plus, sans arrêter les autres
    var f = S.duree(l); l.fin = Math.max(l.fin || 0, f); try { speechSynthesis.cancel(); } catch (e) { /* rien */ } clearTimeout(attente); if (!garde) couper(); if (!garde) depart = performance.now() / 1000 + 0.05; if (!pret()) return S.muet ? 0.3 : f; try { if (!sortie) { sortie = ctx.createGain(); sortie.connect(table.entree); } var t0 = ctx.currentTime + (garde ? 0 : 0.05); l.forEach(function (n) { if (n.b) frappe(n.b, t0 + n.t, sortie); else window.Sons.note(ctx, sortie, n.s, n.m, t0 + n.t, n.d, n.v); }); } catch (e) { /* sans son */ } return f;
  };
  S.temps = function () { return performance.now() / 1000 - depart; }; S.horloge = function () { return performance.now() / 1000; };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
