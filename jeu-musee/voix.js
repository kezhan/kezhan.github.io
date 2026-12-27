/* La voix de Safran, les petits bruits et les instruments du musée, fabriqués ici. Un seul bouton coupe tout ; quitter la page fait taire. */
window.Son = (function () {
  'use strict';
  var S = { muet: false }, ctx = null, voix = null, attente = null, minuterie = 0, numero = 0, sortie = null, glissant = null, arret = 0;
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  function fini(n) { if (n !== numero) return; clearTimeout(minuterie); var f = attente; attente = null; S.parle = false; if (f) f(); }
  function silence() { numero++; clearTimeout(minuterie); S.parle = false; try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  S.taire = function () { attente = null; silence(); S.glisse(0); if (sortie && ctx) try { sortie.gain.cancelScheduledValues(ctx.currentTime); sortie.gain.setTargetAtTime(0, ctx.currentTime, 0.02); } catch (e) { /* rien */ } sortie = null; };
  S.couper = function () { var f = attente, n; S.taire(); if (f) { attente = f; n = numero; minuterie = setTimeout(function () { fini(n); }, 60); } };      // le son se coupe, mais la suite vient quand même
  // garde : redire la même phrase ne fait pas oublier ce qui devait venir après elle
  S.dire = function (t, garde) {
    var f = garde ? attente : null, n; silence(); n = numero; attente = f; if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) { if (f) minuterie = setTimeout(function () { fini(n); }, 60); return; }
    try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; u.onend = u.onerror = function () { fini(n); }; S.parle = true; minuterie = setTimeout(function () { fini(n); }, 2500 + t.length * 110); speechSynthesis.speak(u); } catch (e) { S.parle = false; }
  };
  S.apresVoix = function (f) { if (S.parle) attente = f; else { attente = f; var n = numero; minuterie = setTimeout(function () { fini(n); }, 350); } };

  function pret() { if (S.muet || document.hidden) return false; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createGain(); sortie.connect(ctx.destination); } return true; } catch (e) { return false; } }
  function enveloppe(t, d, a, monte) { var g = ctx.createGain(); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(a, t + (monte || 0.008)); g.gain.exponentialRampToValueAtTime(0.0005, t + d); g.connect(sortie); return g; }
  function onde(type, f, t, d, vers, ecart) { var o = ctx.createOscillator(); o.type = type; o.frequency.setValueAtTime(f, t); if (ecart) o.detune.value = ecart; o.connect(vers); o.start(t); o.stop(t + d + 0.05); return o; }
  function filtre(type, f, q, vers) { var b = ctx.createBiquadFilter(); b.type = type; b.frequency.value = f; b.Q.value = q; b.connect(vers); return b; }
  function souffle(t, d, vers) { var l = Math.ceil(ctx.sampleRate * d), b = ctx.createBuffer(1, l, ctx.sampleRate), z = b.getChannelData(0), i, s = ctx.createBufferSource(); for (i = 0; i < l; i++) z[i] = Math.random() * 2 - 1; s.buffer = b; s.connect(vers); s.start(t); }
  function bip(f, r, d, a, type) { onde(type || 'sine', f, ctx.currentTime + r, d, enveloppe(ctx.currentTime + r, d, a)); }
  var BRUITS = {
    trouve: function () { [660, 880, 1175].forEach(function (f, i) { bip(f, i * 0.07, 0.25, 0.05); }); }, non: function () { bip(200, 0, 0.16, 0.05, 'triangle'); bip(170, 0.1, 0.18, 0.05, 'triangle'); }, pose: function () { bip(330, 0, 0.12, 0.08); bip(660, 0.01, 0.07, 0.03); }, prend: function () { bip(520, 0, 0.09, 0.05); },
    tombe: function () { var t = ctx.currentTime, o = onde('triangle', 420, t, 0.35, enveloppe(t, 0.35, 0.08)); o.frequency.exponentialRampToValueAtTime(90, t + 0.32); }, gratte: function () { var t = ctx.currentTime; souffle(t, 0.1, filtre('bandpass', 1800 + Math.random() * 900, 1.2, enveloppe(t, 0.1, 0.05))); }, cran: function () { bip(1100, 0, 0.03, 0.025, 'square'); },
    juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { bip(f, i * 0.09, 0.4, 0.05); }); }
  };
  S.bruit = function (n) { if (!pret()) return; try { BRUITS[n](); } catch (e) { /* sans son */ } };
  // les voyelles : une voix chantée, faite d'une corde grave et de trois résonances
  var FORMANTS = { A: [750, 1300, 2600], E: [400, 1500, 2500], I: [280, 2250, 3000], O: [400, 800, 2600], U: [260, 1850, 2400] };
  var TIMBRES = {
    corde: function (f, d, t) { var l = Math.max(d, 0.7), g = enveloppe(t, l, 0.09, 0.004), b = filtre('lowpass', f * 6, 0.5, g); onde('sawtooth', f, t, l, b); onde('triangle', f * 2, t, l, b, 3); },
    violon: function (f, d, t) { var g = enveloppe(t, d + 0.15, 0.06, 0.05), b = filtre('lowpass', 3200, 0.7, g), o = onde('sawtooth', f, t, d + 0.15, b), v = ctx.createOscillator(), p = ctx.createGain(); v.frequency.value = 5.6; p.gain.value = f * 0.006; v.connect(p); p.connect(o.frequency); v.start(t); v.stop(t + d + 0.2); onde('sawtooth', f, t, d + 0.15, b, 7); },
    orchestre: function (f, d, t) { var g = enveloppe(t, d + 0.15, 0.09, 0.02), b = filtre('lowpass', 1800, 0.6, g); [[0.5, -6], [0.5, 6], [1, -4], [1, 5]].forEach(function (q) { onde('sawtooth', f * q[0], t, d + 0.15, b, q[1]); }); },
    koto: function (f, d, t) { var l = Math.max(d + 0.4, 0.9), g = enveloppe(t, l, 0.14, 0.003), o = onde('triangle', f * 1.012, t, l, g); o.frequency.exponentialRampToValueAtTime(f, t + 0.09); onde('sawtooth', f * 2, t, 0.18, enveloppe(t, 0.18, 0.03, 0.002)); },
    mains: function (f, d, t) { var fort = f === 2; souffle(t, 0.12, filtre('bandpass', fort ? 1900 : 900, fort ? 0.9 : 1.6, enveloppe(t, 0.12, fort ? 0.55 : 0.2, 0.002))); if (fort) bip(150, 0, 0.09, 0.06, 'triangle'); },
    accordeon: function (f, d, t) { var g = enveloppe(t, d + 0.1, 0.05, 0.04), b = filtre('lowpass', 2400, 0.5, g); onde('sawtooth', f, t, d + 0.1, b, -7); onde('square', f, t, d + 0.1, b, 7); },
    voyelle: function (f, d, t, pad) { var g = enveloppe(t, d + 0.1, 0.5, 0.04), l = FORMANTS[pad.v] || FORMANTS.A; l.forEach(function (q, i) { var v = ctx.createGain(); v.gain.value = [1, 0.5, 0.2][i]; v.connect(g); onde('sawtooth', f, t, d + 0.1, filtre('bandpass', q, 9, v)); }); }
  };
  S.note = function (f, d, timbre, pad) { if (!pret()) return; try { (TIMBRES[timbre] || TIMBRES.corde)(f, d, ctx.currentTime + 0.005, pad || {}); } catch (e) { /* sans son */ } };
  // la clarinette qui glisse : une seule note tenue tant que le doigt avance
  S.glisse = function (f) {
    clearTimeout(arret); if (!f) { if (glissant) { try { glissant.g.gain.setTargetAtTime(0, ctx.currentTime, 0.05); glissant.o.stop(ctx.currentTime + 0.3); } catch (e) { /* déjà fini */ } glissant = null; } return; }
    if (!pret()) return; try { if (!glissant) { var g = ctx.createGain(), o = ctx.createOscillator(); g.gain.setValueAtTime(0.0001, ctx.currentTime); g.gain.linearRampToValueAtTime(0.06, ctx.currentTime + 0.05); g.connect(sortie); o.type = 'square'; o.frequency.value = f; o.connect(filtre('lowpass', 2200, 0.8, g)); o.start(); glissant = { o: o, g: g }; } glissant.o.frequency.setTargetAtTime(f, ctx.currentTime, 0.03); arret = setTimeout(function () { S.glisse(0); }, 900); } catch (e) { /* sans son */ }
  };
  window.addEventListener('pagehide', S.taire); document.addEventListener('visibilitychange', function () { if (document.hidden) S.taire(); });
  return S;
})();
