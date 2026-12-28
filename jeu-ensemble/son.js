/* Les sons et la voix. Tout est fabriqué ici : ce sont des sons de synthèse, et le jeu le dit. Les cordes viennent de jeu-instruments/fabrique.js.
 * Son.orchestre(ctx, sortie) : les instruments, dans n'importe quel contexte (la page, ou une écoute hors ligne : outils/ecouter.js). joue(inst, note, heure, force) rend une poignée ; finit(poignée, heure).
 * Toutes les heures sont celles d'AudioContext : rien ne dépend d'une minuterie. */
(function (R) {
  'use strict';
  var S = { muet: false, vitesse: 1 }, ctx = null, orch = null, voix = null;
  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  /* ---------- la voix ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !t || !R.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, '')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.96; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  S.parle = function () { try { return speechSynthesis.speaking || speechSynthesis.pending; } catch (e) { return false; } };

  /* ---------- l'orchestre ---------- */
  // la force de chaque instrument, réglée à l'écoute (outils/ecouter.js) : l'air devant, la basse assez forte pour un petit haut-parleur
  var FORCE = { violon: 0.72, flute: 0.17, guitare: 0.6, contrebasse: 0.38, timbales: 0.6, cloche: 0.24, hochet: 0.95, tambour: 0.42, mains: 1.3, gong: 0.7, lames: 0.8 };
  S.orchestre = function (c, sortie) {
    var O = {}, sons = {}, bruit = c.createBuffer(1, c.sampleRate, c.sampleRate), d = bruit.getChannelData(0), g = 7, i, maitre = c.createGain(), limite = c.createDynamicsCompressor(), salle = c.createConvolver(), part = c.createGain(), n = c.sampleRate * 0.9 | 0, b = c.createBuffer(2, n, c.sampleRate), k, bas;
    function al() { g = g * 16807 % 2147483647; return g / 1073741824 - 1; }
    for (i = 0; i < d.length; i++) d[i] = al(); for (k = 0; k < 2; k++) { var q = b.getChannelData(k); bas = 0; for (i = 0; i < n; i++) { bas += 0.35 * (al() - bas); q[i] = bas * Math.pow(1 - i / n, 3); } }
    salle.buffer = b; part.gain.value = 0.2; maitre.gain.value = 0.72; limite.threshold.value = -10; limite.ratio.value = 6; maitre.connect(limite); maitre.connect(salle); salle.connect(part); part.connect(limite); limite.connect(sortie); O.maitre = maitre; O.vives = [];
    function porte(v) { var x = c.createGain(); x.gain.value = v; x.connect(maitre); return x; }
    function garde(h) { O.vives.push(h); if (O.vives.length > 120) O.vives.splice(0, 60); return h; }
    function onde(type, f, t, dur, v, f2, sort) { var o = c.createOscillator(), x = c.createGain(); o.type = type; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + Math.min(0.12, dur)); x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + 0.003); x.gain.exponentialRampToValueAtTime(0.0002, t + dur); o.connect(x); x.connect(sort); o.start(t); o.stop(t + dur + 0.02); }
    function souffle(type, f, fin, t, dur, v, sort) { var s = c.createBufferSource(), p = c.createBiquadFilter(), x = c.createGain(); s.buffer = bruit; s.loop = true; p.type = type; p.frequency.value = f; p.Q.value = fin; x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + 0.002); x.gain.exponentialRampToValueAtTime(0.0002, t + dur); s.connect(p); p.connect(x); x.connect(sort); s.start(t, 0.1 + (t * 7.3 % 0.6)); s.stop(t + dur + 0.02); }
    // les coups : heure t, force v
    var COUPS = {
      boum: function (t, v, s) { onde('sine', 128, t, 0.62, 0.95 * v, 62, s); onde('sine', 192, t, 0.25, 0.3 * v, 100, s); souffle('lowpass', 700, 0.7, t, 0.05, 0.5 * v, s); },
      tchac: function (t, v, s) { souffle('highpass', 1700, 0.7, t, 0.15, 0.42 * v, s); onde('triangle', 215, t, 0.1, 0.35 * v, 170, s); },
      cloche: function (t, v, s) { [[1, 1], [1.51, 0.5], [2.62, 0.35], [4.1, 0.15]].forEach(function (x) { onde('sine', 560 * x[0], t, 0.5 / Math.sqrt(x[0]), x[1] * v, 0, s); }); souffle('bandpass', 3500, 1, t, 0.02, 0.4 * v, s); },
      pa: function (t, v, s) { souffle('bandpass', 4200, 0.9, t, 0.09, 1.1 * v, s); }, ti: function (t, v, s) { souffle('bandpass', 7000, 1.2, t, 0.05, 0.9 * v, s); },
      kagan: function (t, v, s) { onde('sine', 330, t, 0.16, 0.7 * v, 250, s); souffle('bandpass', 1500, 0.8, t, 0.025, 0.5 * v, s); },
      mains: function (t, v, s) { [0, 0.011, 0.021].forEach(function (x) { souffle('bandpass', 1250, 1.1, t + x, 0.09, 0.8 * v, s); }); },
      tic: function (t, v, s) { onde('triangle', 1250, t, 0.06, 0.4 * v, 0, s); }, ticfort: function (t, v, s) { onde('triangle', 1700, t, 0.07, 0.55 * v, 0, s); },
      gong: function (t, v, s) { [[1, 1, 4.5], [1.49, 0.35, 3], [2.03, 0.4, 2.6], [2.74, 0.2, 1.8]].forEach(function (x) { onde('sine', 65.4 * x[0], t, x[2], x[1] * 0.8 * v, 0, s); }); },
      kenong: function (t, v, s) { [[1, 0.6, 1.3], [2.76, 0.16, 0.6], [5.1, 0.05, 0.3]].forEach(function (x) { onde('sine', 349 * x[0], t, x[2], x[1] * v, 0, s); }); }, kempul: function (t, v, s) { [[1, 0.8, 1.7], [1.5, 0.2, 1.1], [2.1, 0.2, 0.9]].forEach(function (x) { onde('sine', 131 * x[0], t, x[2], x[1] * v, 0, s); }); }, ketuk: function (t, v, s) { onde('sine', 415, t, 0.12, 0.4 * v, 392, s); }
    };
    function corde(nomV, m, archet) { var cle = nomV + m, F = R.Fabrique, s, x; if (!sons[cle]) { s = archet ? F.boucle(c.sampleRate, nomV, hz(m)) : F.note(c.sampleRate, nomV, hz(m)); x = c.createBuffer(1, s.length, c.sampleRate); x.getChannelData(0).set(s); sons[cle] = x; } return sons[cle]; }
    function jouerCorde(nomV, m, archet, t, v, doux) { var s = c.createBufferSource(), x = c.createGain(), y = c.createGain(); s.connect(x); s.buffer = corde(nomV, m, archet); s.loop = archet; x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + (archet ? 0.05 : 0.004)); if (archet) { x.gain.setTargetAtTime(v * 0.72, t + 0.12, 0.5); x.gain.setTargetAtTime(v * 0.25, t + 5, 3); } if (doux) { var p = c.createBiquadFilter(); p.type = 'lowpass'; p.frequency.value = doux; p.Q.value = 0.5; x.connect(p); p.connect(y); } else x.connect(y); y.connect(maitre); s.start(t); return garde({ s: [s], g: y, r: archet ? 0.05 : 0.09 }); }
    function flute(m, t, v) { var x = c.createGain(), y = c.createGain(), l = [], f = hz(m + 12), vib = c.createOscillator(), vg = c.createGain(); vib.frequency.value = 5; vg.gain.setValueAtTime(0, t); vg.gain.linearRampToValueAtTime(f * 0.004, t + 0.6); vib.connect(vg); vib.start(t); l.push(vib); x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + 0.045); x.gain.setTargetAtTime(v * 0.25, t + 5, 3); [[1, 1], [2, 0.18], [3, 0.12], [4, 0.03]].forEach(function (h) { var o = c.createOscillator(), z = c.createGain(); o.frequency.value = f * h[0]; vg.connect(o.frequency); z.gain.value = h[1]; o.connect(z); z.connect(x); o.start(t); l.push(o); }); x.connect(y); y.connect(maitre); souffle('bandpass', f * 2, 1, t, 0.12, 0.12 * v, maitre); return garde({ s: l, g: y, r: 0.045 }); }
    // n : une note de morceaux.js, ou { m }, { coup }, { acc }
    O.joue = function (inst, n, t, force) {
      var v = (FORCE[inst] || 0.4) * (force === undefined ? 1 : force); t = Math.max(t, c.currentTime);
      if (n.coup) { var s = porte(1); COUPS[n.coup](t, v, s); return garde({ s: [], g: s, r: 0.05, coup: true }); }
      if (n.acc) { var l = n.acc.map(function (m, i) { return jouerCorde('guitare', m - (inst === 'guitare' && n.acc.length < 3 ? 0 : 12) + (i ? 0 : 0), false, t + i * 0.016, v * 0.62); }); return { liste: l }; }
      if (inst === 'lames') { s = porte(1); [[1, 0.5, 1.6], [2.76, 0.12, 0.7], [5.4, 0.04, 0.3]].forEach(function (x) { onde('sine', hz(n.m + 12) * x[0], t, x[2], x[1] * v, 0, s); }); return garde({ s: [], g: s, r: 0.05, coup: true }); }
      if (inst === 'violon') return jouerCorde('violon', n.m, true, t, v); if (inst === 'flute') return flute(n.m, t, v); if (inst === 'contrebasse') return jouerCorde('violoncelle', n.m, true, t, v); return jouerCorde('guitare', n.m, false, t, v * 1.35, 3200);
    };
    O.finit = function (h, t) { if (!h || h.coup) return; if (h.liste) { h.liste.forEach(function (x) { O.finit(x, t); }); return; } if (h.fini) return; h.fini = true; t = Math.max(t, c.currentTime); try { h.g.gain.setTargetAtTime(0, t, h.r / 2); h.s.forEach(function (s) { s.stop(t + h.r * 5); }); } catch (e) { /* déjà finie */ } };
    O.prepare = function (inst, notes) { notes.forEach(function (n) { if (n.acc) n.acc.forEach(function (m) { corde('guitare', m - (n.acc.length < 3 ? 0 : 12), false); }); else if (n.m) { if (inst === 'violon') corde('violon', n.m, true); else if (inst === 'contrebasse') corde('violoncelle', n.m, true); else if (inst === 'guitare') corde('guitare', n.m, false); } }); };
    O.silence = function () { var t = c.currentTime; O.vives.forEach(function (h) { try { h.g.gain.cancelScheduledValues(t); h.g.gain.setTargetAtTime(0, t, 0.02); h.s.forEach(function (s) { s.stop(t + 0.2); }); } catch (e) { /* finie */ } }); O.vives = []; };
    O.bravo = function (t) { var i, x; for (i = 0; i < 46; i++) { x = i / 46; souffle('bandpass', 900 + 900 * Math.abs(al()), 1.2, t + x * 1.9 + Math.abs(al()) * 0.04, 0.07, 0.16 * Math.sin(Math.PI * Math.min(1, x * 1.05 + 0.08)), maitre); } };
    return O;
  };

  /* ---------- la page : un seul contexte, ouvert sur un geste ---------- */
  S.ouvrir = function () { try { if (!ctx) { ctx = new (R.AudioContext || R.webkitAudioContext)({ latencyHint: 'interactive' }); orch = S.orchestre(ctx, ctx.destination); orch.maitre.gain.value = S.muet ? 0 : 0.72; } if (ctx.state !== 'running') ctx.resume(); return true; } catch (e) { ctx = orch = null; return false; } };
  // l'heure : celle du son. Si le son ne démarre pas (pas de haut-parleur, page bloquée), celle de la page, et tout se joue en silence
  var page = false; S.heure = function () { return ctx && !page ? ctx.currentTime : performance.now() / 1000; };
  S.horloge = function () { page = !ctx || ctx.state !== 'running'; }; S.fige = function () { return page; };
  S.pret = function () { return !ctx || ctx.state === 'running'; };
  S.retard = function () { return ctx ? Math.min(0.25, (ctx.outputLatency || 0) || (ctx.baseLatency || 0)) : 0; };      // ce que l'oreille entend maintenant est parti il y a un peu
  S.O = function () { return orch; }; S.contexte = function () { return ctx; };
  S.couper = function (oui) { S.muet = !!oui; if (oui) S.taire(); if (orch) orch.maitre.gain.setTargetAtTime(oui ? 0 : 0.72, ctx.currentTime, 0.02); };
  S.silence = function () { if (orch) orch.silence(); };
  S.un = function (inst, n, dur, force) { if (!S.ouvrir()) return null; var t = ctx.currentTime + 0.005, h = orch.joue(inst, n, t, force); if (dur) orch.finit(h, t + dur); return h; };
  function partir() { S.taire(); S.silence(); if (S.auDepart) S.auDepart(); }
  R.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  R.Son = S;
})(window);
