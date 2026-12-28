/* Les sons et la voix. Tout est fabriqué ici : ce sont des sons de synthèse, et le jeu le dit. Les cordes viennent de jeu-instruments/fabrique.js. Les instruments d'ailleurs sont réglés d'après leur description, sans enregistrement : aucun musicien ne les a relus.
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
  var FORCE = { violon: 0.72, flute: 0.17, guitare: 0.6, contrebasse: 0.38, timbales: 0.6, cloche: 0.24, hochet: 0.95, tambour: 0.42, mains: 1.3, gankogui: 0.24, axatse: 0.95, kagan: 0.42, mainsAssis: 1.3, dizi: 0.11, erhu: 0.6, ruan: 0.66, guban: 0.6, guzheng: 0.66, trompette: 0.092, guitarron: 0.54, vihuela: 0.72, pieds: 0.58, gong: 0.7, lames: 0.8 };
  // les cordes : [la voix de fabrique.js, frottée ?, l'octave]. Le dizi et l'erhu sonnent une octave au-dessus de la note écrite, comme la flûte
  var CORDES = { violon: ['violon', true, 0], contrebasse: ['violoncelle', true, 0], guitare: ['guitare', false, 0], erhu: ['erhu', true, 12], ruan: ['ruan', false, 0], guzheng: ['guzheng', false, 0], guitarron: ['guitarron', false, 0], vihuela: ['vihuela', false, 0] };
  if (R.Fabrique) { var V = R.Fabrique.VOIX;      // trois voix de plus : une caisse ronde et mate, une grande caisse bombée, une petite caisse claire
    V.ruan = { geste: 'pincer', dure: 1.9, clair: 0.6, doux: 0.4, place: 0.16, coup: 0.08, caisse: [[160, 5, 1.2], [310, 5, 1.1], [620, 3, 0.7]], sec: 0.7, v: 0.8 };
    V.guitarron = { geste: 'pincer', dure: 1.7, clair: 0.38, doux: 0.5, place: 0.3, coup: 0.06, caisse: [[82, 5, 2.2], [165, 6, 1.6], [330, 4, 0.7]], sec: 0.55, v: 0.88 };
    V.vihuela = { geste: 'pincer', dure: 1.1, clair: 0.75, doux: 0.34, place: 0.14, coup: 0.1, caisse: [[230, 6, 1.2], [450, 5, 1.1], [900, 3, 0.7]], sec: 0.7, v: 0.78 }; }
  // un même coup, d'autres objets : le petit tambour et les planchettes, le talon et la pointe
  var AUTRE = { guban: { boum: 'peau', tchac: 'planchettes' }, pieds: { boum: 'talon', tchac: 'pointe' } };
  // les vents : les sons cachés de chacun, l'octave, le temps d'attaque. La petite peau du dizi renforce les aigus
  var VENTS = { flute: { h: [1, 0.18, 0.12, 0.03], o: 12, a: 0.045, vib: 0.004, s: 0.12 }, dizi: { h: [1, 0.62, 0.4, 0.5, 0.36, 0.42, 0.24, 0.16, 0.1], o: 12, a: 0.03, vib: 0.005, s: 0.2, peau: 1 }, trompette: { h: [0.7, 1, 0.9, 0.7, 0.5, 0.34, 0.22, 0.14, 0.09, 0.06], o: 0, a: 0.025, vib: 0.0025, s: 0.04, clair: 1 } };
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
      peau: function (t, v, s) { onde('sine', 420, t, 0.16, 0.8 * v, 300, s); onde('sine', 690, t, 0.07, 0.3 * v, 560, s); souffle('bandpass', 1800, 0.8, t, 0.03, 0.6 * v, s); },
      planchettes: function (t, v, s) { [[1150, 0.5], [1830, 0.35], [2900, 0.2]].forEach(function (x) { onde('sine', x[0], t, 0.055, x[1] * v, 0, s); }); souffle('bandpass', 2600, 1.4, t, 0.03, 0.9 * v, s); },
      talon: function (t, v, s) { onde('sine', 150, t, 0.2, 0.9 * v, 88, s); onde('triangle', 310, t, 0.06, 0.35 * v, 220, s); souffle('lowpass', 1400, 0.7, t, 0.04, 0.9 * v, s); }, pointe: function (t, v, s) { onde('sine', 330, t, 0.07, 0.45 * v, 240, s); souffle('bandpass', 1900, 0.9, t, 0.045, 0.9 * v, s); },
      gong: function (t, v, s) { [[1, 0.6, 4.5], [1.02, 0.4, 4.2], [1.49, 0.35, 3], [2.03, 0.4, 2.6], [2.74, 0.2, 1.8]].forEach(function (x) { onde('sine', 65.4 * x[0], t, x[2], x[1] * 0.8 * v, 0, s); }); },
      kenong: function (t, v, s) { [[1, 0.6, 1.3], [2.76, 0.16, 0.6], [5.1, 0.05, 0.3]].forEach(function (x) { onde('sine', 345 * x[0], t, x[2], x[1] * v, 0, s); }); }, kempul: function (t, v, s) { [[1, 0.8, 1.7], [1.5, 0.2, 1.1], [2.1, 0.2, 0.9]].forEach(function (x) { onde('sine', 131 * x[0], t, x[2], x[1] * v, 0, s); }); }, ketuk: function (t, v, s) { onde('sine', 412, t, 0.12, 0.4 * v, 396, s); }
    };
    function corde(nomV, m, archet) { var cle = nomV + m, F = R.Fabrique, s, x; if (!sons[cle]) { s = archet ? F.boucle(c.sampleRate, nomV, hz(m)) : F.note(c.sampleRate, nomV, hz(m)); x = c.createBuffer(1, s.length, c.sampleRate); x.getChannelData(0).set(s); sons[cle] = x; } return sons[cle]; }
    function jouerCorde(nomV, m, archet, t, v, doux) { var s = c.createBufferSource(), x = c.createGain(), y = c.createGain(); s.connect(x); s.buffer = corde(nomV, m, archet); s.loop = archet; x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + (archet ? 0.05 : 0.004)); if (archet) { x.gain.setTargetAtTime(v * 0.72, t + 0.12, 0.5); x.gain.setTargetAtTime(v * 0.25, t + 5, 3); } if (doux) { var p = c.createBiquadFilter(); p.type = 'lowpass'; p.frequency.value = doux; p.Q.value = 0.5; x.connect(p); p.connect(y); } else x.connect(y); y.connect(maitre); s.start(t); return garde({ s: [s], g: y, r: archet ? 0.05 : 0.09 }); }
    function vent(w, m, t, v) { var x = c.createGain(), y = c.createGain(), l = [], f = hz(m + w.o), vib = c.createOscillator(), vg = c.createGain(), z0 = x; vib.frequency.value = 5; vg.gain.setValueAtTime(0, t); vg.gain.linearRampToValueAtTime(f * w.vib, t + 0.6); vib.connect(vg); vib.start(t); l.push(vib); x.gain.setValueAtTime(0, t); x.gain.linearRampToValueAtTime(v, t + w.a); x.gain.setTargetAtTime(v * 0.25, t + 5, 3);
      if (w.clair) { z0 = c.createBiquadFilter(); z0.type = 'lowpass'; z0.Q.value = 0.5; z0.frequency.setValueAtTime(700, t); z0.frequency.linearRampToValueAtTime(4200, t + 0.07); z0.frequency.setTargetAtTime(2600, t + 0.09, 0.25); z0.connect(x); }      // les cuivres : le son s'ouvre
      w.h.forEach(function (h, i) { if (f * (i + 1) > 12000) return; var o = c.createOscillator(), z = c.createGain(); o.frequency.value = f * (i + 1); vg.connect(o.frequency); z.gain.value = h; o.connect(z); z.connect(z0); o.start(t); l.push(o); });
      if (w.peau) { var br = c.createBufferSource(), p = c.createBiquadFilter(), q = c.createGain(); br.buffer = bruit; br.loop = true; p.type = 'bandpass'; p.frequency.value = f * 5; p.Q.value = 2; q.gain.value = 0.22; br.connect(p); p.connect(q); q.connect(x); br.start(t); l.push(br); }
      x.connect(y); y.connect(maitre); souffle('bandpass', f * 2, 1, t, 0.12, w.s * v, maitre); return garde({ s: l, g: y, r: 0.045 }); }
    // n : une note de morceaux.js, ou { m }, { coup }, { acc }
    O.joue = function (inst, n, t, force) {
      var v = (FORCE[inst] || 0.4) * (force === undefined ? 1 : force); t = Math.max(t, c.currentTime);
      if (n.coup) { var s = porte(1); COUPS[AUTRE[inst] && AUTRE[inst][n.coup] || n.coup](t, v, s); return garde({ s: [], g: s, r: 0.05, coup: true }); }
      if (n.acc) { var q = CORDES[inst] || CORDES.guitare; return { liste: n.acc.map(function (m, i) { return jouerCorde(q[0], m - bas12(inst, n), false, t + i * 0.016, v * 0.62); }) }; }
      if (inst === 'lames') { s = porte(1); [[1, 0.5, 1.6], [2.76, 0.12, 0.7], [5.4, 0.04, 0.3]].forEach(function (x) { onde('sine', hz(n.m + 12) * x[0], t, x[2], x[1] * v, 0, s); }); return garde({ s: [], g: s, r: 0.05, coup: true }); }
      if (VENTS[inst]) return vent(VENTS[inst], n.m, t, v); q = CORDES[inst] || CORDES.guitare; if (q[1]) return jouerCorde(q[0], n.m + q[2], true, t, v);
      if (inst === 'guitarron') return { liste: [jouerCorde('guitarron', n.m, false, t, v), jouerCorde('guitarron', n.m + 12, false, t + 0.006, v * 0.45)] };      // deux cordes pincées ensemble : la note et son octave
      return jouerCorde(q[0], n.m, false, t, v * 1.35, 3200);
    };
    O.finit = function (h, t) { if (!h || h.coup) return; if (h.liste) { h.liste.forEach(function (x) { O.finit(x, t); }); return; } if (h.fini) return; h.fini = true; t = Math.max(t, c.currentTime); try { h.g.gain.setTargetAtTime(0, t, h.r / 2); h.s.forEach(function (s) { s.stop(t + h.r * 5); }); } catch (e) { /* déjà finie */ } };
    function bas12(inst, n) { return n.acc.length < 3 || inst === 'vihuela' ? 0 : 12; }
    O.prepare = function (inst, notes) { var q = CORDES[inst]; if (!q) return; notes.forEach(function (n) { if (n.acc) n.acc.forEach(function (m) { corde(q[0], m - bas12(inst, n), false); }); else if (n.m) { corde(q[0], n.m + q[2], q[1]); if (inst === 'guitarron') corde(q[0], n.m + 12, false); } }); };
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
