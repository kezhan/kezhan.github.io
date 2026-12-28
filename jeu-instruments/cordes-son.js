/* Les cordes du monde : la sortie du son, l'archet qui dure, les airs, la voix. Les notes viennent de fabrique.js. Rien ne part avant un geste ; le bouton du son coupe tout, quitter la page aussi. */
(function (racine) {
  'use strict';
  var F = racine.Fabrique, S = { muet: false }, ctx = null, table = null, tampons = {}, vives = [], archets = [], voixFr = null, SALLE = 0.8;
  function hasard(x) { return function () { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; return x / 1073741824 - 1; }; }
  function sortie(c) {      // une petite salle, et un limiteur doux au bout
    var e = c.createGain(), l = c.createDynamicsCompressor(), r = c.createConvolver(), p = c.createGain(), f = c.createGain(), n = c.sampleRate * 0.9 | 0, b = c.createBuffer(2, n, c.sampleRate), k, i;
    for (k = 0; k < 2; k++) { var d = b.getChannelData(k), h = hasard(31 + k), y = 0; for (i = 0; i < n; i++) { y += 0.4 * (h() - y); d[i] = y * Math.pow(1 - i / n, 3); } }
    r.buffer = b; p.gain.value = 0.14; l.threshold.value = -10; l.knee.value = 10; l.ratio.value = 12; l.attack.value = 0.004; l.release.value = 0.2; e.gain.value = 0.55; f.gain.value = SALLE; e.connect(l); e.connect(r); r.connect(p); p.connect(l); l.connect(f); f.connect(c.destination); return { e: e, f: f };
  }
  function pret() { if (S.muet || document.hidden) return false; try { if (!ctx) { ctx = new (window.AudioContext || window.webkitAudioContext)(); table = sortie(ctx); } if (ctx.state === 'suspended') ctx.resume(); return true; } catch (e) { ctx = null; return false; } }
  S.ouvrir = pret;
  function tampon(c, k, faire) { k += '/' + c.sampleRate; if (!tampons[k]) { var d = faire(c.sampleRate), b = c.createBuffer(1, d.length, c.sampleRate); b.getChannelData(0).set(d); tampons[k] = b; } return tampons[k]; }
  function frottee(ins) { return F.VOIX[ins].geste === 'frotter'; }
  // un seul endroit pose les notes : le jeu, les airs, et l'oreille (S.rendre) entendent donc la même chose
  function pose(c, dest, ins, m, t, d, v, o) {
    var g = c.createGain(), p = c.createGain(), s = c.createBufferSource(), f = c.createBiquadFilter(), hz = o && o.hz || (typeof m === 'number' ? F.hz(m) : 0), fin; f.type = 'lowpass'; f.frequency.value = 1400 + 11000 * v;
    if (m === 'tch') { s.buffer = tampon(c, 'tch', F.tch); g.gain.setValueAtTime(v, t); fin = t + s.buffer.duration; }
    else if (frottee(ins) && !(o && o.pincer)) {      // l'archet se pose, tient, se lève
      s.buffer = tampon(c, ins + '~' + hz.toFixed(2), function (sr) { return F.boucle(sr, ins, hz); }); s.loop = true; var monte = Math.min(0.07, d * 0.3), bas = Math.max(monte + 0.02, d * 0.94); fin = t + bas + 0.3;
      g.gain.value = 0; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v * 0.92, t + monte); g.gain.linearRampToValueAtTime(v, t + (monte + bas) / 2); g.gain.linearRampToValueAtTime(v * 0.85, t + bas); g.gain.setTargetAtTime(0, t + bas, 0.045);
    } else { var ou = o && o.place || 0; s.buffer = tampon(c, ins + ':' + hz.toFixed(2) + ':' + (o && o.pincer ? 'p' : '') + ou.toFixed(2), function (sr) { return F.note(sr, ins, hz, ou); }); g.gain.setValueAtTime(v, t); fin = t + s.buffer.duration; if (o && o.coupe) { g.gain.setTargetAtTime(0, t + o.coupe, 0.06); fin = Math.min(fin, t + o.coupe + 0.6); } }
    s.connect(f); f.connect(g); g.connect(p); p.connect(dest); s.start(t); s.stop(fin); return { s: s, p: p, voie: o && o.voie, hz: hz };
  }
  // p est une porte à part : couper ne touche pas à la courbe de l'archet, qui sauterait (un clic)
  function taire1(x, t) { try { x.p.gain.setTargetAtTime(0, t, 0.015); x.s.stop(t + 0.12); } catch (e) { /* déjà finie */ } }
  // une note. o : { d: durée, v: force, hz, place: où l'on pince, voie: la corde (une corde rejouée se tait d'abord), dans: dans combien de secondes, pincer }
  S.jouer = function (ins, m, o) {
    o = o || {}; if (!pret()) return null; var t = ctx.currentTime + 0.008 + (o.dans || 0);
    try { if (o.voie !== undefined && !o.dans) vives = vives.filter(function (x) { if (x.voie !== o.voie) return true; taire1(x, ctx.currentTime); return false; }); var x = pose(ctx, table.e, ins, m, t, o.d || 0.7, o.v || 0.8, o); vives.push(x); if (vives.length > 40) vives.shift(); x.s.onended = function () { var i = vives.indexOf(x); if (i >= 0) vives.splice(i, 1); }; return { plier: function (r, k) { try { x.s.playbackRate.setTargetAtTime(r, ctx.currentTime, k || 0.04); } catch (e) { /* finie */ } } }; } catch (e) { return null; }
  };
  /* L'archet : la corde chante tant qu'il avance. force(0 à 1) suit sa vitesse ; hauteur(hz) suit le doigt. */
  S.archet = function (ins, hz) {
    if (!pret()) return null; var g = ctx.createGain(), s = ctx.createBufferSource(), base = hz, a; s.buffer = tampon(ctx, ins + '~' + hz.toFixed(2), function (sr) { return F.boucle(sr, ins, hz); }); s.loop = true; g.gain.value = 0; s.connect(g); g.connect(table.e); s.start();
    a = { force: function (v) { g.gain.setTargetAtTime(Math.min(1, v), ctx.currentTime, 0.05); }, hauteur: function (h) { s.playbackRate.setTargetAtTime(h / base, ctx.currentTime, 0.02); }, stop: function (vite) { var i = archets.indexOf(a); if (i < 0) return; archets.splice(i, 1); g.gain.cancelScheduledValues(ctx.currentTime); g.gain.setTargetAtTime(0, ctx.currentTime, vite ? 0.015 : 0.06); s.stop(ctx.currentTime + (vite ? 0.12 : 0.5)); } }; archets.push(a); return a;
  };
  S.silence = function () { if (!ctx) return; var t = ctx.currentTime; vives.splice(0).forEach(function (x) { taire1(x, t); }); archets.slice().forEach(function (a) { a.stop(true); }); };
  S.bruit = function (b) { ({ oui: [[72, 0], [76, 0.09], [79, 0.18], [84, 0.27]], non: [[52, 0], [50, 0.12]], fete: [[60, 0], [64, 0.1], [67, 0.2], [72, 0.3], [76, 0.4], [79, 0.5]] }[b] || []).forEach(function (x) { S.jouer('harpe', x[0], { dans: x[1], v: 0.5 }); }); };
  // les notes d'un air sont calculées un peu à l'avance, par petits morceaux, pour ne pas faire attendre l'image
  S.preparer = function (ins, l) { if (!pret()) return; l = l.slice(); (function suite() { var t = performance.now(), m; while (l.length && performance.now() - t < 9) { m = l.shift(); if (m === 'tch') continue; (function (hz) { if (frottee(ins)) tampon(ctx, ins + '~' + hz.toFixed(2), function (sr) { return F.boucle(sr, ins, hz); }); else tampon(ctx, ins + ':' + hz.toFixed(2) + ':' + '0.00', function (sr) { return F.note(sr, ins, hz, 0); }); })(F.hz(m)); } if (l.length) setTimeout(suite, 14); })(); };
  // un air tout entier, hors du temps réel, pour l'oreille : notes [{ m, t, d }] en temps, seconde par temps
  S.rendre = function (ins, l, temps, sr) { var fin = l.reduce(function (a, n) { return Math.max(a, n.t + n.d); }, 0) * temps + 1.8, c = new OfflineAudioContext(1, fin * sr | 0, sr), T = sortie(c), v = tampons; tampons = {}; l.forEach(function (n) { pose(c, T.e, ins, n.m, 0.05 + n.t * temps, n.d * temps, 0.8, { coupe: n.d * temps + 0.25 }); }); return c.startRendering().then(function (r) { tampons = v; return r.getChannelData(0); }); };

  /* ---------- la voix qui parle ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voixFr = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.dire = function (t) { S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, '')); u.lang = 'fr-FR'; if (voixFr) u.voice = voixFr; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  S.couper = function (oui) { S.muet = oui; if (oui) { S.taire(); S.silence(); if (table) table.f.gain.setTargetAtTime(0, ctx.currentTime, 0.015); } else if (pret()) table.f.gain.setTargetAtTime(SALLE, ctx.currentTime, 0.02); };
  S.etat = function () { return { ctx: ctx ? ctx.state : 'rien', vives: vives.length, archets: archets.length }; };
  function partir() { S.taire(); S.silence(); if (S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  racine.CordesSon = S;
})(window);
