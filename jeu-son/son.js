/* Le haut-parleur du labo : la voix, et les sons calculés par physique.js. Un seul son à la fois, et jamais en même temps que la voix : un son coupe la voix, la voix attend la fin du son.
 * Aucun son ne dure sans fin : un son tenu s'éteint seul deux secondes après le dernier geste. */
window.Son = (function () {
  'use strict';
  var P = window.Physique, S = { muet: false, NIVEAU: 0.26 }, ctx = null, sortie = null, voix = null, vifs = [], tenu = null, fin = 0, attente = 0, maintenant = function () { return performance.now(); };
  /* ---------- la voix ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { clearTimeout(attente); try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function parler(t) { if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
  S.dire = function (t) { S.taire(); var reste = Math.min(1400, fin - maintenant()); if (reste > 60 && !S.muet) attente = setTimeout(function () { S.silence(); parler(t); }, reste); else { S.silence(); parler(t); } };
  /* ---------- la sortie : un volume bas, et un limiteur derrière ---------- */
  function ouvrir() {
    try {
      ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume();
      if (!sortie) { var l = ctx.createDynamicsCompressor(); sortie = ctx.createGain(); sortie.gain.value = S.NIVEAU; sortie.connect(l); l.connect(ctx.destination); } return true;
    } catch (e) { ctx = null; return false; }
  }
  S.ouvrir = ouvrir;
  function eteindre(x, vite) { var t = ctx.currentTime; try { x.g.gain.cancelScheduledValues(t); x.g.gain.setTargetAtTime(0, t, vite || 0.03); x.o.forEach(function (o) { o.stop(t + 0.25); }); } catch (e) { /* déjà fini */ } }
  S.silence = function () { fin = 0; vifs.splice(0).forEach(function (x) { eteindre(x); }); if (tenu) { clearTimeout(tenu.m); eteindre(tenu); tenu = null; } };
  function pret(duree) { S.taire(); S.silence(); fin = maintenant() + duree * 1000; return !S.muet && !document.hidden && ouvrir(); }
  function onde(f, a, vers, t) { var o = ctx.createOscillator(), g = ctx.createGain(); o.type = 'sine'; o.frequency.setValueAtTime(f, t); g.gain.setValueAtTime(a, t); o.connect(g); g.connect(vers); o.start(t); return { o: o, g: g }; }
  // un son pincé ou frappé : il part d'un coup et s'éteint
  S.pincer = function (partiels, duree, force, retard) {
    duree = duree || 1.6; if (!retard && !pret(duree) || S.muet || !ctx) return; var t = ctx.currentTime + 0.01 + (retard || 0), g = ctx.createGain(); if (retard) fin = Math.max(fin, maintenant() + (retard + duree) * 1000); force = force || 1;
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(force, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0005, t + duree); g.connect(sortie);
    var l = P.doser(partiels).map(function (x) { return onde(x[0], x[1], g, t).o; }); l.forEach(function (o) { o.stop(t + duree + 0.05); }); vifs.push({ o: l, g: g });
  };
  // plusieurs notes à la suite : [[partiels, départ]]
  S.suite = function (notes, duree) { if (!pret(duree)) return; notes.forEach(function (n) { S.pincer(n[0], duree, 1, n[1] + 0.01); }); };
  // un son tenu, que les gestes changent sans le couper. force : 0 à 1
  S.tenir = function (partiels, force, duree) {
    S.taire(); duree = duree || 2; force = force === undefined ? 1 : force; if (!tenu || tenu.clics) { if (!pret(duree)) return; } else if (S.muet) return; fin = maintenant() + duree * 1000;
    var t = ctx.currentTime, l = P.doser(partiels); if (!tenu) { tenu = { g: ctx.createGain(), o: [], v: [] }; tenu.g.gain.setValueAtTime(0.0001, t); tenu.g.connect(sortie); }
    tenu.g.gain.cancelScheduledValues(t); tenu.g.gain.setTargetAtTime(force, t, 0.03);
    l.forEach(function (x, i) { var v = tenu.v[i]; if (!v) { v = tenu.v[i] = onde(x[0], 0, tenu.g, t); tenu.o.push(v.o); } v.o.frequency.setTargetAtTime(x[0], t, 0.012); v.g.gain.setTargetAtTime(x[1], t, 0.02); });
    for (var i = l.length; i < tenu.v.length; i++) tenu.v[i].g.gain.setTargetAtTime(0, t, 0.02); clearTimeout(tenu.m); tenu.m = setTimeout(S.silence, duree * 1000);
  };
  function boucle(s, duree, clics) {
    var b = ctx.createBuffer(1, s.length, ctx.sampleRate), x = ctx.createBufferSource(), g = ctx.createGain(), t = ctx.currentTime; b.getChannelData(0).set(s); x.buffer = b; x.loop = true; g.gain.setValueAtTime(0.0001, t); g.gain.setTargetAtTime(1, t, 0.01); x.connect(g); g.connect(sortie); x.start(t);
    tenu = { o: [x], g: g, v: [], clics: clics, m: setTimeout(S.silence, duree * 1000) };
  }
  // des clics réguliers : [[combien par seconde, hauteur du choc]]
  S.clics = function (voies, duree) { duree = duree || 2.5; if (pret(duree)) { var c = P.clics(voies, ctx.sampleRate); boucle(c.s, duree, true); } };
  // un bruit : rien ne s'y répète. « mer » monte et descend, « chut » est un souffle
  S.bruit = function (sorte, duree) {
    if (!pret(duree || 2)) return; var n = ctx.sampleRate * 2, s = new Float32Array(n), b = 0, i, x; for (i = 0; i < n; i++) { x = Math.random() * 2 - 1; b += (sorte === 'mer' ? 0.06 : 0.35) * (x - b); s[i] = sorte === 'mer' ? 1.5 * b * (0.35 + 0.65 * Math.pow(Math.sin(Math.PI * i / n), 2)) : 0.4 * (x - b) * Math.min(1, i / 2000); } boucle(s, duree || 2, true);
  };
  S.sonne = function () { return fin > maintenant(); };
  function partir() { S.taire(); if (ctx) S.silence(); fin = 0; if (S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  return S;
})();
