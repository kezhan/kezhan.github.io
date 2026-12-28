/* Ce qui s'entend et ce qui s'écoute : la voix, les notes, le métronome, et le micro.
 * Le micro : rien ne l'ouvre sans l'accord d'un adulte (jeu.js) et un toucher de l'enfant. Le son est analysé ou gardé dans la page seulement ;
 * il n'est ni envoyé, ni écrit dans la mémoire de l'appareil, et tout se ferme dès qu'on quitte l'écran ou la page. */
window.Son = (function () {
  'use strict';
  var M = window.Musique, S = { muet: false }, ctx = null, sortie = null, voix = null, bruit = null;

  /* ---------- la voix ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); voix = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  S.parle = function () { try { return speechSynthesis.speaking; } catch (e) { return false; } };
  S.dire = function (t, fin) {      // fin() vient toujours, même sans voix : le jeu n'attend jamais une voix absente
    var fini = false, garde, parti = false; function suite() { if (fini) return; fini = true; clearTimeout(garde); if (fin) fin(); }
    S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance) { setTimeout(suite, 0); return; }
    try {
      var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.94; u.onstart = function () { parti = true; }; u.onend = u.onerror = suite; speechSynthesis.speak(u);
      garde = setTimeout(function () { if (!parti) suite(); else garde = setTimeout(suite, 2000 + 110 * t.length); }, 1800);
    } catch (e) { setTimeout(suite, 0); }
  };

  /* ---------- les notes ---------- */
  function ouvrir() {
    try {
      ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume();
      if (!sortie) { sortie = ctx.createDynamicsCompressor(); var g = ctx.createGain(); g.gain.value = 0.85; sortie.connect(g); g.connect(ctx.destination); }
      return true;
    } catch (e) { ctx = null; return false; }
  }
  S.ouvrir = ouvrir; S.contexte = function () { return ctx; };
  var TIMBRES = { corde: [1, 0.55, 0.42, 0.28, 0.2, 0.13, 0.08], vent: [1, 0.35, 0.16, 0.07, 0.03], pince: [1, 0.5, 0.26, 0.14, 0.07, 0.04] }, actives = [];
  S.note = function (midi, quand, duree, type, fort) {
    if (S.muet || !ouvrir()) return; type = type || 'pince'; var t = ctx.currentTime + 0.02 + (quand || 0), v = 0.2 * (fort || 1) * (midi < 55 ? 1.5 : 1), o = ctx.createOscillator(), g = ctx.createGain(), p = TIMBRES[type];
    o.setPeriodicWave(ctx.createPeriodicWave(new Float32Array(p.length + 1), new Float32Array([0].concat(p)))); o.frequency.value = M.hz(midi); g.gain.setValueAtTime(0.0001, t);
    if (type === 'pince') { g.gain.exponentialRampToValueAtTime(v, t + 0.008); g.gain.exponentialRampToValueAtTime(0.0001, t + duree + 0.25); }
    else { g.gain.exponentialRampToValueAtTime(v * 0.75, t + 0.07); g.gain.setValueAtTime(v * 0.75, t + Math.max(0.08, duree - 0.08)); g.gain.exponentialRampToValueAtTime(0.0001, t + duree + 0.06); }
    o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.35); actives.push(o); o.onended = function () { actives.splice(actives.indexOf(o), 1); };
  };
  S.silence = function () { actives.slice().forEach(function (o) { try { o.stop(); } catch (e) { /* déjà */ } }); };
  function bois(t, f, v) {      // un petit bloc de bois
    var o = ctx.createOscillator(), g = ctx.createGain(); o.type = 'triangle'; o.frequency.setValueAtTime(f * 1.25, t); o.frequency.exponentialRampToValueAtTime(f, t + 0.02); g.gain.setValueAtTime(v, t); g.gain.exponentialRampToValueAtTime(0.0001, t + 0.09); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + 0.1);
  }
  S.peau = function (quand, v) {      // un tambour doux
    if (S.muet || !ouvrir()) return; var t = ctx.currentTime + 0.02 + (quand || 0), n = ctx.sampleRate * 0.12 | 0, i, x; if (!bruit) { bruit = ctx.createBuffer(1, n, ctx.sampleRate); x = bruit.getChannelData(0); for (i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.pow(1 - i / n, 5); }
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(); s.buffer = bruit; f.type = 'lowpass'; f.frequency.value = 1400; g.gain.value = v || 0.5; s.connect(f); f.connect(g); g.connect(sortie); s.start(t); bois(t, 150, 0.35 * (v || 0.5));
  };
  S.oui = function () { S.note(79, 0, 0.12); S.note(84, 0.1, 0.3); }; S.presque = function () { S.note(67, 0, 0.14); S.note(65, 0.13, 0.25); }; S.fete = function () { [60, 64, 67, 72, 76, 79].forEach(function (m, i) { S.note(m, i * 0.11, 0.4); }); };

  /* ---------- le métronome : une horloge pour l'image et pour le son ---------- */
  S.metronome = function (quand) {
    var bpm = 80, temps = 4, t0 = 0, fait = 0, min = 0, marche = false, sec = function () { return performance.now() / 1000; };
    function semer() {
      if (!marche) return; var pas = 60 / bpm, ici = (sec() - t0) / pas;
      while (fait < ici + 0.12 / pas) { if (!S.muet && ctx && fait >= ici - 0.5) bois(ctx.currentTime + Math.max(0, t0 + fait * pas - sec()), fait % temps === 0 ? 1050 : 720, fait % temps === 0 ? 0.55 : 0.34); fait++; }
      if (quand && Math.floor(ici) !== semer.dernier && ici >= 0) { semer.dernier = Math.floor(ici); quand(semer.dernier); }
    }
    return {
      partir: function (b, n) { ouvrir(); bpm = b; temps = n || temps; t0 = sec() + 0.15; fait = 0; semer.dernier = -1; marche = true; clearInterval(min); min = setInterval(semer, 25); semer(); },
      regler: function (b) { var ici = (sec() - t0) * bpm / 60; bpm = b; t0 = sec() - ici * 60 / bpm; fait = Math.max(fait, Math.ceil(ici)); },
      arreter: function () { marche = false; clearInterval(min); }, marche: function () { return marche; }, temps: function () { return marche ? (sec() - t0) * bpm / 60 : 0; }, bpm: function () { return bpm; }
    };
  };

  /* ---------- le micro ---------- */
  var flux = null, source = null, analyseur = null, horloge = 0, bande = null, demande = 0;
  S.microPossible = function () { return !!(navigator.mediaDevices && navigator.mediaDevices.getUserMedia); };
  S.bandePossible = function () { return S.microPossible() && !!window.MediaRecorder; };
  S.fermerMicro = function () {
    demande++; clearInterval(horloge); if (bande && bande.r.state !== 'inactive') { bande.jete = true; try { bande.r.stop(); } catch (e) { /* déjà */ } } bande = null;
    if (source) source.disconnect(); if (flux) flux.getTracks().forEach(function (p) { p.stop(); }); flux = source = analyseur = null; document.body.classList.remove('ecoute');
  };
  function prendre() {      // une seule porte pour le micro
    S.fermerMicro(); ouvrir(); var moi = demande; if (!S.microPossible()) return Promise.reject(new Error('sans micro'));
    return navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false } }).then(function (f) {
      if (moi !== demande || document.hidden) { f.getTracks().forEach(function (p) { p.stop(); }); throw new Error('parti'); } flux = f; document.body.classList.add('ecoute'); return f;
    });
  }
  S.accorder = function (entendu) {      // entendu(fréquence, ou 0), quinze fois par seconde
    return prendre().then(function (f) { analyseur = ctx.createAnalyser(); analyseur.fftSize = 4096; source = ctx.createMediaStreamSource(f); source.connect(analyseur); var x = new Float32Array(4096); horloge = setInterval(function () { if (!analyseur || S.parle()) return; analyseur.getFloatTimeDomainData(x); entendu(M.hauteur(x, ctx.sampleRate)); }, 66); });
  };
  S.enregistrer = function (max, fini) {      // fini(adresse du son dans la page, secondes) ; rend une promesse tenue quand la bande tourne
    return prendre().then(function (f) {
      var bouts = [], debut = performance.now(), moi = bande = { r: new MediaRecorder(f) }, g = setTimeout(S.arreter, max * 1000); moi.r.ondataavailable = function (e) { if (e.data.size) bouts.push(e.data); };
      moi.r.onstop = function () { clearTimeout(g); if (moi.jete) return; var d = (performance.now() - debut) / 1000; bande = null; S.fermerMicro(); fini(bouts.length ? URL.createObjectURL(new Blob(bouts, { type: moi.r.mimeType })) : '', d); }; moi.r.start();
    });
  };
  S.arreter = function () { if (bande && bande.r.state === 'recording') bande.r.stop(); };
  function partir() { S.taire(); S.silence(); S.fermerMicro(); if (S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  return S;
})();
