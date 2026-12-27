// L'oreille : écoute le piano par le micro de la tablette. Le son n'est ni enregistré ni envoyé, il est analysé ici, dans la page.
// oreille.attendre(hauteur MIDI, accompagnée) puis, à chaque note : quand.juste() ou quand.autre(hauteur entendue).
window.Oreille = function (quand) {
  var ctx = null, flux = null, analyseur, minuterie, son, spectre, attendue = null, accompagnee = false;
  var niveaux = [], bandes = [], suivie = null, tenue = 0, jugee = null, attaque = false, derniere = null, sourdJusqua = 0;

  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  function ecart(a, b) { return Math.abs((a - b + 126) % 12 - 6); }   // en demi-tons, l'octave ne compte pas

  // la hauteur MIDI du son, réduit de moitié, ou null si ce n'est pas une note claire. Le calcul est Oreille.yin, tout en bas
  function hauteur() {
    var taux = ctx.sampleRate / 2, n = 1024, max = Math.ceil(taux / 110), min = Math.floor(taux / 1200), x = new Float32Array(n + max + 2), debut = son.length - 2 * x.length, i, r;
    for (i = 0; i < x.length; i++) x[i] = (son[debut + 2 * i] + son[debut + 2 * i + 1]) / 2;
    r = window.Oreille.yin(x, n, min, max, 0.18);
    return r ? 69 + 12 * Math.log(taux / r.t / 440) / Math.LN2 : null;
  }

  // la note attendue au milieu d'un accompagnement : sa fréquence dépasse-t-elle ses voisines, et presque tout le reste ?
  function bande(m) {
    var pas = ctx.sampleRate / analyseur.fftSize, c = Math.round(hz(m) / pas), v = -200, i;
    for (i = c - 1; i <= c + 1; i++) v = Math.max(v, spectre[i]);
    return v;
  }

  function ecouter() {
    if (attendue === null || performance.now() < sourdJusqua) return;   // la note qui vient d'être reconnue monte encore
    analyseur.getFloatTimeDomainData(son);
    var s = 0, n = 1024, i;
    for (i = son.length - n; i < son.length; i++) s += son[i] * son[i];
    var rms = Math.sqrt(s / n), creux = Math.min.apply(null, niveaux.length ? niveaux : [rms]);
    niveaux.push(rms); if (niveaux.length > 6) niveaux.shift();
    if (rms > 0.004 && rms > creux * 1.09) { if (!attaque) tenue = 0; attaque = true; }   // une touche vient d'être enfoncée
    if (accompagnee) {
      analyseur.getFloatFrequencyData(spectre);
      var b = bande(attendue), bas = Math.min.apply(null, bandes.length ? bandes : [b]), haut = -200, voisin = attendue < 59 ? 2 : 1;   // dans le grave, deux notes à un demi-ton se confondent dans le spectre
      for (i = 20; i < 400; i++) haut = Math.max(haut, spectre[i]);
      bandes.push(b); if (bandes.length > 8) bandes.shift();
      if (rms > 0.004 && b > haut - 26 && b > bas + 1.5 && b > bande(attendue - voisin) + 4 && b > bande(attendue + voisin) + 4) valider();
      return;
    }
    if (rms < 0.004) { suivie = null; tenue = 0; return; }
    var h = hauteur();
    if (h === null) return;
    var m = Math.round(h);
    if (m === suivie) tenue++; else { suivie = m; tenue = 1; jugee = null; }
    if (tenue < 2) return;
    var neuve = attaque || (derniere !== null && ecart(m, derniere) >= 1);   // la même note ne compte deux fois que rejouée
    if (!neuve) return;
    if (ecart(h, attendue) < 0.6) valider();
    else if (tenue >= (m === derniere ? 12 : 6) && jugee !== m && attaque) { jugee = m; attaque = false; derniere = m; quand.autre(m); }
  }

  function valider() {
    derniere = attendue;   // jamais la hauteur entendue : un peu haute à l'attaque, elle compterait ensuite pour une autre note
    attaque = false; jugee = null; tenue = 0; bandes = []; niveaux = [];
    sourdJusqua = performance.now() + (accompagnee ? 170 : 110); attendue = null;
    quand.juste();
  }

  this.ouvrir = function () {
    var AC = window.AudioContext || window.webkitAudioContext;
    if (!AC || !navigator.mediaDevices) return Promise.reject(new Error('sans micro'));
    ctx = new AC();   // créé pendant le toucher, sinon l'iPad le laisse muet
    var le = ctx;
    if (ctx.state === 'suspended') ctx.resume();
    return navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false } }).then(function (f) {
      if (ctx !== le) { f.getTracks().forEach(function (p) { p.stop(); }); throw new Error('arrêté'); }
      flux = f; analyseur = ctx.createAnalyser(); analyseur.fftSize = 8192; analyseur.smoothingTimeConstant = 0;
      son = new Float32Array(4096 * 2); spectre = new Float32Array(analyseur.frequencyBinCount);
      var bout = ctx.createMediaStreamSource(f);   // trois passe-bas : les battements du mode « En rythme », très aigus, n'arrivent pas à l'analyse
      for (var i = 0; i < 3; i++) { var bas = ctx.createBiquadFilter(); bas.type = 'lowpass'; bas.frequency.value = 2000; bout.connect(bas); bout = bas; }
      bout.connect(analyseur);
      minuterie = setInterval(ecouter, 25);
    });
  };
  this.attendre = function (m, avec) { while (m < 48) m += 12; attendue = m;   // trop grave pour l'analyse : on écoute son octave, qui sonne aussi
    accompagnee = avec; bandes = []; };
  this.fermer = function () {
    clearInterval(minuterie); attendue = null; derniere = null; attaque = false; niveaux = []; suivie = null;
    if (flux) flux.getTracks().forEach(function (p) { p.stop(); });
    if (ctx) ctx.close();
    flux = ctx = null;
  };
};

// YIN : la période d'un son, celle où il se ressemble le plus à lui-même. x : au moins n + max + 2 valeurs ; min et max : les périodes cherchées, en valeurs ; seuil : au-delà, ce n'est pas une note.
// Rend { t: la période, d: ce qui diffère d'une période à l'autre (0 : rien, 1 : tout), c: la courbe }, ou null. Sert ici (hauteur) et dans jeu-notes/ecoute.js.
window.Oreille.yin = function (x, n, min, max, seuil) {
  var cmnd = new Float32Array(max + 2), somme = 0, i, t, s, d;
  cmnd[0] = 1;
  for (t = 1; t <= max + 1; t++) {
    s = 0;
    for (i = 0; i < n; i++) { d = x[i] - x[i + t]; s += d * d; }
    somme += s; cmnd[t] = somme ? s * t / somme : 1;
  }
  for (t = min; t <= max; t++) {
    if (cmnd[t] < seuil) {
      while (t < max && cmnd[t + 1] < cmnd[t]) t++;
      var a = cmnd[t - 1], b = cmnd[t], c = cmnd[t + 1], q = a + c - 2 * b;
      return { t: t + (q ? (a - c) / (2 * q) : 0), d: b, c: cmnd };
    }
  }
  return null;
};
