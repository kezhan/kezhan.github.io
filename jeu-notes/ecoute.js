/* L'oreille du jeu : elle écoute par le micro et dit la note, ou dit honnêtement qu'elle n'entend pas de note claire. Rien n'est enregistré ni envoyé : le son est analysé ici, puis oublié.
 * Le calcul de la hauteur (YIN) est celui du piano, partitions/oreille.js ; ici on l'étend de 60 à 2 000 hertz, on se méfie des fausses octaves, et l'on attend que la note soit stable.
 * Ecoute.analyser(x, taux) : { f, clair } ou null ; Ecoute.Suivi : du son au fil du temps à une note sûre ; Ecoute.ouvrir / pause / fermer : le micro. verifier.js nourrit les deux premiers de sons fabriqués. */
(function (R) {
  'use strict';
  var yin = R.Oreille.yin, E = { MIN: 60, MAX: 2000, ouvert: false }, SEUIL = 0.22;
  E.midi = function (f) { return 69 + 12 * Math.log(f / 440) / Math.LN2; };
  // combien de valeurs il faut : 43 millisecondes de son et une période du plus grave
  E.taille = function (taux) { var p = taux > 32000 ? 2 : 1, max = Math.ceil(taux / p / 55); return p * (Math.round(0.043 * taux / p) + max + 3); };
  // un passe-bas doux (2 200 hertz) : au-dessus, il n'y a que le souffle et des harmoniques trop serrées pour être mesurées
  function adoucir(x, taux) {
    var w = 2 * Math.PI * 2200 / taux, al = Math.sin(w) / 1.4142, c = Math.cos(w), a0 = 1 + al, b0 = (1 - c) / 2 / a0, b1 = (1 - c) / a0, a1 = -2 * c / a0, a2 = (1 - al) / a0, y = new Float32Array(x.length), i, x1 = x[0], x2 = x[0], y1 = x[0], y2 = x[0], v;
    for (i = 0; i < x.length; i++) { v = b0 * x[i] + b1 * x1 + b0 * x2 - a1 * y1 - a2 * y2; x2 = x1; x1 = x[i]; y2 = y1; y1 = v; y[i] = v; } return y;
  }
  // le vrai creux de la courbe, entre deux valeurs : [où, combien]
  function creux(c, j) { var a = c[j - 1], b = c[j], d = c[j + 1], q = a + d - 2 * b; return q > 0 ? [j + (a - d) / (2 * q), Math.max(0, b - (a - d) * (a - d) / (8 * q))] : [j, b]; }
  function plusBas(c, a, b) { var j = a, k; for (k = a; k <= b; k++) if (c[k] < c[j]) j = k; return j; }
  E.analyser = function (son, taux) {
    var p = taux > 32000 ? 2 : 1, tx = taux / p, max = Math.ceil(tx / 55), min = Math.max(2, Math.floor(tx / 2300)), n = Math.round(0.043 * tx), long = n + max + 3, x, y, debut = son.length - p * long, i, k; if (debut < 0) return null;
    y = adoucir(son.subarray(debut), taux); if (p === 2) { x = new Float32Array(long); for (i = 0; i < long; i++) x[i] = (y[2 * i] + y[2 * i + 1]) / 2; } else x = y;
    var r = yin(x, n, min, max, SEUIL); if (!r) return null; var v = creux(r.c, plusBas(r.c, Math.max(2, Math.round(r.t) - 1), Math.min(max, Math.round(r.t) + 1))), t = v[0], d = v[1];
    // fausse octave : quand la fondamentale est faible, la moitié ou le tiers de la période se ressemble déjà « presque ». Si la période entière est bien plus nette, c'est elle.
    if (d > 0.045) [2, 3].some(function (m) { var c = t * m, b = Math.min(max, Math.ceil(c * 1.03)), a = Math.floor(c * 0.97), z; if (b <= a) return false; z = creux(r.c, plusBas(r.c, a, b)); if (z[1] > d * 0.4) return false; t = z[0]; d = z[1]; return true; });
    // on affine sur plusieurs périodes : à 2 000 hertz, une seule ne fait que douze valeurs
    for (k = Math.min(8, Math.floor((max - 1) / t)); k > 1; k--) { var q = Math.round(t * k), g = creux(r.c, plusBas(r.c, q - 1, Math.min(max, q + 1))); if (g[1] < d + 0.05 && Math.abs(g[0] / k / t - 1) < 0.02) { t = g[0] / k; break; } }
    var f = tx / t; return f < E.MIN * 0.97 || f > E.MAX * 1.03 ? null : { f: f, clair: 1 - d };
  };
  function mediane(l) { l = l.slice().sort(function (a, b) { return a - b; }); return l[l.length >> 1]; }
  /* Du son à une note sûre. court : une corde pincée, un verre tapé, qui s'éteignent vite (150 ms suffisent) ; sinon il faut tenir (280 ms).
   * pousser(son, taux, temps en ms) rend { etat, f, m, force } ; etat : « silence », « cherche » (cela commence), « note » (sûre), « flou » (assez fort, depuis plus d'une seconde, mais pas une note). */
  E.Suivi = function (court) {
    var h = [], niveaux = [], brut = 0, tient = court ? 150 : 280, fenetre = tient + 90;
    this.vider = function () { h = []; brut = 0; };
    this.pousser = function (son, taux, t) {
      var s = 0, n = Math.min(2048, son.length), i, fond, r, l, m, pres; for (i = son.length - n; i < son.length; i++) s += son[i] * son[i]; s = Math.sqrt(s / n);
      niveaux.push([t, s]); while (niveaux.length && niveaux[0][0] < t - 5000) niveaux.shift();
      fond = Math.min.apply(null, niveaux.map(function (x) { return x[1]; }));                      // le bruit de la pièce : le moment le plus calme des cinq dernières secondes
      if (s < Math.max(0.004, Math.min(0.02, fond * 2))) { h = []; brut = 0; return { etat: 'silence', force: s }; }
      brut = brut || t; r = E.analyser(son, taux); h.push([t, r ? E.midi(r.f) : null]); while (h[0][0] < t - fenetre) h.shift();
      l = h.filter(function (x) { return x[1] !== null; }).map(function (x) { return x[1]; });
      if (l.length > 3 && l.length >= h.length * 0.7) { m = mediane(l); pres = l.filter(function (x) { return Math.abs(x - m) < 0.45; }).length; if (t - h[0][0] >= tient && pres >= h.length * 0.7 && Math.abs(h[h.length - 1][1] - m) < 0.8 && h[h.length - 1][1] !== null) { brut = t; return { etat: 'note', m: m, f: 440 * Math.pow(2, (m - 69) / 12), force: s }; } }
      return { etat: t - brut > 1100 ? 'flou' : 'cherche', force: s };
    };
  };

  /* ---------- le micro : ouvert sur un geste, fermé dès qu'on s'en va ---------- */
  var ctx = null, flux = null, minuterie = 0, sourd = 0, tour = 0;
  E.ouvrir = function (quand, court) {
    E.fermer(); var AC = R.AudioContext || R.webkitAudioContext, ici = ++tour, le; if (!AC || !navigator.mediaDevices || !navigator.mediaDevices.getUserMedia) return Promise.reject(new Error('sans micro'));
    le = ctx = new AC(); if (ctx.state === 'suspended') ctx.resume();                               // créé pendant le toucher, sinon l'iPad le laisse muet
    return navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false } }).then(function (f) {
      if (ici !== tour) { f.getTracks().forEach(function (p) { p.stop(); }); throw new Error('arrêté'); }
      flux = f; E.ouvert = true; sourd = 0; var a = le.createAnalyser(), haut = le.createBiquadFilter(), taille = E.taille(le.sampleRate), x, suivi = new E.Suivi(court), etait = false;
      a.fftSize = Math.pow(2, Math.ceil(Math.log(taille) / Math.LN2)); a.smoothingTimeConstant = 0; x = new Float32Array(a.fftSize); haut.type = 'highpass'; haut.frequency.value = 45;
      le.createMediaStreamSource(f).connect(haut); haut.connect(a);
      f.getTracks().forEach(function (p) { p.onended = function () { if (ici === tour) { E.fermer(); quand({ etat: 'perdu' }); } }; });
      minuterie = setInterval(function () { var t = performance.now(); if (t < sourd) { etait = true; return; } if (etait) { etait = false; suivi.vider(); } a.getFloatTimeDomainData(x); quand(suivi.pousser(x, le.sampleRate, t), t); }, 30);
    }).catch(function (e) { if (ici === tour) E.fermer(); throw e; });
  };
  E.pause = function (ms) { sourd = Math.max(sourd, performance.now() + ms); };                      // le jeu parle ou joue : il ne s'écoute pas lui-même
  E.enPause = function () { return performance.now() < sourd; };
  E.reprendre = function () { sourd = Math.min(sourd, performance.now() + 250); };
  E.fermer = function () { tour++; clearInterval(minuterie); E.ouvert = false; if (flux) flux.getTracks().forEach(function (p) { p.onended = null; p.stop(); }); if (ctx) try { ctx.close(); } catch (e) { /* déjà fermé */ } flux = ctx = null; };
  if (R.addEventListener && R.document) { R.addEventListener('pagehide', E.fermer); }
  if (typeof module !== 'undefined') module.exports = E; else R.Ecoute = E;
})(typeof window !== 'undefined' ? window : global);
