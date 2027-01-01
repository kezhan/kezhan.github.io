// L'atelier des mosaïques : le jeu. Les images et les étapes sont dans modeles.js.
// Un seul plateau (un canvas de carreaux) sert à tous les exercices ; chaque type d'étape lui dit quoi faire d'une case touchée.
// Rien n'est envoyé nulle part : la progression et la galerie restent dans localStorage.
(function () {
  'use strict';
  var M = window.Modeles, COUL = M.COULEURS, LET = M.LETTRES;
  function $(s) { return document.querySelector(s); }
  // typographie française : espace insécable avant ? ! : ; » et après «
  function typo(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(tag, cls, txt) { var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = typo(txt); return e; }
  function ecrire(sel, txt) { $(sel).textContent = typo(txt); }
  // Les couleurs et la gomme réagissent dès que le doigt se pose (pointerdown), sans attendre le « clic » :
  // juste après un trait glissé vite, le navigateur peut avaler le toucher suivant, et la couleur ne changerait pas. Le clic reste pour le clavier.
  function presser(b, f) {
    var t = -1e9;
    b.addEventListener('pointerdown', function (e) { if (e.button) return; t = performance.now(); f.call(b); });
    b.addEventListener('click', function () { if (performance.now() - t > 700) f.call(b); });
  }
  var reduit = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  function top() { return performance.now(); }
  var ENCRE = '#2b2140', ROUGE = '#e5484d', BLEU = '#2f6fde';

  // ---------- la mémoire ----------
  var CLE = 'pixel-atelier', MAX_GALERIE = 30;
  var memo = { son: true, fait: { 4: {}, 7: {}, 9: {} }, galerie: [] };
  function oeuvreValide(o) { return o && [8, 12, 16].indexOf(o.t) >= 0 && typeof o.g === 'string' && o.g.length === o.t * o.t && o.g.split('').every(function (k) { return k === '.' || COUL[k]; }); }
  // on ne garde d'une mémoire relue que ce qui a la bonne forme : des étapes connues, des mosaïques entières
  function etapesFaites(o, age) {
    var out = {};
    if (o && typeof o === 'object') M.ETAPES[age].forEach(function (e) { if (Object.prototype.hasOwnProperty.call(o, e.id) && o[e.id]) out[e.id] = 1; });
    return out;
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.son = lu.son !== false;
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = etapesFaites(lu.fait[4], '4'); memo.fait[7] = etapesFaites(lu.fait[7], '7'); memo.fait[9] = etapesFaites(lu.fait[9], '9'); }
      if (Array.isArray(lu.galerie)) memo.galerie = lu.galerie.filter(oeuvreValide).map(function (o) { return { t: o.t, g: o.g }; }).slice(0, MAX_GALERIE);
    }
  } catch (e) { /* mémoire illisible ou interdite : on repart de zéro */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); return true; } catch (e) { return false; } }

  // ---------- le niveau suit l'enfant (joueurs.js) ----------
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function nbFaits(a) { return M.ETAPES[a].filter(function (e) { return memo.fait[a][e.id]; }).length; }
  function finie(a) { return nbFaits(a) >= M.ETAPES[a].length; }
  function serieDe(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && nbFaits('9') > 0) ? '9' : p; }

  // ---------- les sons et la voix ----------
  var ac = null, GAMME = [262, 294, 330, 392, 440, 523, 587, 659, 784, 880];
  function audio() {
    if (!memo.son) return null;
    if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
    if (ac.state === 'suspended') { try { ac.resume(); } catch (e) { /* tant pis */ } }
    return ac;
  }
  function note(f, duree, forme, vol, quand) {
    var a = audio(); if (!a) return;
    try {
      var t = a.currentTime + (quand || 0), o = a.createOscillator(), g = a.createGain();
      o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || 0.12, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* pas de son */ }
  }
  var poses = 0;
  var son = {
    pose: function () { poses++; note(GAMME[poses % 5] * 2, 0.09, 'triangle', 0.1); note(1900, 0.03, 'square', 0.025); },
    efface: function () { note(190, 0.08, 'sine', 0.09); },
    verrou: function () { note(150, 0.06, 'square', 0.04); },
    clic: function () { note(620, 0.05, 'triangle', 0.08); },
    compte: function (n) { note(GAMME[Math.min(n, 9)], 0.18, 'triangle', 0.14); },
    bien: function () { note(659, 0.12, 'triangle', 0.12); note(880, 0.2, 'triangle', 0.12, 0.1); },
    oups: function () { J.rates++; note(330, 0.16, 'sine', 0.11); note(277, 0.24, 'sine', 0.11, 0.14); },
    bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.32, 'triangle', 0.13, i * 0.11); }); }
  };
  var voix = null, derniereVoix = '';
  function choisirVoix() {
    try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; }
  }
  var voixSure = false, jeton = 0, direT = 0, enAttente = null;
  function taire() { jeton++; clearTimeout(direT); enAttente = null; try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  // puis : ce qui suit la phrase, une fois finie (sans voix : après un court instant) ; retard : le temps qu'un bruitage se termine
  function dire(texte, puis, retard) {
    if (!texte) return;
    taire(); derniereVoix = texte; enAttente = puis || null;
    var j = jeton;
    function fini() { if (j !== jeton) return; jeton++; clearTimeout(direT); enAttente = null; if (puis) puis(); }
    function garde(ms) { clearTimeout(direT); if (puis) direT = setTimeout(fini, ms); }
    if (!memo.son || document.hidden || !window.speechSynthesis || !window.SpeechSynthesisUtterance) { garde(reduit ? 300 : 620); return; }
    if (retard) { direT = setTimeout(function () { if (j === jeton) parler(texte, j, fini, garde); }, retard); return; }
    parler(texte, j, fini, garde);
  }
  function parler(texte, j, fini, garde) {
    try {
      garde(voixSure ? 1500 : 700);        // une voix qui ne démarre jamais ne bloque pas la suite
      var net = texte.replace(/[«»]/g, ''), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(texte, net) : net);      // Langues.dit : la voix d’une autre langue retrouve la phrase écrite
      u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.92;
      var partie = false, debut = top(); u.onstart = function () { partie = voixSure = true; if (j === jeton) garde(3000 + 120 * texte.length); }; u.onend = function () { var reste = 500 - (top() - debut); if (reste > 0 && j === jeton) garde(reste); else fini(); };   // jamais plus vite que l'image
      u.onerror = function () { if (j === jeton) { if (partie) fini(); else garde(reduit ? 300 : 620); } };   // voix en panne : la suite garde son rythme
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix */ }
  }

  // ---------- le rendu des carreaux ----------
  function nuance(hex, q) {            // q > 0 : vers le blanc ; q < 0 : vers le noir
    var n = parseInt(hex.slice(1), 16), c = [n >> 16, n >> 8 & 255, n & 255], vers = q > 0 ? 255 : 0, a = Math.abs(q);
    return 'rgb(' + c.map(function (v) { return Math.round(v + (vers - v) * a); }).join(',') + ')';
  }
  function arrondi(x, a, b, w, h, r) {
    r = Math.min(r, w / 2, h / 2);
    x.beginPath(); x.moveTo(a + r, b); x.lineTo(a + w - r, b); x.quadraticCurveTo(a + w, b, a + w, b + r); x.lineTo(a + w, b + h - r);
    x.quadraticCurveTo(a + w, b + h, a + w - r, b + h); x.lineTo(a + r, b + h); x.quadraticCurveTo(a, b + h, a, b + h - r); x.lineTo(a, b + r); x.quadraticCurveTo(a, b, a + r, b); x.closePath();
  }
  var cache = {}, nCache = 0;
  // un carreau émaillé de s pixels : ombre, biseau clair en haut à gauche, sombre en bas à droite, petit reflet
  function carreau(k, s, v) {
    var cle = k + s + '_' + v, c = cache[cle];
    if (c) return c;
    if (nCache > 400) { cache = {}; nCache = 0; }
    c = document.createElement('canvas'); c.width = c.height = s;
    var x = c.getContext('2d'), j = Math.max(1, s * 0.05), a = s - 2 * j, r = Math.max(2, s * 0.17), h = a - s * 0.035;
    x.fillStyle = 'rgba(43,33,64,.3)'; arrondi(x, j, j + s * 0.045, a, h, r); x.fill();
    x.fillStyle = nuance(COUL[k].hex, [0, 0.08, -0.07][v % 3]); arrondi(x, j, j, a, h, r); x.fill();
    x.save(); x.clip();
    x.fillStyle = 'rgba(255,255,255,.32)'; x.fillRect(j, j, a, s * 0.12);
    x.fillStyle = 'rgba(255,255,255,.15)'; x.fillRect(j, j, s * 0.1, a);
    x.fillStyle = 'rgba(0,0,0,.17)'; x.fillRect(j, j + h - s * 0.11, a, s * 0.11);
    x.fillStyle = 'rgba(0,0,0,.09)'; x.fillRect(j + a - s * 0.09, j, s * 0.09, a);
    x.fillStyle = 'rgba(255,255,255,.42)'; x.beginPath(); x.ellipse(j + a * 0.3, j + a * 0.27, a * 0.15, a * 0.07, -0.6, 0, 6.3); x.fill();
    x.restore();
    x.strokeStyle = k === 'W' ? 'rgba(43,33,64,.4)' : 'rgba(43,33,64,.25)'; x.lineWidth = Math.max(1, s * 0.03); arrondi(x, j, j, a, h, r); x.stroke();
    cache[cle] = c; nCache++;
    return c;
  }
  function creux(x, a, b, s) {
    x.fillStyle = '#d3c2a4'; arrondi(x, a + s * 0.07, b + s * 0.07, s * 0.86, s * 0.86, s * 0.16); x.fill();
    x.fillStyle = '#e6d8be'; arrondi(x, a + s * 0.1, b + s * 0.12, s * 0.8, s * 0.78, s * 0.14); x.fill();
  }
  function variante(c, r) { return (c * 7 + r * 13 + (c * r) % 5) % 3; }

  // une image entière dans un petit canvas (modèle, vignette du mur, galerie). opts : etiquettes, anneau (case à entourer), combien (carreaux posés)
  function vignette(cv, img, opts) {
    opts = opts || {};
    var cases = typeof img === 'string' ? img.split('') : M.aPlat(img), cols = opts.cols || (typeof img === 'string' ? Math.sqrt(img.length) : img[0].length), rows = cases.length / cols;
    var x = cv.getContext('2d'), W = cv.width, H = cv.height, lab = opts.etiquettes ? 0.6 : 0, pad = Math.round(Math.min(W, H) * 0.035);
    var s = Math.floor(Math.min((W - 2 * pad) / (cols + lab), (H - 2 * pad) / (rows + lab))), gw = s * (cols + lab), gh = s * (rows + lab);
    var ox = Math.round((W - gw) / 2 + lab * s), oy = Math.round((H - gh) / 2 + lab * s);
    x.clearRect(0, 0, W, H);
    x.fillStyle = '#efe3cf'; arrondi(x, ox - lab * s - pad, oy - lab * s - pad, gw + 2 * pad, gh + 2 * pad, s * 0.3); x.fill();
    if (lab) {
      x.fillStyle = ENCRE; x.font = '800 ' + Math.round(s * 0.42) + 'px "Baloo 2", sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle';
      for (var c0 = 0; c0 < cols; c0++) x.fillText(LET.charAt(c0), ox + c0 * s + s / 2, oy - lab * s / 2);
      for (var r0 = 0; r0 < rows; r0++) x.fillText(String(r0 + 1), ox - lab * s / 2, oy + r0 * s + s / 2 + 1);
    }
    var ordre = opts.ordre, limite = opts.combien == null ? cases.length : opts.combien;
    for (var i = 0; i < cases.length; i++) {
      var c = i % cols, r = (i - c) / cols, a = ox + c * s, b = oy + r * s;
      creux(x, a, b, s);
    }
    for (var n = 0; n < cases.length; n++) {
      var idx = ordre ? ordre[n] : n, k = cases[idx];
      if (k === '.' || n >= limite) continue;
      x.drawImage(carreau(k, s, variante(idx % cols, Math.floor(idx / cols))), ox + (idx % cols) * s, oy + Math.floor(idx / cols) * s);
    }
    if (opts.anneau != null && opts.anneau >= 0) {
      x.strokeStyle = ROUGE; x.lineWidth = Math.max(3, s * 0.12);
      arrondi(x, ox + (opts.anneau % cols) * s + 1, oy + Math.floor(opts.anneau / cols) * s + 1, s - 2, s - 2, s * 0.2); x.stroke();
    }
  }

  // ---------- le plateau ----------
  function Plateau(cv, cadre) {
    var P = this;
    P.cv = cv; P.cadre = cadre; P.x = cv.getContext('2d');
    P.cols = 1; P.rows = 1; P.cases = ['.']; P.fixes = {}; P.pop = {}; P.clign = []; P.marques = {};
    P.guide = null; P.cercle = -1; P.actif = false; P.poseA = {}; P.surCase = null; P.surFin = null; P.dernier = -1; P.vagueT = 0; P.trait = null; P.raf = 0;
    P.couleur = 'R'; P.gomme = false; P.s = 40; P.ox = 0; P.oy = 0; P.w = 0; P.h = 0; P.d = 1;
    function indice(e) {
      var b = cv.getBoundingClientRect(), c = Math.floor((e.clientX - b.left - P.ox) / P.s), r = Math.floor((e.clientY - b.top - P.oy) / P.s);
      return (c < 0 || r < 0 || c >= P.cols || r >= P.rows) ? -1 : r * P.cols + c;
    }
    cv.addEventListener('pointerdown', function (e) {
      if (!P.actif || !P.surCase || P.trait || (e.button && e.button !== 0)) return;
      var i = indice(e); if (i < 0) return;
      e.preventDefault();
      try { cv.setPointerCapture(e.pointerId); } catch (err) { /* vieux navigateur */ }
      P.trait = { id: e.pointerId, touche: {}, avant: {} }; P.dernier = i;
      P.surCase(i, true, P.trait); P.animer();
    });
    cv.addEventListener('pointermove', function (e) {
      if (!P.trait || e.pointerId !== P.trait.id) return;
      var i = indice(e); if (i < 0 || i === P.dernier) return;
      var c0 = P.dernier % P.cols, r0 = Math.floor(P.dernier / P.cols), c1 = i % P.cols, r1 = Math.floor(i / P.cols), n = Math.max(Math.abs(c1 - c0), Math.abs(r1 - r0));
      for (var k = 1; k <= n; k++) P.surCase(Math.round(r0 + (r1 - r0) * k / n) * P.cols + Math.round(c0 + (c1 - c0) * k / n), false, P.trait);   // un doigt rapide ne saute pas de case
      P.dernier = i; P.animer();
    });
    function fin(e) {
      if (!P.trait || e.pointerId !== P.trait.id) return;
      var t = P.trait; P.trait = null;
      if (P.surFin) P.surFin(t);
      P.animer();
    }
    cv.addEventListener('pointerup', fin); cv.addEventListener('pointercancel', fin);
  }
  Plateau.prototype.regler = function (o) {
    this.cols = o.cols; this.rows = o.rows; this.cases = o.cases; this.fixes = o.fixes || {}; this.etiquettes = !!o.etiquettes; this.axe = o.axe || '';
    this.fantome = o.fantome || null; this.blocs = o.blocs || 0; this.noms = o.noms || null; this.zero = !!o.zero; this.maxi = o.maxi || 84; this.bulle = o.bulle || 0;
    this.pop = {}; this.poseA = {}; this.clign = []; this.marques = {}; this.guide = null; this.cercle = -1; this.dernier = -1; this.vagueT = 0; this.trait = null; this.actif = true;
    this.mesurer();
  };
  Plateau.prototype.mesurer = function () {
    var b = this.cadre.getBoundingClientRect();
    if (b.width < 40 || b.height < 40) return;
    var lab = this.etiquettes ? 0.62 : 0, pad = 9, marge = Math.min(b.width, b.height) < 420 ? 11 : 16, P = this;
    function taille(h) { return Math.max(14, Math.min(P.maxi, Math.floor(Math.min((b.width - 2 * marge - 2 * pad) / (P.cols + lab), (h - 2 * marge - 2 * pad) / (P.rows + lab))))); }
    // une bande libre sous le plateau pour la bulle d'aide, tant qu'elle ne rapetisse pas (ou presque pas) les cases ; sinon la bulle se pose sur le plateau, loin de la case dont elle parle
    var s = taille(b.height), bande = 0;
    if (this.bulle) { var s2 = taille(b.height - this.bulle); if (s2 === s || s2 >= 60) { s = s2; bande = this.bulle; } }
    this.cadre.classList.toggle('bande', bande > 0); this.cv.style.marginBottom = bande ? bande + 'px' : '';
    this.s = s; this.d = Math.min(2, window.devicePixelRatio || 1); this.ox = this.oy = pad + Math.round(lab * s);
    this.w = this.ox + s * this.cols + pad; this.h = this.oy + s * this.rows + pad;
    this.cv.style.width = this.w + 'px'; this.cv.style.height = this.h + 'px';
    this.cv.width = Math.round(this.w * this.d); this.cv.height = Math.round(this.h * this.d);
    this.dessiner(top());
  };
  Plateau.prototype.clignoter = function (i, couleur, duree) { this.clign.push({ i: i, c: couleur || ROUGE, t0: top(), duree: duree || 2600 }); this.animer(); };
  Plateau.prototype.vague = function () { this.vagueT = top(); this.animer(); };
  Plateau.prototype.xy = function (i) { var b = this.cv.getBoundingClientRect(); return { x: b.left + this.ox + (i % this.cols + 0.5) * this.s, y: b.top + this.oy + (Math.floor(i / this.cols) + 0.5) * this.s }; };
  Plateau.prototype.animer = function () {
    var P = this;
    if (P.raf) return;
    P.raf = requestAnimationFrame(function pas(t) {
      P.raf = 0;
      if (P.dessiner(t)) P.raf = requestAnimationFrame(pas);
    });
  };
  // dessine tout ; renvoie vrai tant qu'une animation est en cours
  Plateau.prototype.dessiner = function (t) {
    var P = this, x = P.x, s = P.s, d = P.d, ox = P.ox, oy = P.oy, cols = P.cols, rows = P.rows, encore = false, i, c, r, a, b;
    var sp = Math.round(s * d);
    x.setTransform(d, 0, 0, d, 0, 0); x.clearRect(0, 0, P.w, P.h);
    x.fillStyle = '#efe3cf'; arrondi(x, 0, 0, P.w, P.h, 14); x.fill();
    x.fillStyle = '#e0d0b4'; arrondi(x, ox - 4, oy - 4, s * cols + 8, s * rows + 8, 9); x.fill();
    if (P.etiquettes) {
      var dc = P.dernier >= 0 ? P.dernier % cols : -1, dr = P.dernier >= 0 ? Math.floor(P.dernier / cols) : -1, m = ox - 9, gc = P.guide ? P.guide.cols : [], gr = P.guide ? P.guide.r : -1;
      x.font = '800 ' + Math.max(11, Math.round(s * 0.4)) + 'px "Baloo 2", system-ui, sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle';
      for (c = 0; c < cols; c++) {
        var fortC = c === dc || gc.indexOf(c) >= 0;
        if (fortC) { x.fillStyle = gc.indexOf(c) >= 0 ? '#9fd0ff' : '#ffc93c'; arrondi(x, ox + c * s + s * 0.14, 6, s * 0.72, m - 5, 8); x.fill(); }
        x.fillStyle = ENCRE; x.globalAlpha = fortC ? 1 : 0.72; x.fillText(P.noms && P.noms.c ? P.noms.c[c] : LET.charAt(c), ox + c * s + s / 2, 9 + m / 2 - 1);
      }
      for (r = 0; r < rows; r++) {
        var fortR = r === dr || r === gr;
        if (fortR) { x.globalAlpha = 1; x.fillStyle = r === gr ? '#9fd0ff' : '#ffc93c'; arrondi(x, 6, oy + r * s + s * 0.14, m - 5, s * 0.72, 8); x.fill(); }
        x.fillStyle = ENCRE; x.globalAlpha = fortR ? 1 : 0.72; x.fillText(P.noms && P.noms.r ? P.noms.r[r] : String(r + 1), 9 + m / 2 - 2, oy + r * s + s / 2 + 1);
      }
      x.globalAlpha = 1;
    }
    if (P.guide) {                         // la colonne et la ligne à suivre du doigt
      x.fillStyle = 'rgba(47,111,222,.16)';
      P.guide.cols.forEach(function (gcol) { x.fillRect(ox + gcol * s, oy, s, s * rows); });
      x.fillRect(ox, oy + P.guide.r * s, s * cols, s);
    }
    for (i = 0; i < P.cases.length; i++) {
      c = i % cols; r = (i - c) / cols; a = ox + c * s; b = oy + r * s;
      var k = P.cases[i];
      if (k === '.') {
        creux(x, a, b, s);
        if (P.fantome && P.fantome[i] !== '.') {
          x.globalAlpha = 0.3; x.drawImage(carreau(P.fantome[i], sp, variante(c, r)), a, b, s, s); x.globalAlpha = 1;
          x.setLineDash([4, 4]); x.strokeStyle = ENCRE; x.lineWidth = 1.5; arrondi(x, a + 3, b + 3, s - 6, s - 6, s * 0.14); x.stroke(); x.setLineDash([]);
        }
        continue;
      }
      var e = 1, age = P.pop[i] ? t - P.pop[i] : 999;
      if (!reduit && age < 220) { var q = age / 220; e = q < 0.6 ? 0.55 + 0.6 * (q / 0.6) : 1.15 - 0.15 * ((q - 0.6) / 0.4); encore = true; }
      else if (P.pop[i]) delete P.pop[i];
      if (P.vagueT && !reduit) {           // la vague de la réussite : chaque carreau saute à son tour
        var w = (t - P.vagueT - (c + r) * 55) / 260;
        if (w > 0 && w < 1) e *= 1 + 0.16 * Math.sin(w * Math.PI);
      }
      var sprite = carreau(k, sp, variante(c, r));
      if (e === 1) x.drawImage(sprite, a, b, s, s); else x.drawImage(sprite, a + s * (1 - e) / 2, b + s * (1 - e) / 2, s * e, s * e);
      if (P.marques[i]) {
        x.fillStyle = '#fffaf0'; x.strokeStyle = ENCRE; x.lineWidth = 2.5; x.beginPath(); x.arc(a + s / 2, b + s / 2, s * 0.27, 0, 6.3); x.fill(); x.stroke();
        x.fillStyle = ENCRE; x.font = '800 ' + Math.round(s * 0.36) + 'px "Baloo 2", system-ui, sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(String(P.marques[i]), a + s / 2, b + s / 2 + 2);
      }
    }
    if (P.vagueT) { if (t - P.vagueT < (cols + rows) * 55 + 300) encore = true; else P.vagueT = 0; }
    if (P.blocs) {                         // les grands carrés de l'agrandissement
      x.strokeStyle = 'rgba(43,33,64,.5)'; x.lineWidth = 2; x.beginPath();
      for (c = P.blocs; c < cols; c += P.blocs) { x.moveTo(ox + c * s, oy - 2); x.lineTo(ox + c * s, oy + rows * s + 2); }
      for (r = P.blocs; r < rows; r += P.blocs) { x.moveTo(ox - 2, oy + r * s); x.lineTo(ox + cols * s + 2, oy + r * s); }
      x.stroke();
    }
    if (P.zero) {                          // la colonne et la ligne du zéro
      x.strokeStyle = BLEU; x.lineWidth = 3; x.globalAlpha = 0.75;
      arrondi(x, ox + (cols - 1) / 2 * s, oy - 2, s, rows * s + 4, 8); x.stroke(); arrondi(x, ox - 2, oy + (rows - 1) / 2 * s, cols * s + 4, s, 8); x.stroke(); x.globalAlpha = 1;
    }
    if (P.axe) {                           // l'axe de symétrie
      x.lineCap = 'round'; x.setLineDash([s * 0.22, s * 0.2]);
      [['#fffaf0', Math.max(8, s * 0.11)], [ROUGE, Math.max(4.5, s * 0.06)]].forEach(function (trace) {
        x.strokeStyle = trace[0]; x.lineWidth = trace[1]; x.beginPath();
        if (P.axe.indexOf('V') >= 0) { x.moveTo(ox + cols * s / 2, oy - 5); x.lineTo(ox + cols * s / 2, oy + rows * s + 5); }
        if (P.axe.indexOf('H') >= 0) { x.moveTo(ox - 5, oy + rows * s / 2); x.lineTo(ox + cols * s + 5, oy + rows * s / 2); }
        if (P.axe === 'D') { x.moveTo(ox - 3, oy - 3); x.lineTo(ox + cols * s + 3, oy + rows * s + 3); }
        x.stroke();
      });
      x.setLineDash([]); x.lineCap = 'butt';
    }
    if (P.cercle >= 0) {                   // la case dont on demande le nom
      var bat = reduit ? 1 : 0.5 + 0.5 * Math.sin(t / 180);
      c = P.cercle % cols; r = Math.floor(P.cercle / cols);
      x.strokeStyle = '#fffaf0'; x.lineWidth = s * 0.16; arrondi(x, ox + c * s, oy + r * s, s, s, s * 0.2); x.stroke();
      x.strokeStyle = BLEU; x.lineWidth = s * (0.07 + 0.04 * bat); arrondi(x, ox + c * s, oy + r * s, s, s, s * 0.2); x.stroke();
      if (!reduit) encore = true;
    }
    P.clign = P.clign.filter(function (g) { return t - g.t0 < g.duree; });
    P.clign.forEach(function (g) {
      var al = reduit ? 1 : 0.35 + 0.65 * Math.abs(Math.sin((t - g.t0) / 170));
      var gc2 = g.i % cols, gr2 = Math.floor(g.i / cols);
      x.globalAlpha = al; x.strokeStyle = '#fffaf0'; x.lineWidth = s * 0.17; arrondi(x, ox + gc2 * s + 1, oy + gr2 * s + 1, s - 2, s - 2, s * 0.2); x.stroke();
      x.strokeStyle = g.c; x.lineWidth = s * 0.1; arrondi(x, ox + gc2 * s + 1, oy + gr2 * s + 1, s - 2, s - 2, s * 0.2); x.stroke();
      x.globalAlpha = 1; encore = true;
    });
    return encore;
  };

  // poser ou retirer un carreau : commun aux étapes et à l'atelier libre
  function peindre(P, i, premier, trait) {
    if (P.fixes[i]) { if (premier) { son.verrou(); P.clignoter(i, '#9aa3b2', 350); } return false; }
    var k = P.gomme ? '.' : P.couleur;
    if (premier && !P.gomme && P.cases[i] === k && top() - (P.poseA[i] || 0) < 450) return false;   // un double toucher ne reprend pas le carreau qu'il vient de poser
    if (premier) trait.efface = !P.gomme && P.cases[i] === k;     // retoucher un carreau de la même couleur l'enlève
    if (trait.efface) k = '.';
    if (P.cases[i] === k) return false;
    if (!(i in trait.avant)) trait.avant[i] = P.cases[i];
    P.cases[i] = k; trait.touche[i] = 1;
    if (k === '.') son.efface(); else { P.pop[i] = P.poseA[i] = top(); son.pose(); }
    return true;
  }

  // ---------- les écrans ----------
  var voixMur = '', voixFin = 'Bravo ! Tu as rempli tout le mur de l’atelier. Maintenant, touche le bouton vert pour inventer ta mosaïque.', voixBravo = '', aideDite = '';
  var voixAtelier = 'Choisis une couleur, puis pose tes carreaux où tu veux. Pour garder ta mosaïque, touche le grand bouton vert.';
  var ecran = 'accueil', J = { age: '4', liste: [], i: 0, e: null, fini: true }, minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries = minuteries.filter(function (m) { return m !== id; }); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); cacherAide(); $('#bravo').hidden = true; }
  function montrer(nom) {
    ecran = nom; document.body.setAttribute('data-ecran', nom);
    ['accueil', 'mur', 'jeu', 'atelier', 'fin'].forEach(function (n) { $('#' + n).hidden = n !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'jeu' ? 'Revenir au mur de l’atelier' : 'Revenir à l’accueil');
    $('#progres').hidden = nom !== 'jeu';
    $('#redire').hidden = !window.speechSynthesis || !(nom === 'atelier' || ((nom === 'mur' || nom === 'fin') && J.age === '4'));
    document.body.classList.remove('bravo');
    if (nom === 'accueil') heros.lancer(); else heros.arreter();
  }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  // le mur : un cadre par étape, la mosaïque y est accrochée une fois réussie
  function ouvrirMur(age) {
    toutArreter();
    J.age = String(age); J.liste = M.ETAPES[J.age];
    document.body.setAttribute('data-age', J.age); document.body.setAttribute('data-serie', J.age);
    $('#plusFacile').hidden = J.age === '4'; $('#plusDifficile').hidden = J.age === '9' || J.age === '7' && !(finie('7') || nbFaits('9') > 0 || cran() >= 8.8);
    var ul = $('#cadres'), faits = 0, prochain = -1;
    ul.innerHTML = '';
    J.liste.forEach(function (e, i) {
      var fait = !!memo.fait[J.age][e.id], libre = ouvert(J.age, i), li = el('li'), b = el('button', 'cadre' + (fait ? ' fait' : libre ? ' libre' : ' ferme'));
      if (fait) faits++; else if (libre && prochain < 0) { prochain = i; b.className += ' ici'; }
      b.type = 'button'; b.disabled = !libre;
      b.setAttribute('aria-label', (i + 1) + '. ' + e.titre + (fait ? ' (réussie)' : libre ? '' : ' (pas encore ouverte)'));
      b.appendChild(tableauDuMur(J.age + e.id + (fait ? 'f' : libre ? 'l' : 'x'), fait ? function (cv) { vignette(cv, M.imageFinale(e)); } : function (cv) { attente(cv, i + 1, libre); })); b.appendChild(el('span', null, e.titre));
      b.addEventListener('click', function () { son.clic(); lancer(i); });
      li.appendChild(b); ul.appendChild(li);
    });
    ecrire('#murSur', faits + ' sur ' + J.liste.length);
    ecrire('#murTitre', faits === J.liste.length ? 'Tout le mur est rempli !' : 'Le mur de l’atelier');
    montrer('mur');
    voixMur = faits === J.liste.length ? 'Tu as tout réussi ! Touche une mosaïque pour la refaire.' : 'Touche le cadre jaune qui brille.';
    if (J.age === '4') dire(voixMur);
    var ici = ul.querySelector('.ici'); if (ici && ici.scrollIntoView) ici.scrollIntoView({ block: 'nearest' });
  }
  // les petits tableaux du mur sont dessinés une seule fois, quelques-uns par image, pour que le mur s'ouvre sans à-coup
  var murFaits = {}, murFile = [], murRaf = 0;
  function tableauDuMur(cle, dessin) {
    var cv = murFaits[cle];
    if (cv) return cv;
    cv = murFaits[cle] = el('canvas'); cv.width = cv.height = 280;
    murFile.push(function () { dessin(cv); });
    if (!murRaf) murRaf = requestAnimationFrame(function vide() {
      var t0 = top(); murRaf = 0;
      while (murFile.length && top() - t0 < 5) murFile.shift()();
      if (murFile.length) murRaf = requestAnimationFrame(vide);
    });
    return cv;
  }
  function attente(cv, n, libre) {   // un cadre encore vide : la plaque nue et son numéro
    var x = cv.getContext('2d'), W = cv.width, s = 56, o = (W - s * 4) / 2;
    x.clearRect(0, 0, W, W); x.fillStyle = '#efe3cf'; arrondi(x, o - 12, o - 12, s * 4 + 24, s * 4 + 24, 18); x.fill();
    for (var i = 0; i < 16; i++) creux(x, o + (i % 4) * s, o + Math.floor(i / 4) * s, s);
    x.fillStyle = libre ? ENCRE : 'rgba(43,33,64,.35)'; x.font = '800 120px "Baloo 2", system-ui, sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(String(n), W / 2, W / 2 + 9);
  }

  // ---------- une étape ----------
  var plateau = new Plateau($('#plateau'), $('#cadre'));
  var aideT = 0;
  function montrerAide(texte, i) { aideDite = texte; var a = $('#aide'); a.textContent = typo(texte); a.classList.toggle('haut', i != null && Math.floor(i / J.cols) >= J.rows / 2); a.hidden = false; clearTimeout(aideT); aideT = setTimeout(cacherAide, 9000); }
  function cacherAide() { clearTimeout(aideT); $('#aide').hidden = true; }
  function coul(k) { return COUL[k]; }
  function du(k) { return (/^[aeiouh]/.test(COUL[k].nom) ? 'de l’' : 'du ') + COUL[k].nom; }   // du rouge, de l’orange
  function nomDe(i) { return J.repere ? M.nomRepere(i % J.cols, Math.floor(i / J.cols), J.cols, J.rows) : M.nomCase(i % J.cols, Math.floor(i / J.cols)); }

  function consigne(texte, parle) {
    ecrire('#consigne', texte); J.voix = parle || texte;
    if (J.age === '4') dire(J.voix, null, 150);
  }
  function palette(lettres, hote, P, noms) {
    hote.innerHTML = ''; hote.style.setProperty('--n', lettres.length);
    hote.classList.toggle('double', lettres.length > 7);
    lettres.forEach(function (k, n) {
      var b = el('button', 'pot'); b.type = 'button'; b.setAttribute('data-c', k); b.setAttribute('aria-label', COUL[k].nom); b.setAttribute('aria-pressed', n === 0 ? 'true' : 'false');
      b.style.setProperty('--c', COUL[k].hex); b.style.setProperty('--f', nuance(COUL[k].hex, -0.28));
      if (noms) b.appendChild(el('span', null, COUL[k].nom));
      presser(b, function () { choisir(k, hote, P); son.clic(); if (J.age === '4' && ecran === 'jeu') dire(COUL[k].nom); });
      hote.appendChild(b);
    });
    P.couleur = lettres[0]; P.gomme = false;
  }
  function choisir(k, hote, P) {
    P.couleur = k; P.gomme = false;
    Array.prototype.forEach.call(hote.querySelectorAll('.pot'), function (b) { b.setAttribute('aria-pressed', b.getAttribute('data-c') === k ? 'true' : 'false'); });
    $(P === plateau ? '#gomme' : '#gommeLibre').setAttribute('aria-pressed', 'false');
    if (P === toile) { A.pot = A.pot && true; }
  }
  function modele(img, etiquettes) {
    var bloc = el('div', 'modele'), cv = el('canvas');
    cv.width = 420; cv.height = Math.round(420 * Math.min(1.25, (img.length + (etiquettes ? 0.6 : 0)) / (img[0].length + (etiquettes ? 0.6 : 0))));
    vignette(cv, img, { etiquettes: etiquettes });
    bloc.appendChild(cv); $('#contenu').appendChild(bloc);
    J.modele = { cv: cv, img: img, etiquettes: etiquettes };
  }
  function clignoterModele(i) {
    var m = J.modele, n = 0; if (!m) return;
    (function tour() {
      if (J.modele !== m) return;
      vignette(m.cv, m.img, { etiquettes: m.etiquettes, anneau: n % 2 === 0 || reduit ? i : -1 });
      if (++n < 9) plusTard(tour, 300); else vignette(m.cv, m.img, { etiquettes: m.etiquettes });
    })();
  }
  function pastille(k, taille) {    // un petit carreau dans le texte
    var cv = el('canvas', 'pastille'); cv.width = cv.height = taille || 44;
    var x = cv.getContext('2d');
    if (k === '.') { creux(x, 0, 0, cv.width); } else x.drawImage(carreau(k, cv.width, 0), 0, 0);
    return cv;
  }

  // l'étape telle qu'elle sera jouée cette fois : jamais deux fois de suite la même version
  var dernierTirage = {};
  function tirage(e) {
    var t, s, n = 0, cle = J.age + e.id;
    do { t = M.tirer(e); s = JSON.stringify([t.image || t.petit || t.figure, t.cote, t.de, t.dx, t.dy, t.questions]); } while (s === dernierTirage[cle] && ++n < 12);
    dernierTirage[cle] = s;
    return t;
  }
  function lancer(i) {
    toutArreter();
    J.rates = 0; J.i = i; J.e = tirage(J.liste[i]); J.fini = false; J.modele = null; J.coches = null; J.recompte = false; J.attend = false; J.encore = false;
    montrer('jeu');
    var ol = $('#progres'); ol.innerHTML = '';
    J.liste.forEach(function (e, n) { var li = el('li', (memo.fait[J.age][e.id] ? 'fait ' : '') + (n === i ? 'ici' : '')); li.appendChild(el('span', null, String(n + 1))); ol.appendChild(li); });
    ecrire('#numero', 'Étape ' + (i + 1) + ' · ' + J.e.titre);
    preparer();
  }

  function preparer() {
    var e = J.e, t = e.type, img = M.imageFinale(e), cols = img[0].length, rows = img.length, grand = J.age === '4';
    J.cols = cols; J.rows = rows; J.cible = M.aPlat(img);
    var cases = J.cible.map(function () { return '.'; }), fixes = {}, c, r, i;
    var o = { cols: cols, rows: rows, cases: cases, fixes: fixes, etiquettes: !grand, maxi: grand ? 124 : 100, bulle: 66 };
    var contenu = $('#contenu'); contenu.innerHTML = ''; contenu.className = t;
    var peinture = ['copie', 'suite', 'sym', 'codeCases', 'codeLignes', 'agrandir', 'translation'].concat(M.PEINTES9).indexOf(t) >= 0;
    J.repere = t === 'repere' || t === 'codeNeg';
    if (J.repere) { o.zero = true; o.noms = { c: J.cible.slice(0, cols).map(function (z, n) { return M.relatif(M.coord(n, 0, cols, rows).x); }), r: img.map(function (z, n) { return M.relatif(M.coord(0, n, cols, rows).y); }) }; }
    $('#jeu').setAttribute('data-type', t);
    $('#outils').hidden = !(peinture || t === 'dictee');
    $('#gomme').hidden = !peinture; $('#coup').hidden = !(peinture && grand); $('#verifier').hidden = !(peinture && !grand);
    $('#redire').hidden = !(window.speechSynthesis && (grand || t === 'dictee'));
    $('#verifier').classList.remove('pret');
    palette(M.couleursDe(img), $('#palette'), plateau, !grand);

    if (t === 'copie') {
      modele(img, false);
      consigne('Fais la même mosaïque que le modèle.', 'Fais la même mosaïque que le modèle. Touche une couleur, puis touche la bonne case.');
    } else if (t === 'suite') {
      for (i = 0; i < cases.length; i++) if (i % cols < e.donne) { cases[i] = J.cible[i]; fixes[i] = 1; }
      consigne(rows > 1 ? 'Continue chaque motif jusqu’au bout.' : 'Continue le motif jusqu’au bout.', 'Regarde bien les couleurs qui se répètent. Continue le motif jusqu’au bout de chaque ligne.');
      contenu.appendChild(dessinSuite(img, e.donne));
    } else if (t === 'sym') {
      for (i = 0; i < cases.length; i++) { c = i % cols; r = (i - c) / cols; var m = M.miroir(c, r, cols, rows, e.axe, e.cote); if (m.c === c && m.r === r) { cases[i] = J.cible[i]; fixes[i] = 1; } }
      o.axe = e.axe;
      if (grand) consigne('Termine le papillon : les deux ailes sont pareilles.', 'Termine le papillon. De chaque côté du trait rouge, les deux ailes sont pareilles, comme dans un miroir.');
      else consigne(e.axe === 'V' ? 'Complète la figure : le trait rouge est un miroir. Chaque case a son reflet de l’autre côté, à la même distance de l’axe.'
        : e.axe === 'H' ? (e.cote.h ? 'Cette fois l’axe est couché : on te donne le bas. Le haut est son reflet, à la même distance de l’axe.' : 'Cette fois l’axe est couché : le bas est le reflet du haut, comme dans l’eau d’un lac.')
          : 'Deux axes ! On ne te donne qu’un quart : reflète-le de l’autre côté de l’axe debout, puis reflète le tout de l’autre côté de l’axe couché.');
      contenu.appendChild(dessinAxe(e.axe));
    } else if (t === 'codeCases') {
      consigne('Lis le code et colorie chaque case. La lettre donne la colonne, le nombre donne la ligne.');
      J.coches = [];
      M.codeCases(img).forEach(function (g) {
        var p = el('div', 'groupe'), tete = el('p', 'tete'); tete.appendChild(pastille(g.c, 36)); tete.appendChild(el('b', null, coul(g.c).nom.charAt(0).toUpperCase() + coul(g.c).nom.slice(1)));
        p.appendChild(tete);
        var liste = el('p', 'codes');
        g.cases.forEach(function (n) { var s = el('span', 'code', n), q = /^([A-P])(\d+)$/.exec(n), idx = (+q[2] - 1) * cols + q[1].charCodeAt(0) - 65; liste.appendChild(s); J.coches.push({ el: s, cases: [idx] }); });
        p.appendChild(liste); contenu.appendChild(p);
      });
    } else if (t === 'codeLignes') {
      var premiere = J.liste.filter(function (x) { return x.type === t; })[0] === J.liste[J.i];     // l'explication longue la première fois seulement
      consigne(premiere ? 'Chaque ligne se lit de gauche à droite : « 2 vides, 3 rouges » veut dire 2 cases laissées vides, puis 3 cases rouges.' : 'Lis chaque ligne de gauche à droite : le nombre de cases, puis leur couleur.');
      J.coches = [];
      M.codeLignes(img).forEach(function (suites, rr) {
        var p = el('p', 'ligne'), cs = [];
        p.appendChild(el('b', 'num', String(rr + 1)));
        suites.forEach(function (su) { var s = el('span', 'serie'); s.appendChild(el('i', null, String(su.n))); s.appendChild(pastille(su.c, 32)); s.setAttribute('aria-label', M.texteSuite(su)); p.appendChild(s); });
        p.title = M.texteLigne(suites);
        for (var cc = 0; cc < cols; cc++) cs.push(rr * cols + cc);
        contenu.appendChild(p); J.coches.push({ el: p, cases: cs });
      });
    } else if (t === 'agrandir') {
      modele(e.petit, true); o.blocs = 2;
      consigne('Agrandis la figure : deux fois plus large, deux fois plus haute. Chaque case du modèle devient un carré de 2 cases sur 2.');
    } else if (t === 'translation') {
      o.fantome = M.aPlat(M.poser(e.figure, cols, rows, e.de[0], e.de[1]));
      J.glisse = M.texteGlisse(e.dx, e.dy);
      consigne('Fais glisser la figure de ' + J.glisse + '. Elle ne tourne pas et ne change pas : redessine-la à sa nouvelle place.');
      contenu.appendChild(dessinFleche(e.dx, e.dy));
    } else if (t === 'compter' || t === 'chasse' || t === 'repere') {
      for (i = 0; i < cases.length; i++) { cases[i] = J.cible[i]; fixes[i] = 1; }
    } else if (M.PEINTES9.indexOf(t) >= 0) { preparer9(e, t, o, contenu, img, cols, rows);
    } else if (t === 'dictee') {
      consigne(e.morceaux ? 'Écoute ou lis chaque consigne, puis colorie. Attention, certaines demandent tout un morceau de ligne.' : 'Écoute ou lis chaque consigne, puis colorie la bonne case avec la bonne couleur.');
    }

    plateau.regler(o);
    if (peinture) {
      plateau.surCase = function (idx, premier, trait) { cacherAide(); if (peindre(plateau, idx, premier, trait)) cocher(); };
      plateau.surFin = finDeTrait;
      cocher();
    } else if (t === 'compter') lancerCompter();
    else if (t === 'chasse' || t === 'repere') lancerChasse();
    else if (t === 'dictee') lancerDictee();
    requestAnimationFrame(function () { plateau.mesurer(); });
  }

  // ---------- la série difficile : les panneaux ----------
  function etiquette(texte, k) { var p = el('p', 'legende'); if (k) p.appendChild(pastille(k, 32)); p.appendChild(el('span', null, texte)); return p; }
  function preparer9(e, t, o, contenu, img, cols, rows) {
    var i, c, r;
    J.coches = null;
    function rangee(rr, remplir, titre) {
      var p = el('p', 'ligne bits'), cs = []; p.appendChild(el('b', 'num', String(rr + 1))); remplir(p); if (titre) p.setAttribute('aria-label', titre);
      for (var cc = 0; cc < cols; cc++) cs.push(rr * cols + cc);
      contenu.appendChild(p); J.coches.push({ el: p, cases: cs });
    }
    if (t === 'codeNeg') {
      consigne('Colorie les cases du code. Le premier nombre compte vers la droite (ou vers la gauche avec un moins), le second vers le haut (ou vers le bas avec un moins).');
      J.coches = [];
      M.couleursDe(img).forEach(function (k) {
        var p = el('div', 'groupe'), tete = el('p', 'tete'), liste = el('p', 'codes'), n = coul(k).nom; tete.appendChild(pastille(k, 36)); tete.appendChild(el('b', null, n.charAt(0).toUpperCase() + n.slice(1))); p.appendChild(tete);
        J.cible.forEach(function (v, idx) { if (v !== k) return; var s = el('span', 'code', nomDe(idx)); liste.appendChild(s); J.coches.push({ el: s, cases: [idx] }); });
        p.appendChild(liste); contenu.appendChild(p);
      });
    } else if (t === 'binaire') {
      consigne('Un ordinateur ne connaît que 0 et 1. Lis chaque ligne : 1, on colorie la case ; 0, on la laisse vide.');
      J.coches = []; img.forEach(function (l, rr) { rangee(rr, function (p) { l.split('').forEach(function (k) { p.appendChild(el('i', k === '.' ? 'zero' : 'un', k === '.' ? '0' : '1')); }); }); });
    } else if (t === 'nombres') {
      o.noms = { c: M.poids(cols).map(String) };
      consigne('Chaque ligne est cachée dans un nombre. Colorie les colonnes qu’il faut additionner pour le retrouver. Exemple : 10 = 8 + 2.');
      J.coches = []; img.forEach(function (l, rr) { rangee(rr, function (p) { p.appendChild(el('i', 'total', String(M.nombreDe(l)))); }); });
    } else if (t === 'deuxBits') {
      consigne('Ici, il faut deux chiffres pour dire une couleur. Lis chaque ligne par paquets de deux.');
      var leg = el('div', 'legendes'); Object.keys(e.legende).sort(function (a, b) { return e.legende[a] < e.legende[b] ? -1 : 1; }).forEach(function (k) { leg.appendChild(etiquette(e.legende[k], k)); }); contenu.appendChild(leg);
      J.coches = []; img.forEach(function (l, rr) { rangee(rr, function (p) { l.split('').forEach(function (k) { p.appendChild(el('i', 'paire', e.legende[k])); }); }); });
    } else if (t === 'boucles') {
      consigne('Déroule le code de chaque ligne. « 3 × » veut dire : fais 3 fois ce qui est dans le cadre, à la suite.');
      J.coches = [];
      var bouts = function (hote, l) { l.forEach(function (b) {
        if (Array.isArray(b)) { var s = el('span', 'serie'); s.appendChild(el('i', null, String(b[0]))); s.appendChild(pastille(b[1], 32)); hote.appendChild(s); return; }
        hote.appendChild(el('b', 'fois', b.fois + ' ×')); var g = el('span', 'boucle'); bouts(g, b.de); hote.appendChild(g);
      }); };
      e.code.forEach(function (l, rr) { rangee(rr, function (p) { bouts(p, l); }, M.texteBoucle(l)); });
    } else if (t === 'diagonale') {
      o.axe = 'D';
      for (i = 0; i < J.cible.length; i++) { c = i % cols; r = (i - c) / cols; if (e.cote ? r <= c : r >= c) { o.cases[i] = J.cible[i]; o.fixes[i] = 1; } }
      consigne('Le miroir est penché : il suit la diagonale. Complète la figure. Compte les cases depuis le trait : ce qui est à droite passe en dessous.');
      contenu.appendChild(dessinAxe('D'));
    } else if (t === 'rotation' || t === 'compose') {
      modele(e.source, true); contenu.appendChild(dessinTour(e.tour));
      if (t === 'compose') { var ech = el('p', 'echange'); ech.appendChild(pastille(e.echange[0], 40)); ech.appendChild(el('b', null, '⇄')); ech.appendChild(pastille(e.echange[1], 40)); contenu.appendChild(ech); }
      consigne(t === 'rotation' ? 'Fais faire ' + M.TOURS[e.tour] + ' à toute l’image.' : 'Deux ordres à la suite : fais faire ' + M.TOURS[e.tour] + ' à l’image, puis échange le ' + coul(e.echange[0]).nom + ' et le ' + coul(e.echange[1]).nom + '.');
    } else if (t === 'echelle') {
      modele(e.source, true); if (e.facteur > 1) o.blocs = e.facteur;
      consigne(e.facteur > 1 ? 'Agrandis la figure : trois fois plus large et trois fois plus haute.' : 'Réduis la figure de moitié : deux fois moins large et deux fois moins haute. Chaque carré de 2 cases sur 2 devient une seule case.');
    }
  }
  function dessinTour(tour) {
    var d = el('p', 'tour'); d.innerHTML = tour === '2' ? '<svg viewBox="0 0 48 48" aria-hidden="true"><path d="M8 26a16 16 0 0 1 32 0v10M33 29l7 8 6-8"/></svg>' : '<svg viewBox="0 0 48 48" aria-hidden="true"' + (tour === 'G' ? ' style="transform:scaleX(-1)"' : '') + '><path d="M10 38a26 26 0 0 1 26-26M28 5l9 7-8 8"/></svg>';
    d.appendChild(el('span', null, tour === '2' ? 'Demi-tour' : 'Quart de tour à ' + (tour === 'D' ? 'droite' : 'gauche'))); return d;
  }

  // petits dessins du panneau
  // le motif de chaque ligne, une seule fois, suivi d'une flèche « et ça recommence »
  function dessinSuite(img) {
    var d = el('div', 'rappel motifs');
    img.forEach(function (ligne) {
      var p = el('p', 'motif'), n = M.periode(ligne);
      ligne.slice(0, n).split('').forEach(function (k) { p.appendChild(pastille(k, 72)); });
      p.appendChild(el('span', 'fleche', '→'));
      d.appendChild(p);
    });
    return d;
  }
  // un petit quadrillage d'exemple : chaque carreau et son reflet, à la même distance de l'axe
  function dessinAxe(axe) {
    var d = el('div', 'rappel axe'), cv = el('canvas'), s = 40, n = 6, o = 12; cv.width = cv.height = n * s + 2 * o;
    var x = cv.getContext('2d'), paires = axe === 'D' ? [[1, 4, 'B'], [0, 2, 'O'], [3, 5, 'V']] : axe === 'VH' ? [[1, 1, 'B'], [2, 0, 'O']] : [[2, 1, 'B'], [0, 3, 'O'], [1, 4, 'V']], i;
    x.fillStyle = '#efe3cf'; arrondi(x, 0, 0, cv.width, cv.height, 14); x.fill();
    for (i = 0; i < n * n; i++) creux(x, o + (i % n) * s, o + Math.floor(i / n) * s, s);
    paires.forEach(function (p) {
      if (axe === 'D') { [[p[0], p[1]], [p[1], p[0]]].forEach(function (q) { x.drawImage(carreau(p[2], s, variante(q[0], q[1])), o + q[0] * s, o + q[1] * s); }); return; }
      var cs = axe === 'H' ? [p[1]] : [p[0], n - 1 - p[0]], rs = axe === 'V' ? [p[1]] : axe === 'H' ? [p[0], n - 1 - p[0]] : [p[1], n - 1 - p[1]];
      cs.forEach(function (c) { rs.forEach(function (r) { x.drawImage(carreau(p[2], s, variante(c, r)), o + c * s, o + r * s); }); });
    });
    x.setLineDash([9, 8]); x.lineCap = 'round';
    [['#fffaf0', 8], [ROUGE, 4.5]].forEach(function (t) {
      x.strokeStyle = t[0]; x.lineWidth = t[1]; x.beginPath();
      if (axe === 'D') { x.moveTo(6, 6); x.lineTo(cv.width - 6, cv.height - 6); }
      if (axe.indexOf('V') >= 0) { x.moveTo(cv.width / 2, 4); x.lineTo(cv.width / 2, cv.height - 4); }
      if (axe.indexOf('H') >= 0) { x.moveTo(4, cv.height / 2); x.lineTo(cv.width - 4, cv.height / 2); }
      x.stroke();
    });
    d.appendChild(cv); return d;
  }
  function dessinFleche(dx, dy) {
    var d = el('div', 'rappel glisse');
    if (dx) { var a = el('span', 'pas'); a.appendChild(el('b', null, String(Math.abs(dx)))); a.appendChild(el('i', null, dx > 0 ? '→' : '←')); d.appendChild(a); }
    if (dy) { var b = el('span', 'pas'); b.appendChild(el('b', null, String(Math.abs(dy)))); b.appendChild(el('i', null, dy > 0 ? '↓' : '↑')); d.appendChild(b); }
    return d;
  }

  function juste() { for (var i = 0; i < J.cible.length; i++) if (plateau.cases[i] !== J.cible[i]) return false; return true; }
  function fautes() { var f = []; for (var i = 0; i < J.cible.length; i++) if (plateau.cases[i] !== J.cible[i]) f.push(i); return f; }
  // les codes déjà bien coloriés se cochent dans le panneau
  function cocher() {
    if (!J.coches) return;
    J.coches.forEach(function (k) {
      var bon = k.cases.every(function (i) { return plateau.cases[i] === J.cible[i]; }), commence = k.cases.length === 1 || k.cases.some(function (i) { return plateau.cases[i] !== '.'; });
      k.el.classList.toggle('ok', bon && commence);
    });
  }
  function finDeTrait(trait) {
    if (J.fini) return;
    if (juste()) { if (J.age === '4') reussir(); else $('#verifier').classList.add('pret'); return; }
    $('#verifier').classList.remove('pret');
    if (J.age !== '4') return;
    // à 4 ans, on n'attend pas : un carreau mal posé est expliqué tout de suite
    var faux = Object.keys(trait.touche).map(Number).filter(function (i) { return plateau.cases[i] !== '.' && plateau.cases[i] !== J.cible[i]; });
    if (faux.length) plusTard(function () { if (!J.fini && plateau.cases[faux[0]] !== J.cible[faux[0]]) aider(faux[0], 0); }, 260);
  }

  // pourquoi cette case n'est pas la bonne : le texte, et la case témoin à montrer
  function expliquer(i) {
    var e = J.e, t = e.type, veut = J.cible[i], a = plateau.cases[i], cols = J.cols, c = i % cols, r = (i - c) / cols, nom = nomDe(i), m, temoin = -1, texte;
    if (J.age === '4') {
      if (t === 'sym') { m = M.miroir(c, r, cols, J.rows, e.axe, e.cote); temoin = m.r * cols + m.c; }
      if (veut === '.') texte = t === 'sym' ? 'Regarde de l’autre côté du trait : la case en face est vide. Celle-ci reste vide aussi. Touche la gomme, puis cette case.' : 'Sur le modèle, cette case est vide. Touche la gomme, puis cette case.';
      else if (t === 'copie') texte = 'Regarde le modèle : cette case est ' + coul(veut).fem + '.';
      else if (t === 'suite') {
        var ligne = J.cible.slice(r * cols, r * cols + cols).join(''), p = M.periode(ligne), noms = ligne.slice(0, p).split('').map(function (k) { return coul(k).nom; });
        texte = 'Regarde le début de la ligne : ' + noms.join(', ') + ', et ça recommence. Ici, c’est ' + coul(veut).nom + '.';
        temoin = r * cols + (c % p);
      } else texte = 'Regarde de l’autre côté du trait : la case en face est ' + coul(veut).fem + '. Les deux côtés sont pareils.';
      return { texte: texte, temoin: temoin };
    }
    if (M.PEINTES9.indexOf(t) >= 0) return expliquer9(e, t, i, c, r, nom, veut);
    if (t === 'sym') {
      m = M.miroir(c, r, cols, J.rows, e.axe, e.cote); temoin = m.r * cols + m.c;
      var ref = M.nomCase(m.c, m.r), ou = e.axe === 'VH' ? 'à travers les axes' : 'de l’autre côté de l’axe, à la même distance';
      texte = veut === '.' ? nom + ' doit rester vide : son reflet ' + ref + ', ' + ou + ', est vide.' : nom + ' est le reflet de ' + ref + ', ' + ou + ' : elle doit être ' + coul(veut).fem + '.';
    } else if (t === 'codeCases') {
      texte = veut === '.' ? nom + ' n’est pas dans le code : elle reste vide.' : 'Le code dit : ' + nom + ' en ' + coul(veut).nom + '. Colonne ' + LET.charAt(c) + ', ligne ' + (r + 1) + '.';
      if (veut !== '.' && a !== '.') texte = 'Le code dit : ' + nom + ' en ' + coul(veut).nom + ', pas en ' + coul(a).nom + '.';
    } else if (t === 'codeLignes') {
      var suites = M.codeLignes(M.imageFinale(e))[r];
      texte = 'Ligne ' + (r + 1) + ' : ' + M.texteLigne(suites) + '. En comptant depuis la gauche, ' + nom + (veut === '.' ? ' reste vide.' : ' est ' + coul(veut).fem + '.');
    } else if (t === 'agrandir') {
      var pc = c >> 1, pr = r >> 1, src = M.nomCase(pc, pr);
      texte = veut === '.' ? nom + ' vient de la case ' + src + ' du modèle, qui est vide : elle reste vide.'
        : nom + ' vient de la case ' + src + ' du modèle, qui est ' + coul(veut).fem + '. ' + src + ' devient le carré ' + M.nomCase(pc * 2, pr * 2) + ', ' + M.nomCase(pc * 2 + 1, pr * 2) + ', ' + M.nomCase(pc * 2, pr * 2 + 1) + ', ' + M.nomCase(pc * 2 + 1, pr * 2 + 1) + '.';
      J.anneauModele = pr * (cols / 2) + pc;
    } else if (t === 'translation') {
      var sc = c - e.dx, sr = r - e.dy;
      if (veut === '.') texte = nom + ' reste vide : aucune case de la figure n’arrive ici quand on glisse de ' + J.glisse + '.';
      else { temoin = sr * cols + sc; texte = 'La case ' + M.nomCase(sc, sr) + ' de la figure est ' + coul(veut).fem + '. En glissant de ' + J.glisse + ', elle arrive en ' + nom + '.'; }
    } else texte = veut === '.' ? nom + ' reste vide.' : nom + ' doit être ' + coul(veut).fem + '.';
    return { texte: texte, temoin: temoin };
  }
  function expliquer9(e, t, i, c, r, nom, veut) {
    var etat = veut === '.' ? 'reste vide' : 'doit être ' + coul(veut).fem, cols = J.cols, l = J.cible.slice(r * cols, r * cols + cols).join(''), p, o;
    if (t === 'codeNeg') {
      p = M.coord(c, r, cols, J.rows);
      return { texte: veut === '.' ? nom + ' n’est pas dans le code : elle reste vide.' : nom + ' ' + etat + ' : depuis zéro, ' + [p.x ? Math.abs(p.x) + ' à ' + (p.x < 0 ? 'gauche' : 'droite') : 'on reste dans la colonne 0', p.y ? Math.abs(p.y) + ' vers le ' + (p.y < 0 ? 'bas' : 'haut') : 'on reste sur la ligne 0'].join(', puis ') + '.', temoin: -1 };
    }
    if (t === 'binaire') return { texte: 'Ligne ' + (r + 1) + ' : le chiffre numéro ' + (c + 1) + ' est un ' + (veut === '.' ? '0' : '1') + '. ' + nom + ' ' + etat + '.', temoin: -1 };
    if (t === 'nombres') { var n = M.nombreDe(l); return { texte: 'Ligne ' + (r + 1) + ' : ' + n + ' = ' + M.somme(n) + '. La colonne ' + M.poids(cols)[c] + (veut === '.' ? ' ne sert pas.' : ' sert : on la colorie.'), temoin: -1 }; }
    if (t === 'deuxBits') return { texte: 'Ligne ' + (r + 1) + ' : le paquet numéro ' + (c + 1) + ' est ' + e.legende[veut] + ', le code du ' + coul(veut).nom + '. ' + nom + ' ' + etat + '.', temoin: -1 };
    if (t === 'boucles') return { texte: 'Ligne ' + (r + 1) + ' : ' + M.texteBoucle(e.code[r]) + '. En déroulant depuis la gauche, ' + nom + ' ' + etat + '.', temoin: -1 };
    if (t === 'diagonale') return { texte: nom + ' est le reflet de ' + M.nomCase(r, c) + ' : la colonne et la ligne s’échangent. Elle ' + etat + '.', temoin: c * cols + r };
    if (t === 'echelle') {
      if (e.facteur > 1) { p = Math.floor(c / e.facteur); o = Math.floor(r / e.facteur); return { texte: nom + ' vient de la case ' + M.nomCase(p, o) + ' du modèle, qui devient un carré de 3 cases sur 3. Elle ' + etat + '.', temoin: -1, modele: o * e.source[0].length + p }; }
      return { texte: nom + ' remplace le carré ' + M.nomCase(2 * c, 2 * r) + ', ' + M.nomCase(2 * c + 1, 2 * r) + ', ' + M.nomCase(2 * c, 2 * r + 1) + ', ' + M.nomCase(2 * c + 1, 2 * r + 1) + ' du modèle. Elle ' + etat + '.', temoin: -1, modele: 2 * r * e.source[0].length + 2 * c };
    }
    o = M.origine(c, r, cols, e.tour); var k = e.source[o.r].charAt(o.c);
    return { texte: 'Après ' + M.TOURS[e.tour] + ', la case ' + M.nomCase(o.c, o.r) + ' du modèle arrive en ' + nom + '.' + (k !== veut ? ' Elle était ' + coul(k).fem + ' : après l’échange, elle ' + etat + '.' : ' Elle ' + etat + '.'), temoin: -1, modele: o.r * cols + o.c };
  }
  function aider(i, autres, manque) {
    var ex = expliquer(i), texte = ex.texte;
    if (autres > 0) texte += ' Encore ' + autres + (autres > 1 ? ' autres cases' : ' autre case') + ' à corriger ensuite.';
    if (manque > 0) texte = 'Pas encore fini : il manque ' + manque + (manque > 1 ? ' cases' : ' case') + '. Par exemple : ' + (/^[A-P]\d|^\(/.test(texte) ? texte : texte.charAt(0).toLowerCase() + texte.slice(1));   // « A5 » garde sa majuscule
    plateau.dernier = i;
    plateau.clignoter(i, ROUGE, 3200);
    if (ex.temoin >= 0) plateau.clignoter(ex.temoin, BLEU, 3200);
    if (J.e.type === 'copie') clignoterModele(i);
    if (J.e.type === 'agrandir') clignoterModele(J.anneauModele);
    if (ex.modele != null) clignoterModele(ex.modele);
    if (manque > 0) son.clic(); else son.oups();
    montrerAide(texte, i);
    if (J.age === '4') dire(texte, null, 420);
  }

  // --- compter (4 ans) ---
  // On compte en touchant chaque case (une seule fois), puis on touche le nombre sur le pavé de 1 à 9.
  // Un mauvais nombre : on recompte ensemble, puis on recommence avec d'autres cases (pas de réussite au hasard).
  function lancerCompter() {
    var e = J.e, k = e.couleur, bon = J.cible.filter(function (v) { return v === k; }).length, contenu = $('#contenu');
    J.n = 0; J.recompte = false;
    consigne('Combien de cases ' + coul(k).plur + ' ?', J.encore ? 'À toi maintenant ! Touche chaque case ' + coul(k).nom + ' pour la compter, puis touche le bon nombre.'
      : 'Combien y a-t-il de cases ' + coul(k).plur + ' ? Touche-les une par une pour les compter, puis touche le bon nombre.');
    var q = el('div', 'question'); q.appendChild(pastille(k, 96)); q.appendChild(el('b', null, '?')); contenu.appendChild(q);
    var choix = el('div', 'choix pave');
    [1, 2, 3, 4, 5, 6, 7, 8, 9].forEach(function (v) {
      var b = el('button', 'nombre', String(v)); b.type = 'button';
      b.addEventListener('click', function () {
        if (J.fini || J.recompte) return;
        if (J.n < bon) {                      // pas encore tout compté : on montre une case oubliée
          var t = J.n ? 'Il reste des cases ' + coul(k).plur + ' à compter. Touche-les toutes, une par une.' : 'Compte d’abord : touche chaque case ' + coul(k).nom + ', une par une.';
          for (var i = 0; i < J.cible.length; i++) if (J.cible[i] === k && !plateau.marques[i]) { plateau.clignoter(i, '#3fae5a', 2400); break; }
          son.clic(); montrerAide(t); dire(t); return;
        }
        if (v === bon) { son.bien(); reussir(); return; }
        b.disabled = true; son.oups(); recompter(bon, k);
      });
      choix.appendChild(b);
    });
    contenu.appendChild(choix);
    plateau.surCase = function (i, premier) {
      if (!premier || J.fini || J.recompte) return;
      if (J.cible[i] !== k) {
        var t = J.cible[i] === '.' ? 'Cette case est vide. On compte les cases ' + coul(k).plur + '.' : 'Cette case est ' + coul(J.cible[i]).fem + '. On compte les cases ' + coul(k).plur + '.';
        plateau.clignoter(i, '#9aa3b2', 1200); montrerAide(t, i); dire(t); return;
      }
      if (plateau.marques[i]) { var d = 'Celle-ci est déjà comptée : c’est le numéro ' + plateau.marques[i] + '.'; montrerAide(d, i); dire(d); return; }
      cacherAide(); J.n++; plateau.marques[i] = J.n; plateau.pop[i] = top(); son.compte(J.n); dire(String(J.n), null, 120);
    };
    plateau.surFin = null;
  }
  // on recompte ensemble : les cases s'allument une à une ; puis d'autres cases, à l'enfant de compter
  function recompter(bon, k) {
    var cases = [];
    J.cible.forEach(function (v, i) { if (v === k) cases.push(i); });
    J.recompte = true; plateau.marques = {}; J.n = 0;
    montrerAide('Pas tout à fait. Comptons ensemble !');
    // chaque nombre se dit quand sa case s'allume : la voix et l'image vont du même pas
    function allumer(n) {
      if (J.fini || ecran !== 'jeu') return;
      if (n < bon) { plateau.marques[cases[n]] = n + 1; plateau.pop[cases[n]] = top(); plateau.animer(); dire(String(n + 1), function () { allumer(n + 1); }); return; }
      var texte = 'Il y a ' + bon + ' cases ' + coul(k).plur + '. On recommence avec d’autres cases.';
      montrerAide(texte);
      dire(texte, function () {
        plusTard(function () {
          if (J.fini || ecran !== 'jeu') return;
          J.e = tirage(J.liste[J.i]); J.encore = true; preparer();
          montrerAide('À toi de compter !'); aideDite = J.voix;
        }, memo.son ? 300 : 1800);
      });
    }
    dire('Pas tout à fait. Comptons ensemble !', function () { allumer(0); }, 420);
  }

  // --- le nom des cases (7 ans) ---
  // Il faut six réponses justes du premier coup : une question ratée est expliquée, terminée avec l'aide, puis remplacée par une autre.
  function lancerChasse() {
    J.q = 0; J.bonnes = 0; J.questions = J.e.questions.slice(); J.but = J.questions.length;
    plateau.surFin = null;
    question();
  }
  function question() {
    var q = J.questions[J.q], m = J.repere ? [q.c, M.relatif(M.coord(q.col, q.lig, J.cols, J.rows).x), M.relatif(M.coord(q.col, q.lig, J.cols, J.rows).y)] : /^([A-P])(\d+)$/.exec(q.c), c = J.repere ? q.col : m[1].charCodeAt(0) - 65, r = J.repere ? q.lig : +m[2] - 1, idx = r * J.cols + c, contenu = $('#contenu'), rate = false;
    contenu.innerHTML = ''; plateau.guide = null; plateau.cercle = -1; plateau.dernier = -1; cacherAide();
    var compteur = el('p', 'points');
    function points() {
      compteur.innerHTML = ''; compteur.setAttribute('aria-label', 'Réussies du premier coup : ' + J.bonnes + ' sur ' + J.but);
      for (var n = 0; n < J.but; n++) compteur.appendChild(el('i', n < J.bonnes ? 'fait' : ''));
    }
    points(); contenu.appendChild(compteur);
    function rater() { if (!rate) { rate = true; note.hidden = false; } }
    function gagne() {
      J.attend = true; son.bien(); plateau.cercle = -1; plateau.guide = { cols: [c], r: r }; plateau.pop[idx] = top(); plateau.animer(); cacherAide();
      if (rate) J.questions.push((J.repere ? M.questionRepere : M.questionChasse)(q.t, J.cols, J.rows, J.questions.map(function (x) { return x.c; }), Math.random)); else { J.bonnes++; points(); }
      plusTard(function () { J.attend = false; J.q++; if (J.bonnes < J.but) question(); else { plateau.guide = null; reussir(); } }, 1100);
    }
    var note = el('p', 'note', 'Pas du premier coup : une autre question viendra à la place.'); note.hidden = true;
    if (q.t === 'touche') {
      consigne(J.repere ? 'Touche la case demandée. Le premier nombre donne la colonne, le second donne la ligne. Attention aux signes moins !' : 'Touche la case demandée. La lettre donne la colonne, le nombre donne la ligne.');
      var carte = el('div', 'carte'); carte.appendChild(el('small', null, 'Touche la case')); carte.appendChild(el('b', null, q.c)); contenu.appendChild(carte);
      plateau.surCase = function (i, premier) {
        if (!premier || J.attend || J.fini) return;
        if (i === idx) { gagne(); return; }
        rater(); plateau.guide = { cols: [c], r: r }; plateau.clignoter(i, ROUGE, 2200); son.oups();
        montrerAide('Tu as touché ' + nomDe(i) + '. Pour ' + q.c + ' : pose ton doigt sur ' + (J.repere ? 'le nombre ' : 'la lettre ') + m[1] + (J.repere ? ' en haut' : '') + ', puis descends jusqu’à la ligne ' + m[2] + '.', Math.min(i, idx) < J.cols * J.rows / 2 && Math.max(i, idx) >= J.cols * J.rows / 2 ? null : i);
      };
    } else {
      consigne(J.repere ? 'Quel est le nom de la case entourée ? On dit d’abord le nombre de sa colonne, puis celui de sa ligne.' : 'Quel est le nom de la case entourée ? On dit d’abord la lettre de sa colonne, puis le nombre de sa ligne.');
      plateau.cercle = idx; plateau.surCase = function () { /* rien à toucher sur le plateau */ };
      var choix = el('div', 'choix noms');
      (J.repere ? M.choixRepere : M.choixNom)(c, r, J.cols, J.rows).forEach(function (n) {
        var b = el('button', 'nombre', n); b.type = 'button';
        b.addEventListener('click', function () {
          if (J.attend || J.fini) return;
          if (n === q.c) { gagne(); return; }
          rater(); b.disabled = true; son.oups(); plateau.guide = { cols: [c], r: r }; plateau.animer();
          montrerAide(n + ' ? Remonte la colonne de la case : c’est ' + (J.repere ? 'le nombre ' : 'la lettre ') + m[1] + '. Suis sa ligne vers la gauche : c’est le nombre ' + m[2] + '. ' + (J.repere ? 'La colonne' : 'La lettre') + ' se dit en premier.', idx);
        });
        choix.appendChild(b);
      });
      contenu.appendChild(choix);
    }
    contenu.appendChild(note);
    plateau.animer();
  }

  // --- la dictée (7 ans) ---
  function lancerDictee() {
    J.items = M.dictee(M.imageFinale(J.e), !!J.e.morceaux); J.k = 0;
    plateau.surCase = function (i, premier, trait) { cacherAide(); peindre(plateau, i, premier, trait); };
    plateau.surFin = function (trait) {
      if (J.fini) return;
      var it = J.items[J.k], touches = Object.keys(trait.touche).map(Number);
      var dehors = touches.filter(function (i) { return it.cases.indexOf(i) < 0 && plateau.cases[i] !== '.'; });
      var mauvaise = touches.filter(function (i) { return it.cases.indexOf(i) >= 0 && plateau.cases[i] !== '.' && plateau.cases[i] !== it.c; });
      var premiere = it.cases[0], cs = it.cases.map(function (i) { return i % J.cols; }), ligne = Math.floor(premiere / J.cols);
      if (dehors.length || mauvaise.length) {
        var texte;
        if (dehors.length) {
          texte = 'Tu as colorié ' + nomDe(dehors[0]) + '. La consigne dit : ' + it.texte + '. ' + (it.cases.length > 1 ? 'Suis la ligne ' + (ligne + 1) + ', de la colonne ' + LET.charAt(cs[0]) + ' à la colonne ' + LET.charAt(cs[cs.length - 1]) + '.' : 'Cherche la colonne ' + LET.charAt(cs[0]) + ', puis la ligne ' + (ligne + 1) + '.');
          plateau.guide = { cols: cs, r: ligne };
        } else texte = 'C’est la bonne case, mais la consigne demande ' + du(it.c) + ', pas ' + du(plateau.cases[mauvaise[0]]) + '.';
        dehors.concat(mauvaise).forEach(function (i) { plateau.clignoter(i, ROUGE, 1800); });
        plusTard(function () { dehors.concat(mauvaise).forEach(function (i) { if (!plateau.fixes[i]) plateau.cases[i] = '.'; }); plateau.animer(); }, 900);
        son.oups(); montrerAide(texte, dehors.length ? dehors[0] : mauvaise[0]);
        return;
      }
      if (it.cases.every(function (i) { return plateau.cases[i] === it.c; })) {
        it.cases.forEach(function (i) { plateau.fixes[i] = 1; });
        plateau.guide = null; son.bien(); J.k++;
        if (J.k < J.items.length) annoncer(); else reussir();
      }
    };
    annoncer();
  }
  function annoncer() {
    var it = J.items[J.k], contenu = $('#contenu');
    contenu.innerHTML = '';
    contenu.appendChild(el('p', 'compteur', 'Consigne ' + (J.k + 1) + ' sur ' + J.items.length));
    var carte = el('div', 'carte dictee'); carte.appendChild(pastille(it.c, 72)); carte.appendChild(el('b', null, it.texte)); contenu.appendChild(carte);
    J.voix = it.voix; dire(it.voix, null, J.k ? 350 : 0);
  }

  // --- la réussite ---
  var MOTS = ['Bravo !', 'Magnifique !', 'Quel talent !', 'Superbe !', 'Chapeau !', 'Très beau !'];
  function reussir() {
    if (J.fini) return;
    J.fini = true; plateau.actif = false; cacherAide();
    var e = J.e, adresse = '';
    if (!memo.fait[J.age][e.id]) { try { if (joueur()) JR.resultat(J.rates <= 3); } catch (err) { /* sans joueur */ } }     // avant noter() : la sauvegarde ferait compter la réussite deux fois
    memo.fait[J.age][e.id] = 1; noter();
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(J.age === '4' ? '4' : '7', 'pixel-' + J.age + '-' + e.id) || ''; } catch (err) { adresse = ''; }   // une seule fois par étape
    Array.prototype.forEach.call($('#progres').children, function (li, n) { if (n === J.i) li.className = 'fait ici pop'; });
    plateau.vague(); son.bravo(); feter();
    plusTard(function () {
      var mot = MOTS[(J.i * 5 + (J.age === '4' ? 0 : 2)) % MOTS.length];
      vignette($('#bravoImage'), M.imageFinale(e));
      ecrire('#bravoMot', mot); ecrire('#bravoTexte', e.fin);
      var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
      $('#suivant').setAttribute('aria-label', J.i + 1 < J.liste.length ? 'Étape suivante' : 'Voir tout le mur');
      $('#bravo').hidden = false;
      voixBravo = mot + ' ' + e.fin + (adresse ? ' Tu as gagné un paquet de cartes : touche le bouton jaune pour l’ouvrir, ou le bouton vert pour continuer.' : ' Touche le bouton vert pour continuer.');
      document.body.classList.add('bravo');
      if (J.age === '4') dire(voixBravo);
      try { $('#suivant').focus({ preventScroll: true }); } catch (err) { /* rien */ }
    }, reduit ? 350 : 1250);
  }
  function suivant() {
    $('#bravo').hidden = true; taire();
    if (J.i + 1 < J.liste.length) { lancer(J.i + 1); return; }
    var tout = J.liste.every(function (e) { return memo.fait[J.age][e.id]; });
    if (!tout) { ouvrirMur(J.age); return; }
    var ul = $('#finMur'); ul.innerHTML = '';
    J.liste.forEach(function (e) { var li = el('li'), cv = el('canvas'); cv.width = cv.height = 120; vignette(cv, M.imageFinale(e)); li.appendChild(cv); ul.appendChild(li); });
    ecrire('#finTexte', J.age === '4' ? 'Tu as posé tous les carreaux des 12 mosaïques. À toi d’inventer la tienne !' : J.age === '9' ? 'Négatifs, binaire, rotations, boucles : tu parles la langue des images. À toi d’inventer !' : 'Codes, miroirs, agrandissements, glissements : tu sais tout faire sur un quadrillage. À toi d’inventer !');
    montrer('fin'); son.bravo(); feter();
    if (J.age === '4') dire(voixFin, null, 800);
  }

  // ---------- l'atelier libre ----------
  var toile = new Plateau($('#toile'), $('#cadreLibre'));
  var A = { t: 12, cases: [], histo: [], miroir: false, pot: false }, motT = 0, attenteBtn = null;
  function mot(texte) { var m = $('#mot'); m.textContent = typo(texte); m.hidden = false; dire(texte, null, 150); clearTimeout(motT); motT = setTimeout(function () { m.hidden = true; }, 4500); }
  // deux touches pour ce qui efface : la première prévient
  function deuxFois(btn, message, action) {
    if (attenteBtn === btn) { attenteBtn = null; btn.classList.remove('attend'); action(); return; }
    if (attenteBtn) attenteBtn.classList.remove('attend');
    attenteBtn = btn; btn.classList.add('attend'); mot(message);
    setTimeout(function () { if (attenteBtn === btn) { attenteBtn = null; btn.classList.remove('attend'); } }, 4500);
  }
  function videLibre() { return A.cases.every(function (k) { return k === '.'; }); }
  function reglerToile(cases) {
    A.cases = cases || new Array(A.t * A.t).fill('.'); A.histo = [];
    var couleur = toile.couleur, gomme = toile.gomme;
    toile.regler({ cols: A.t, rows: A.t, cases: A.cases, etiquettes: false, axe: A.miroir ? 'V' : '', maxi: 64 });
    toile.couleur = couleur; toile.gomme = gomme;
    Array.prototype.forEach.call($('#tailles').children, function (b) { b.setAttribute('aria-pressed', +b.getAttribute('data-t') === A.t ? 'true' : 'false'); });
  }
  function ouvrirAtelier(oeuvre) {
    toutArreter();
    montrer('atelier');
    if (oeuvre) { A.t = oeuvre.t; reglerToile(oeuvre.g.split('')); }
    else if (A.cases.length !== A.t * A.t) reglerToile(null);
    requestAnimationFrame(function () { toile.mesurer(); });
    dire(voixAtelier, null, 150);
  }
  function remplir(i, k) {                 // le pot : toute la zone de même couleur qui touche la case
    var de = A.cases[i], pile = [i], vu = {};
    if (de === k) return;
    while (pile.length) {
      var p = pile.pop(); if (vu[p] || A.cases[p] !== de) continue;
      vu[p] = 1; A.cases[p] = k; if (k !== '.') toile.pop[p] = top();
      var c = p % A.t;
      if (c > 0) pile.push(p - 1); if (c < A.t - 1) pile.push(p + 1); if (p >= A.t) pile.push(p - A.t); if (p < A.t * (A.t - 1)) pile.push(p + A.t);
    }
  }
  toile.surCase = function (i, premier, trait) {
    if (premier) { A.histo.push(A.cases.slice()); if (A.histo.length > 40) A.histo.shift(); }
    if (A.pot) { if (premier) { remplir(i, toile.gomme ? '.' : toile.couleur); son.pose(); } return; }
    if (peindre(toile, i, premier, trait) && A.miroir) {
      var c = i % A.t, mi = i - c + (A.t - 1 - c);
      A.cases[mi] = A.cases[i]; if (A.cases[mi] !== '.') toile.pop[mi] = top();
    }
  };
  toile.surFin = function (trait) { if (!A.pot && !Object.keys(trait.touche).length) A.histo.pop(); };

  function voixGalerie() { return memo.galerie.length ? 'Voici ta galerie. Touche une mosaïque pour la reprendre, ou le bouton vert pour revenir.' : 'Pas encore de mosaïque gardée. Touche le bouton vert pour revenir, puis crée ta mosaïque.'; }
  function ouvrirGalerie() {
    var ul = $('#oeuvres'); ul.innerHTML = '';
    $('#galerieVide').hidden = memo.galerie.length > 0;
    memo.galerie.forEach(function (o, n) {
      var li = el('li'), cv = el('canvas'); cv.width = cv.height = 200; vignette(cv, o.g, { cols: o.t });
      var ouvrir = el('button', 'ouvrir'); ouvrir.type = 'button'; ouvrir.setAttribute('aria-label', 'Reprendre la mosaïque ' + (n + 1)); ouvrir.appendChild(cv);
      ouvrir.addEventListener('click', function () { $('#galerie').hidden = true; son.clic(); ouvrirAtelier(o); });
      var jeter = el('button', 'jeter', 'Supprimer'); jeter.type = 'button';
      jeter.addEventListener('click', function () {
        if (jeter.classList.contains('attend')) { memo.galerie.splice(memo.galerie.indexOf(o), 1); noter(); ouvrirGalerie(); return; }
        jeter.classList.add('attend'); jeter.textContent = typo('Vraiment ?'); dire('Tu veux vraiment supprimer cette mosaïque ? Touche encore pour la supprimer.');
        setTimeout(function () { jeter.classList.remove('attend'); jeter.textContent = 'Supprimer'; }, 3500);
      });
      li.appendChild(ouvrir); li.appendChild(jeter); ul.appendChild(li);
    });
    $('#galerie').hidden = false;
    dire(voixGalerie(), null, 150);
    try { $('#fermer').focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }

  // ---------- la fête : une pluie de petits carreaux ----------
  var fete = { cv: $('#fete'), p: [], raf: 0 };
  function feter() {
    if (reduit) return;
    var cv = fete.cv, W = cv.width = window.innerWidth, H = cv.height = window.innerHeight, lettres = Object.keys(COUL), t0 = top();
    fete.p = [];
    for (var i = 0; i < 70; i++) fete.p.push({ x: Math.random() * W, y: -20 - Math.random() * H * 0.5, vx: (Math.random() - 0.5) * 2.4, vy: 3 + Math.random() * 4.5, s: 12 + Math.random() * 14, a: Math.random() * 6, va: (Math.random() - 0.5) * 0.25, k: lettres[i % lettres.length] });
    cv.style.display = 'block';
    cancelAnimationFrame(fete.raf);
    (function pas() {
      var x = cv.getContext('2d'), t = top() - t0;
      x.clearRect(0, 0, W, H);
      fete.p.forEach(function (p) {
        p.x += p.vx; p.y += p.vy; p.a += p.va;
        x.save(); x.translate(p.x, p.y); x.rotate(p.a); x.globalAlpha = Math.max(0, Math.min(1, (2600 - t) / 600));
        x.drawImage(carreau(p.k, 24, 0), -p.s / 2, -p.s / 2, p.s, p.s); x.restore();
      });
      if (t < 2600) fete.raf = requestAnimationFrame(pas); else { x.clearRect(0, 0, W, H); cv.style.display = 'none'; }
    })();
  }

  // ---------- l'accueil : le chevalet où les mosaïques se posent toutes seules ----------
  var heros = (function () {
    var cv = $('#heros'), images = ['fuseeG', 'matou', 'rosace', 'village', 'papillon2', 'champignon', 'voilier'], n = 0, pose = 0, ordre = [], minuterie = 0, pause = 0;
    function melange(total) { var o = [], i, j, t, g = 7 + n * 13; for (i = 0; i < total; i++) o.push(i); for (i = total - 1; i > 0; i--) { g = (g * 1103515245 + 12345) & 0x7fffffff; j = g % (i + 1); t = o[i]; o[i] = o[j]; o[j] = t; } return o; }
    function image() { return M.IMAGES[images[n % images.length]]; }
    function pas() {
      var img = image(), total = img.length * img[0].length;
      if (pause > 0) { if (--pause === 0) { n++; pose = 0; ordre = melange(image().length * image()[0].length); } return; }
      pose = Math.min(total, pose + Math.ceil(total / 60));
      vignette(cv, img, { ordre: ordre, combien: pose });
      if (pose >= total) pause = 55;
    }
    return {
      lancer: function () {
        clearInterval(minuterie);
        var img = image(); ordre = melange(img.length * img[0].length);
        if (reduit) { vignette(cv, img); return; }
        pose = 0; pause = 0; minuterie = setInterval(pas, 45);
      },
      arreter: function () { clearInterval(minuterie); minuterie = 0; }
    };
  })();

  // les bocaux, la frise et les éclats du décor : posés une fois, toujours au même endroit
  function decor() {
    var NS = 'http://www.w3.org/2000/svg', graine = 11;
    function hasard() { graine = (graine * 1103515245 + 12345) & 0x7fffffff; return graine / 0x7fffffff; }
    function rect(hote, a, b, w, h, fond, rayon, extra) {
      var r = document.createElementNS(NS, 'rect'); r.setAttribute('x', a); r.setAttribute('y', b); r.setAttribute('width', w); r.setAttribute('height', h); r.setAttribute('rx', rayon || 0); r.setAttribute('fill', fond);
      if (extra) for (var k in extra) r.setAttribute(k, extra[k]);
      hote.appendChild(r); return r;
    }
    var frise = $('#d-frise'), motif = ['R', 'J', 'B', 'W', 'V', 'W'];
    for (var i = 0; i < 50; i++) {
      rect(frise, i * 24 + 1, 628, 22, 22, COUL[motif[i % 6]].hex, 4, { opacity: 0.85, stroke: ENCRE, 'stroke-width': 1, 'stroke-opacity': 0.25 });
      rect(frise, i * 24 + 1, 652, 22, 22, COUL[motif[(i + 3) % 6]].hex, 4, { opacity: 0.85, stroke: ENCRE, 'stroke-width': 1, 'stroke-opacity': 0.25 });
    }
    var bocaux = $('#d-bocaux');
    [[900, 250, 'R', 'O'], [972, 250, 'B', 'C'], [1044, 250, 'J', 'O'], [1116, 250, 'V', 'C'], [908, 430, 'T', 'P'], [986, 430, 'W', 'G'], [1064, 430, 'P', 'R'], [1128, 430, 'M', 'S']].forEach(function (b, n) {
      var w = 52 + (n % 3) * 4, h = 84 + (n % 2) * 14, a = b[0], y = b[1] - h;
      rect(bocaux, a, y, w, h, '#fffdf6', 10, { opacity: 0.75 });
      for (var k = 0; k < 26; k++) {
        var t = 9 + hasard() * 5, tx = a + 5 + hasard() * (w - 10 - t), ty = y + h - 6 - t - hasard() * (h * 0.62);
        var r = rect(bocaux, tx, ty, t, t, COUL[hasard() < 0.75 ? b[2] : b[3]].hex, 2.5, { stroke: ENCRE, 'stroke-width': 0.8, 'stroke-opacity': 0.35 });
        r.setAttribute('transform', 'rotate(' + Math.round(hasard() * 50 - 25) + ' ' + (tx + t / 2) + ' ' + (ty + t / 2) + ')');
      }
      rect(bocaux, a, y, w, h, 'url(#d-verre)', 10, { stroke: ENCRE, 'stroke-width': 4 });
      rect(bocaux, a - 3, y - 9, w + 6, 13, '#c98b52', 5, { stroke: ENCRE, 'stroke-width': 4 });
    });
    var tableaux = $('#d-tableaux');
    [[330, 120, 'maison'], [436, 176, 'fleur'], [760, 150, 'papillon1']].forEach(function (t) {
      var img = M.IMAGES[t[2]], s = 15, w = img[0].length * s, h = img.length * s, g = document.createElementNS(NS, 'g');
      g.setAttribute('transform', 'translate(' + t[0] + ' ' + t[1] + ') rotate(' + (t[0] % 7 - 3) + ')');
      var fil = document.createElementNS(NS, 'path'); fil.setAttribute('d', 'M-4 -8 L' + (w / 2) + ' -34 L' + (w + 4) + ' -8'); fil.setAttribute('stroke', ENCRE); fil.setAttribute('stroke-width', 2.5); fil.setAttribute('fill', 'none'); g.appendChild(fil);
      rect(g, -10, -10, w + 20, h + 20, '#c98b52', 6, { stroke: ENCRE, 'stroke-width': 4 });
      rect(g, -2, -2, w + 4, h + 4, '#efe3cf', 2);
      img.forEach(function (l, r) { l.split('').forEach(function (k, c) { if (k !== '.') rect(g, c * s + 1, r * s + 1, s - 2, s - 2, COUL[k].hex, 3); }); });
      tableaux.appendChild(g);
    });
    var eclats = $('#d-eclats'), lettres = ['R', 'J', 'B', 'V', 'T', 'O', 'P', 'C'];
    for (var e = 0; e < 26; e++) {
      var ex = 20 + hasard() * 1160, ey = 700 + hasard() * 78, et = 13 + hasard() * 9;
      if (ex > 1000 && ex < 1110 && ey < 720) continue;
      var er = rect(eclats, ex, ey, et, et, COUL[lettres[e % 8]].hex, 3, { stroke: ENCRE, 'stroke-width': 1.5, 'stroke-opacity': 0.45 });
      er.setAttribute('transform', 'rotate(' + Math.round(hasard() * 70 - 35) + ' ' + (ex + et / 2) + ' ' + (ey + et / 2) + ')');
    }
  }

  // ---------- les boutons ----------
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.son ? 'false' : 'true'); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  function init() {
    decor(); majSon();
    vignette($('#iconeLibre'), ['RJ', 'BV']);
    palette(Object.keys(COUL), $('#paletteLibre'), toile, false);
    Array.prototype.forEach.call(document.querySelectorAll('.age[data-age]'), function (b) { b.addEventListener('click', function () { son.clic(); ouvrirMur(serieDe(b.getAttribute('data-age'))); }); });
    $('#plusFacile').addEventListener('click', function () { son.clic(); ouvrirMur(J.age === '9' ? '7' : '4'); });
    $('#plusDifficile').addEventListener('click', function () { son.clic(); ouvrirMur(J.age === '4' ? '7' : '9'); });
    $('#versAtelier').addEventListener('click', function () { son.clic(); ouvrirAtelier(); });
    $('#maison').addEventListener('click', function () { son.clic(); if (ecran === 'jeu') ouvrirMur(J.age); else { toutArreter(); montrer('accueil'); } });
    $('#son').addEventListener('click', function () { memo.son = !memo.son; noter(); majSon(); var suite = enAttente; if (!memo.son) { taire(); if (suite) suite(); } else son.clic(); });
    $('#redire').addEventListener('click', function () { if (!memo.son) { memo.son = true; noter(); majSon(); } 
      if (J.recompte && ecran === 'jeu') return;                 // on compte ensemble : la voix parle déjà
      dire(ecran === 'mur' ? voixMur : ecran === 'fin' ? voixFin : ecran === 'atelier' ? voixAtelier : J.fini ? voixBravo : !$('#aide').hidden && J.age === '4' ? aideDite : J.voix || derniereVoix);
    });
    presser($('#gomme'), function () { plateau.gomme = !plateau.gomme; this.setAttribute('aria-pressed', plateau.gomme ? 'true' : 'false'); son.clic(); if (J.age === '4') dire(plateau.gomme ? 'La gomme' : coul(plateau.couleur).nom); });
    $('#coup').addEventListener('click', function () {
      if (J.fini) return;
      var f = fautes(); if (!f.length) return;
      var mal = f.filter(function (i) { return plateau.cases[i] !== '.'; });   // d'abord ce qui est mal posé, sinon la prochaine case à faire
      if (mal.length) { aider(mal[0], 0); return; }
      var i = f[0], ex = expliquer(i), texte = J.e.type === 'copie' ? ex.texte : ex.texte;
      plateau.clignoter(i, '#3fae5a', 3200); if (ex.temoin >= 0) plateau.clignoter(ex.temoin, BLEU, 3200); if (J.e.type === 'copie') clignoterModele(i);
      son.clic(); montrerAide(texte, i); dire(texte);
    });
    $('#verifier').addEventListener('click', function () {
      if (J.fini) return;
      var f = fautes();
      if (!f.length) { reussir(); return; }
      var mal = f.filter(function (i) { return plateau.cases[i] !== '.'; });
      if (mal.length) aider(mal[0], mal.length - 1, 0); else aider(f[0], 0, f.length);
    });
    $('#suivant').addEventListener('click', function () { son.clic(); suivant(); });
    $('#finAtelier').addEventListener('click', function () { son.clic(); ouvrirAtelier(); });
    $('#finMurBtn').addEventListener('click', function () { son.clic(); ouvrirMur(J.age); });

    Array.prototype.forEach.call($('#tailles').children, function (b) {
      b.addEventListener('click', function () {
        var t = +b.getAttribute('data-t'); if (t === A.t) return;
        function change() { A.t = t; reglerToile(null); son.clic(); }
        if (videLibre()) change(); else deuxFois(b, 'Changer de taille efface la mosaïque. Touche encore pour changer.', change);
      });
    });
    presser($('#gommeLibre'), function () { toile.gomme = !toile.gomme; this.setAttribute('aria-pressed', toile.gomme ? 'true' : 'false'); son.clic(); });
    $('#miroir').addEventListener('click', function () { A.miroir = !A.miroir; this.setAttribute('aria-pressed', A.miroir ? 'true' : 'false'); toile.axe = A.miroir ? 'V' : ''; toile.animer(); son.clic(); if (A.miroir) mot('Miroir : chaque carreau se pose aussi de l’autre côté de l’axe.'); });
    $('#pot').addEventListener('click', function () { A.pot = !A.pot; this.setAttribute('aria-pressed', A.pot ? 'true' : 'false'); son.clic(); if (A.pot) mot('Remplir : touche une zone pour la colorier d’un coup.'); });
    $('#annuler').addEventListener('click', function () { var h = A.histo.pop(); if (!h) { mot('Rien à annuler.'); return; } for (var i = 0; i < h.length; i++) A.cases[i] = h[i]; toile.animer(); son.efface(); });
    $('#effacer').addEventListener('click', function () {
      if (videLibre()) return;
      deuxFois(this, 'Tout effacer ? Touche encore pour effacer.', function () { A.histo.push(A.cases.slice()); for (var i = 0; i < A.cases.length; i++) A.cases[i] = '.'; toile.animer(); son.efface(); });
    });
    $('#garder').addEventListener('click', function () {
      if (videLibre()) { mot('Pose d’abord quelques carreaux.'); return; }
      var g = A.cases.join('');
      if (memo.galerie.some(function (o) { return o.t === A.t && o.g === g; })) { mot('Cette mosaïque est déjà dans ta galerie.'); return; }
      if (memo.galerie.length >= MAX_GALERIE) { mot('Ta galerie est pleine (' + MAX_GALERIE + '). Supprime une mosaïque pour garder celle-ci.'); return; }
      memo.galerie.unshift({ t: A.t, g: g });
      if (noter()) { son.bravo(); mot('Gardée dans ta galerie !'); dire('Gardée dans ta galerie !', null, 800); toile.vague(); } else { memo.galerie.shift(); mot('Impossible de garder : la mémoire de l’appareil est fermée.'); }
    });
    $('#voir').addEventListener('click', function () { son.clic(); ouvrirGalerie(); });
    $('#redireGalerie').innerHTML = $('#redire').innerHTML; $('#redireGalerie').hidden = !window.speechSynthesis;
    $('#redireGalerie').addEventListener('click', function () { if (!memo.son) { memo.son = true; noter(); majSon(); } dire(voixGalerie()); });
    $('#fermer').addEventListener('click', function () { $('#galerie').hidden = true; taire(); son.clic(); });
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !$('#galerie').hidden) { $('#galerie').hidden = true; taire(); } });

    var rt = 0;
    window.addEventListener('resize', function () { clearTimeout(rt); rt = setTimeout(function () { if (ecran === 'jeu') plateau.mesurer(); if (ecran === 'atelier') toile.mesurer(); }, 80); });
    window.addEventListener('pagehide', taire);
    // onglet caché : plus de voix, plus de mosaïque qui se pose toute seule ; les autres animations suivent requestAnimationFrame, qui s'arrête de lui-même
    document.addEventListener('visibilitychange', function () { if (document.hidden) { var suite = enAttente; taire(); if (suite) suite(); heros.arreter(); } else if (ecran === 'accueil') heros.lancer(); });
    if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { if (ecran === 'jeu') { plateau.animer(); if (J.modele) vignette(J.modele.cv, J.modele.img, { etiquettes: J.modele.etiquettes }); } });
    montrer('accueil');

    // pour les essais automatiques : l'état de l'étape et le centre d'une case à l'écran
    window.__pixel = {
      etat: function () { return { ecran: ecran, age: J.age, i: J.i, type: J.e && J.e.type, fini: J.fini, cols: J.cols, rows: J.rows, cible: (J.cible || []).join(''), cases: plateau.cases.join(''), fixes: Object.keys(plateau.fixes).map(Number), cellule: plateau.s, k: J.k, q: J.q, items: J.items,
        etape: J.e, question: J.e && (J.e.type === 'chasse' || J.e.type === 'repere') && J.questions ? J.questions[J.q] : null, bonnes: J.bonnes, attend: !!J.attend, recompte: !!J.recompte, n: J.n, marques: Object.keys(plateau.marques).length }; },
      xy: function (i) { return plateau.xy(i); }, xyLibre: function (i) { return toile.xy(i); },
      libre: function () { return { t: A.t, cases: A.cases.join(''), cellule: toile.s, galerie: memo.galerie.length }; }
    };
  }
  init();
})();
