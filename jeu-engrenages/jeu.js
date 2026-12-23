// L'atelier des engrenages : le dessin (SVG), les gestes et le déroulement. La mécanique est dans sim.js, les défis dans defis.js.
// Rien ne sort du navigateur : la progression et le réglage du son restent dans localStorage.
(function () {
  'use strict';
  var NS = 'http://www.w3.org/2000/svg';
  function $(s) { return document.querySelector(s); }
  function E(tag, attrs, parent, texte) {
    var e = document.createElementNS(NS, tag), k;
    for (k in attrs) e.setAttribute(k, attrs[k]);
    if (texte !== undefined) e.textContent = texte;
    if (parent) parent.appendChild(e);
    return e;
  }
  function vide(e) { while (e.firstChild) e.removeChild(e.firstChild); }
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var RAD = Math.PI / 180;

  /* ------------------------------------------------------------------ mémoire */
  var memo = { muet: false, fait: { '4': [], '7': [] } };
  try {
    var lu = JSON.parse(localStorage.getItem('engrenages-atelier') || 'null');
    // une sauvegarde abîmée ne doit rien casser : on ne garde que « réussi ou pas » pour les défis qui existent
    if (lu && typeof lu === 'object' && lu.fait && typeof lu.fait === 'object') {
      memo.muet = lu.muet === true;
      ['4', '7'].forEach(function (a) { if (Array.isArray(lu.fait[a])) memo.fait[a] = Defis[a].map(function (x, k) { return lu.fait[a][k] === 1 || lu.fait[a][k] === true ? 1 : 0; }); });
    }
  } catch (x) { /* pas de mémoire : on joue quand même */ }
  function garde() { try { localStorage.setItem('engrenages-atelier', JSON.stringify(memo)); } catch (x) { /* tant pis */ } }

  var age = '4', num = 0, d = null, pose = {}, pieces = [], scn = {}, jugement = null;
  var fautes = 0, fini = false, verrou = false, marche = true, demo = null, geste = null, choisie = null;
  var tirage = null, dernier = {}, gele = 0, tBandeau = 0;       // la présentation tirée pour ce défi ; pas de toucher juste après un changement d'écran
  var ang = {}, tourM = 0;
  var minuteries = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function chut() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (x) { /* pas de voix */ } }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; chut(); }
  // les textes sont écrits avec des espaces simples : on pose ici les espaces insécables de la typographie française
  function typo(t) { return String(t).replace(/ ([!?;»])/g, '\u202f$1').replace(/« /g, '«\u202f').replace(/ :/g, '\u00a0:'); }

  /* ------------------------------------------------------------------ sons et voix */
  var ac = null;
  function audio() {
    if (!ac) { try { ac = new (window.AudioContext || window.webkitAudioContext)(); } catch (x) { return null; } }
    if (ac.state === 'suspended') ac.resume();
    return ac;
  }
  function note(f, quand, duree, forme, vol, f2) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.04);
  }
  function son(q) {
    if (memo.muet) return;
    if (q === 'tic') note(620, 0, 0.06, 'triangle', 0.1, 820);
    else if (q === 'prend') note(420, 0, 0.07, 'sine', 0.1, 640);
    else if (q === 'pose') { note(180, 0, 0.07, 'square', 0.06); note(900, 0.03, 0.05, 'triangle', 0.09); note(1300, 0.08, 0.06, 'triangle', 0.05); }
    else if (q === 'retour') note(520, 0, 0.1, 'sine', 0.1, 280);
    else if (q === 'non') { note(300, 0, 0.13, 'sine', 0.11, 230); note(230, 0.12, 0.2, 'sine', 0.09, 180); }
    else if (q === 'coince') { note(90, 0, 0.12, 'square', 0.07); note(84, 0.14, 0.12, 'square', 0.07); note(78, 0.28, 0.16, 'square', 0.06); }
    else if (q === 'aide') { note(880, 0, 0.1, 'sine', 0.07); note(1320, 0.09, 0.14, 'sine', 0.06); }
    else if (q === 'tourne') [0, 1, 2, 3, 4, 5].forEach(function (k) { note(1500 + (k % 2) * 300, k * 0.09, 0.03, 'square', 0.035); });
    else if (q === 'effort') note(110, 0, 0.5, 'sawtooth', 0.05, 150);
    else if (q === 'monte') note(220, 0, 1.1, 'triangle', 0.08, 660);
    else if (q === 'bravo') [523, 659, 784, 1047, 1319].forEach(function (f, k) { note(f, k * 0.09, 0.32, 'triangle', 0.13); note(f * 2, k * 0.09 + 0.02, 0.2, 'sine', 0.04); });
    else if (q === 'fin') [523, 659, 784, 659, 784, 1047, 1319, 1568].forEach(function (f, k) { note(f, k * 0.14, 0.4, 'triangle', 0.13); note(f / 2, k * 0.14, 0.4, 'sine', 0.06); });
  }
  var voix = null;
  function choisirVoix() {
    var v = [];
    try { v = (speechSynthesis.getVoices() || []).filter(function (x) { return /^fr/i.test(x.lang); }); } catch (x) { /* pas de voix */ }
    var ici = v.filter(function (x) { return x.localService; });      // une voix de l'appareil, pas un service en ligne
    voix = ici.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || ici[0] || null;
  }
  function dire(t) {
    if (memo.muet || !window.speechSynthesis || !voix) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(t.replace(/’/g, "'").replace(/[\u00a0\u202f]/g, ' '));
      u.voice = voix; u.lang = voix.lang; u.rate = 0.95; u.pitch = 1.1;
      speechSynthesis.speak(u);
    } catch (x) { /* pas de voix : la consigne reste écrite et montrée */ }
  }
  var consigneDite = '';
  function message(t, classe) {
    var c = $('#consigne'); c.textContent = typo(t); c.className = classe || '';
    consigneDite = t;
    if (age === '4') dire(t);
  }

  /* ------------------------------------------------------------------ confettis (canvas) */
  var toile = $('#confettis'), tc = toile.getContext('2d'), grains = [], pluie = false, dpr = 1;
  var TEINTES = ['#ffc93c', '#ff7a59', '#3fd0a8', '#62b8ff', '#fff4dc', '#c79bff'];
  function taille() { dpr = Math.min(1.5, window.devicePixelRatio || 1);       // des confettis n'ont pas besoin de plus : 2 fois moins de points à effacer à chaque image
    toile.width = Math.round(innerWidth * dpr); toile.height = Math.round(innerHeight * dpr); }
  function confettis(x, y, n) {
    if (CALME) return;
    for (var k = 0; k < n; k++) {
      var a = Math.random() * Math.PI * 2, v = 120 + Math.random() * 380;
      grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - 220, r: 4 + Math.random() * 5, c: TEINTES[k % TEINTES.length], vie: 1.3 + Math.random() * 0.8, t: Math.random() * 6 });
    }
    if (!pluie) { pluie = true; var av = performance.now(); requestAnimationFrame(function tombe(t) {
      var dt = Math.min(0.05, (t - av) / 1000); av = t;
      tc.clearRect(0, 0, toile.width, toile.height);
      grains = grains.filter(function (g) { return g.vie > 0; });
      grains.forEach(function (g) {
        g.vy += 620 * dt; g.x += g.vx * dt; g.y += g.vy * dt; g.vx *= 0.985; g.vie -= dt; g.t += dt * 9;
        tc.globalAlpha = Math.max(0, Math.min(1, g.vie * 1.6)); tc.fillStyle = g.c;
        tc.save(); tc.translate(g.x * dpr, g.y * dpr); tc.rotate(g.t); tc.fillRect(-g.r * dpr, -g.r * dpr * 0.5, g.r * 2 * dpr, g.r * dpr); tc.restore();
      });
      if (grains.length) requestAnimationFrame(tombe); else { pluie = false; tc.clearRect(0, 0, toile.width, toile.height); }
    }); }
  }

  /* ------------------------------------------------------------------ dessins */
  var COUL = { 10: ['#ff7a59', '#c5492f', '#ffa58c'], 15: ['#3fd0a8', '#1c8f73', '#7fe6c9'], 20: ['#ffc93c', '#cf9210', '#ffe08a'], 30: ['#62b8ff', '#2877bd', '#a5d6ff'] };
  function teinte(n) { return COUL[n] || ['#c79bff', '#8a5fd0', '#e0c8ff']; }

  function cheminRoue(n, r) {                                   // le contour denté : n dents trapézoïdales autour du rayon primitif r
    var mod = 2 * r / n, ra = r + 0.85 * mod, rf = r - mod, p = 2 * Math.PI / n, s = '', k, c;
    function pt(R, a) { return (R * Math.cos(a)).toFixed(2) + ' ' + (R * Math.sin(a)).toFixed(2); }
    for (k = 0; k < n; k++) {
      c = k * p;
      s += (k ? 'L' : 'M') + pt(rf, c - 0.30 * p) + 'L' + pt(ra, c - 0.15 * p) + 'L' + pt(ra, c + 0.15 * p) + 'L' + pt(rf, c + 0.30 * p);
    }
    return s + 'Z';
  }
  function fleche(g, r, sens) {                                 // une flèche courbe, qui ne tourne pas avec la roue
    var a0 = -150 * RAD, a1 = -32 * RAD, x0 = r * Math.cos(a0), y0 = r * Math.sin(a0), x1 = r * Math.cos(a1), y1 = r * Math.sin(a1);
    var t = a1 + Math.PI / 2 - 0.22, L = Math.max(9, r * 0.36);
    function b(da) { return (x1 - L * Math.cos(t + da)).toFixed(1) + ' ' + (y1 - L * Math.sin(t + da)).toFixed(1); }
    var chemin = 'M' + x0.toFixed(1) + ' ' + y0.toFixed(1) + 'A' + r + ' ' + r + ' 0 0 1 ' + x1.toFixed(1) + ' ' + y1.toFixed(1) + 'M' + b(0.6) + 'L' + x1.toFixed(1) + ' ' + y1.toFixed(1) + 'L' + b(-0.6);
    var f = E('g', { 'class': 'sens ' + (sens > 0 ? 'horaire' : 'anti'), transform: sens > 0 ? '' : 'scale(-1,1)' }, g);
    E('path', { d: chemin, 'class': 'sens-o' }, f); E('path', { d: chemin, 'class': 'sens-i' }, f);
    return f;
  }
  // une roue dentée centrée en (0,0) ; renvoie le groupe qui tourne
  function roue(g, n, r, o) {
    o = o || {};
    var c = teinte(n), mod = 2 * r / n, rf = r - mod, rot = E('g', { 'class': 'rot' }, g), k;
    E('path', { d: cheminRoue(n, r), fill: c[0], stroke: c[1], 'stroke-width': 3, 'stroke-linejoin': 'round' }, rot);
    E('circle', { r: rf - 3, fill: 'none', stroke: c[2], 'stroke-width': 3, opacity: 0.7 }, rot);
    var trous = n >= 30 ? 6 : n >= 15 ? 5 : 4;
    for (k = 0; k < trous; k++) {
      var a = (k / trous) * Math.PI * 2 + 0.6;
      E('circle', { cx: 0.56 * r * Math.cos(a), cy: 0.56 * r * Math.sin(a), r: Math.min(0.19 * r, 0.9 * rf * Math.sin(Math.PI / trous) * 0.56), fill: '#16323f', stroke: c[1], 'stroke-width': 2.5 }, rot);
    }
    E('circle', { cx: 0, cy: -(rf - 9), r: Math.max(4, r * 0.07), fill: '#fff' }, rot);                       // le repère blanc, pour compter les tours
    E('circle', { r: Math.max(13, r * 0.24), fill: o.moteur ? '#e5484d' : c[1] }, rot);
    if (!o.nombre) { E('circle', { r: Math.max(5, r * 0.09), fill: '#fff4dc' }, rot); E('path', { d: 'M-4 0H4', stroke: '#16323f', 'stroke-width': 2.4, 'stroke-linecap': 'round' }, rot); }
    else { var et = E('g', { 'class': 'etq' }, g); E('circle', { r: 14, fill: '#fff4dc', stroke: '#16323f', 'stroke-width': 2 }, et); E('text', { 'class': 'dents', y: 5.5 }, et, String(n)); }
    return rot;
  }
  function gadget(g, type, r) {
    var k, a, R = Math.max(34, r * 0.82), rot = E('g', { 'class': 'rot' }, g), tt = ['#ff7a59', '#62b8ff', '#fff4dc', '#c79bff', '#3fd0a8', '#ffc93c'];
    if (type === 'moulinet') {
      for (k = 0; k < 4; k++) E('path', { d: 'M0 0C' + (R * 0.2) + ' ' + (-R * 0.75) + ' ' + (R * 0.95) + ' ' + (-R * 0.7) + ' ' + R + ' ' + (-R * 0.1) + 'C' + (R * 0.6) + ' ' + (-R * 0.25) + ' ' + (R * 0.3) + ' ' + (-R * 0.1) + ' 0 0Z', fill: tt[k], stroke: '#16323f', 'stroke-width': 2.5, 'stroke-linejoin': 'round', transform: 'rotate(' + k * 90 + ')' }, rot);
    } else if (type === 'fleur') {
      for (k = 0; k < 6; k++) E('ellipse', { cx: 0, cy: -R * 0.58, rx: R * 0.27, ry: R * 0.42, fill: tt[k % 2 ? 0 : 3], stroke: '#16323f', 'stroke-width': 2.5, transform: 'rotate(' + k * 60 + ')' }, rot);
    } else if (type === 'manege') {
      for (k = 0; k < 8; k++) { a = k * 45 * RAD; var b = (k + 1) * 45 * RAD;
        E('path', { d: 'M0 0L' + (R * Math.cos(a)).toFixed(1) + ' ' + (R * Math.sin(a)).toFixed(1) + 'A' + R + ' ' + R + ' 0 0 1 ' + (R * Math.cos(b)).toFixed(1) + ' ' + (R * Math.sin(b)).toFixed(1) + 'Z', fill: k % 2 ? '#fff4dc' : '#ff7a59', stroke: '#16323f', 'stroke-width': 2 }, rot); }
      for (k = 0; k < 4; k++) E('circle', { cx: R * 0.66 * Math.cos(k * 90 * RAD + 0.39), cy: R * 0.66 * Math.sin(k * 90 * RAD + 0.39), r: R * 0.13, fill: tt[k + 1], stroke: '#16323f', 'stroke-width': 2 }, rot);
    } else {
      var s = ''; for (k = 0; k < 10; k++) { a = (k * 36 - 90) * RAD; var q = k % 2 ? R * 0.48 : R; s += (k ? 'L' : 'M') + (q * Math.cos(a)).toFixed(1) + ' ' + (q * Math.sin(a)).toFixed(1); }
      E('path', { d: s + 'Z', fill: '#ffc93c', stroke: '#16323f', 'stroke-width': 3, 'stroke-linejoin': 'round' }, rot);
      E('circle', { cx: 0, cy: -R * 0.62, r: R * 0.1, fill: '#ff7a59' }, rot);
    }
    E('circle', { r: R * 0.2, fill: '#16323f' }, rot); E('circle', { r: R * 0.09, fill: '#fff4dc' }, rot);
    return rot;
  }
  function boulon(g, o) {                                        // le robot, pieds en (0,0), tourné vers la droite
    o = o || {};
    var r = E('g', { 'class': 'boulon', transform: o.gauche ? 'scale(-1,1)' : '' }, g);
    E('ellipse', { cx: 0, cy: 0, rx: 40, ry: 6, fill: 'rgba(0,0,0,.22)' }, r);
    E('rect', { x: -24, y: -26, width: 15, height: 24, rx: 5, fill: '#2b6f7a' }, r); E('rect', { x: 9, y: -26, width: 15, height: 24, rx: 5, fill: '#2b6f7a' }, r);
    E('rect', { x: -29, y: -9, width: 24, height: 10, rx: 5, fill: '#16323f' }, r); E('rect', { x: 5, y: -9, width: 24, height: 10, rx: 5, fill: '#16323f' }, r);
    E('rect', { x: -6, y: -84, width: 12, height: 10, fill: '#2b6f7a' }, r);
    E('rect', { x: -33, y: -78, width: 66, height: 56, rx: 13, fill: '#52c7d1', stroke: '#16323f', 'stroke-width': 3 }, r);
    E('rect', { x: -19, y: -66, width: 38, height: 26, rx: 6, fill: '#fff4dc', stroke: '#16323f', 'stroke-width': 2 }, r);
    if (o.force) E('text', { 'class': 'force-robot', x: 0, y: -46, transform: o.gauche ? 'scale(-1,1)' : '' }, r, String(o.force));
    else { E('circle', { cx: -8, cy: -53, r: 4, fill: '#ff7a59' }, r); E('circle', { cx: 4, cy: -53, r: 4, fill: '#ffc93c' }, r); }
    E('path', { d: 'M0 -116V-131', stroke: '#16323f', 'stroke-width': 3 }, r); E('circle', { cx: 0, cy: -134, r: 6, fill: '#ff7a59', stroke: '#16323f', 'stroke-width': 2 }, r);
    E('rect', { x: -28, y: -118, width: 56, height: 38, rx: 13, fill: '#7fe0e6', stroke: '#16323f', 'stroke-width': 3 }, r);
    E('circle', { cx: -3, cy: -102, r: 7.5, fill: '#fff' }, r); E('circle', { cx: 15, cy: -102, r: 7.5, fill: '#fff' }, r);
    E('circle', { cx: -1, cy: -101, r: 3.6, fill: '#16323f' }, r); E('circle', { cx: 17, cy: -101, r: 3.6, fill: '#16323f' }, r);
    E('path', { d: 'M-1 -89q7 5 14 0', 'class': 'sourire', fill: 'none', stroke: '#16323f', 'stroke-width': 2.5, 'stroke-linecap': 'round' }, r);
    E('circle', { cx: -16, cy: -92, r: 5, 'class': 'joue' }, r);
    var bras = E('g', { 'class': 'bras', transform: 'translate(20,-64) rotate(' + (o.bras === undefined ? 70 : o.bras) + ')' }, r);
    E('rect', { x: -6, y: -7, width: 46, height: 14, rx: 7, fill: '#2b6f7a', stroke: '#16323f', 'stroke-width': 2.5 }, bras);
    E('circle', { cx: 42, cy: 0, r: 9, fill: '#ffc93c', stroke: '#16323f', 'stroke-width': 2.5 }, bras);
    r.bras = bras;
    return r;
  }
  function tourneBras(r, a) { r.bras.setAttribute('transform', 'translate(20,-64) rotate(' + a.toFixed(1) + ')'); }
  function bete(g, m) {                                           // un petit (poids 1) ou un gros (poids 2), posé en (0,0)
    var R = m > 1 ? 48 : 33, c = m > 1 ? ['#b08bf0', '#6f4bc0', '#e6d8ff'] : ['#ff9a76', '#c5492f', '#ffe0d2'], b = E('g', { 'class': 'bete' }, g);
    E('circle', { cx: -R * 0.62, cy: -R * 1.72, r: R * 0.3, fill: c[0], stroke: c[1], 'stroke-width': 3 }, b); E('circle', { cx: R * 0.62, cy: -R * 1.72, r: R * 0.3, fill: c[0], stroke: c[1], 'stroke-width': 3 }, b);
    E('circle', { cx: 0, cy: -R, r: R, fill: c[0], stroke: c[1], 'stroke-width': 3 }, b);
    E('ellipse', { cx: 0, cy: -R * 0.62, rx: R * 0.58, ry: R * 0.5, fill: c[2] }, b);
    E('circle', { cx: -R * 0.32, cy: -R * 1.2, r: R * 0.11, fill: '#16323f' }, b); E('circle', { cx: R * 0.32, cy: -R * 1.2, r: R * 0.11, fill: '#16323f' }, b);
    E('path', { d: 'M' + (-R * 0.2) + ' ' + (-R * 0.95) + 'q' + (R * 0.2) + ' ' + (R * 0.2) + ' ' + (R * 0.4) + ' 0', fill: 'none', stroke: '#16323f', 'stroke-width': 3, 'stroke-linecap': 'round' }, b);
    E('ellipse', { cx: -R * 0.5, cy: -4, rx: R * 0.28, ry: 7, fill: c[1] }, b); E('ellipse', { cx: R * 0.5, cy: -4, rx: R * 0.28, ry: 7, fill: c[1] }, b);
    return b;
  }
  function caisse(g, w, h, poids, roulettes) {                    // une caisse en bois posée en (0,0), avec son poids écrit dessus
    var b = roulettes ? 12 : 0;
    E('rect', { x: -w / 2, y: -h - b, width: w, height: h, rx: 7, fill: '#c98a55', stroke: '#6e4424', 'stroke-width': 3.5 }, g);
    E('path', { d: 'M' + (-w / 2 + 4) + ' ' + (-h - b + 4) + 'L' + (w / 2 - 4) + ' ' + (-b - 4) + 'M' + (w / 2 - 4) + ' ' + (-h - b + 4) + 'L' + (-w / 2 + 4) + ' ' + (-b - 4), stroke: '#a36a3a', 'stroke-width': 5, 'stroke-linecap': 'round' }, g);
    E('rect', { x: -w / 2 + 3, y: -h - b + 3, width: w - 6, height: 9, rx: 3, fill: '#e0a96d' }, g);
    E('circle', { cx: 0, cy: -h / 2 - b, r: 21, fill: '#fff4dc', stroke: '#6e4424', 'stroke-width': 3 }, g);
    E('text', { 'class': 'poids', x: 0, y: -h / 2 - b + 8 }, g, String(poids));
    if (roulettes) [-w / 3, w / 3].forEach(function (x) { E('circle', { cx: x, cy: -11, r: 11, fill: '#16323f' }, g); E('circle', { cx: x, cy: -11, r: 4, fill: '#ffc93c' }, g); });
  }
  function poulie(g, x, y, r) {
    var p = E('g', { transform: 'translate(' + x + ',' + y + ')' }, g);
    E('circle', { r: r, fill: '#ffc93c', stroke: '#cf9210', 'stroke-width': 3 }, p); E('circle', { r: r - 7, fill: '#ffe08a', stroke: '#cf9210', 'stroke-width': 2 }, p);
    E('circle', { r: 6, fill: '#16323f' }, p);
    return p;
  }

  /* ------------------------------------------------------------------ la scène */
  var scene = $('#scene'), W = 1000, HB = 500, TH = 0;
  var gFond, gMachine, gPieces, gGadget, gDessus;

  var TW = 0;                                                     // tiroir à droite (écran très large et bas), sinon en dessous
  function formeTiroir() {                                        // écran en hauteur : le tiroir grandit, les pièces aussi
    var z = $('#zone'), r = z.clientWidth / Math.max(1, z.clientHeight);
    if (r > 2.35) return { w: 290, h: 0 };
    var h = Math.round(W / r / 10) * 10 - HB;
    return { w: 0, h: h < 230 ? 160 : Math.min(440, h) };
  }

  function dessineScene() {
    vide(scene);
    var aTiroir = d.tiroir.length > 0;
    var ft = aTiroir ? formeTiroir() : { w: 0, h: 0 }; TH = ft.h; TW = ft.w;
    scene.setAttribute('viewBox', '0 0 ' + (W + TW) + ' ' + (HB + TH));
    var defs = E('defs', {}, scene), mo = E('pattern', { id: 'points', width: 50, height: 50, patternUnits: 'userSpaceOnUse' }, defs);
    E('circle', { cx: 25, cy: 25, r: 3, fill: '#2b566b' }, mo);
    gFond = E('g', {}, scene); gMachine = E('g', {}, scene); gPieces = E('g', {}, scene); gGadget = E('g', { 'class': 'gadgets' }, scene); gDessus = E('g', {}, scene);
    E('rect', { x: 6, y: 6, width: W - 12, height: HB - 12, rx: 26, fill: '#1f4558', stroke: '#0e2630', 'stroke-width': 4 }, gFond);
    E('rect', { x: 6, y: 6, width: W - 12, height: HB - 12, rx: 26, fill: 'url(#points)' }, gFond);
    [[32, 32], [W - 32, 32], [32, HB - 32], [W - 32, HB - 32]].forEach(function (p) {
      E('circle', { cx: p[0], cy: p[1], r: 9, fill: '#9fb7c2', stroke: '#0e2630', 'stroke-width': 2.5 }, gFond);
      E('path', { d: 'M' + (p[0] - 5) + ' ' + (p[1] - 3) + 'L' + (p[0] + 5) + ' ' + (p[1] + 3), stroke: '#0e2630', 'stroke-width': 2.5, 'stroke-linecap': 'round' }, gFond);
    });
    if (aTiroir) {
      var tx = TW ? W : 0, ty = TW ? 0 : HB, tw = TW || W, th = TW ? HB : TH;
      E('rect', { x: tx + 6, y: ty + 6, width: tw - 12, height: th - 12, rx: 22, fill: '#b9773f', stroke: '#6e4424', 'stroke-width': 4 }, gFond);
      E('rect', { x: tx + 20, y: ty + 20, width: tw - 40, height: th - 40, rx: 14, fill: '#8f5a2e' }, gFond);
      for (var k = 0; k < (TW ? 2 : 5); k++) E('path', { d: 'M' + (tx + 40 + k * 190) + ' ' + (ty + 34 + (k % 2) * (th - 80)) + 'q60 -8 120 0', fill: 'none', stroke: '#7a4a24', 'stroke-width': 3, 'stroke-linecap': 'round', opacity: 0.7 }, gFond);
    }
    scn = { genre: d.genre, fixes: {}, trous: {}, angle: 0, vit: 0, cible: 0, essai: null };
    if (d.genre === 'roues') machineRoues();
    else if (d.genre === 'balance' || d.machine === 'levier') machineBarre();
    else if (d.machine === 'poulie') machinePoulie();
    else machinePlan();
    creePieces();
    maj(null);
  }

  /* --- les engrenages --- */
  function machineRoues() {
    var nombres = age === '7', rail = d.trous.length >= 4 && d.trous.every(function (t) { return t.y === d.trous[0].y; });
    if (rail) {
      var xs = d.trous.map(function (t) { return t.x; }), x0 = Math.min.apply(null, xs), x1 = Math.max.apply(null, xs), y = d.trous[0].y;
      E('rect', { x: x0 - 28, y: y - 17, width: x1 - x0 + 56, height: 34, rx: 17, fill: '#0e2630', stroke: '#9fb7c2', 'stroke-width': 3 }, gMachine);
    }
    function bloc(o) {                                           // le moteur : un boîtier qui dépasse sous sa roue
      var h = Math.max(o.r, 40) + 46, g = E('g', { transform: 'translate(' + o.x + ',' + o.y + ')' }, gMachine);
      E('rect', { x: -38, y: 0, width: 76, height: h, rx: 14, fill: '#e5484d', stroke: '#0e2630', 'stroke-width': 3.5 }, g);
      for (var k = 0; k < 3; k++) E('path', { d: 'M-22 ' + (h - 14 - k * 9) + 'H22', stroke: '#0e2630', 'stroke-width': 3, 'stroke-linecap': 'round', opacity: 0.55 }, g);
    }
    d.roues.forEach(function (o) { if (o.moteur) bloc(o); });
    d.trous.forEach(function (t) { if (t.moteur) bloc({ x: t.x, y: t.y, r: 60 }); });
    d.trous.forEach(function (t) {
      var g = E('g', { 'class': 'trou' + (t.cible ? ' cible' : ''), 'data-id': t.id, transform: 'translate(' + t.x + ',' + t.y + ')' }, gMachine);
      E('circle', { r: rail ? 30 : 46, 'class': 'touche' }, g);
      E('circle', { r: rail ? 22 : 30, 'class': 'anneau' }, g);
      E('circle', { r: 11, fill: '#0e2630' }, g); E('circle', { r: 6, fill: '#ffc93c' }, g);
      scn.trous[t.id] = { def: t, g: g, x: t.x, y: t.y };
    });
    d.roues.forEach(function (o) {
      var g = E('g', { 'class': 'roue-fixe' + (d.question && /rapide|lente/.test(d.question.type) ? ' reponse' : ''), 'data-id': o.id, transform: 'translate(' + o.x + ',' + o.y + ')' }, gMachine);
      E('circle', { r: o.r + 2 * d.m + 5, 'class': 'halo' }, g);
      var rot = roue(g, o.n, o.r, { moteur: o.moteur, nombre: nombres });
      scn.fixes[o.id] = { rot: rot, g: g, def: o };
    });
    // la roue à faire tourner porte un drôle d'objet ; le but (sens demandé) est dessiné autour
    var c = d.roues.concat(d.trous).filter(function (o) { return o.cible; })[0];
    if (c && d.gadget) {
      var rc = c.r || Sim.rayon(c.n, d.m), gg = E('g', { transform: 'translate(' + c.x + ',' + c.y + ')' }, gGadget);
      scn.gadget = gadget(gg, d.gadget, Math.min(rc, 80)); scn.gadgetG = gg;
      if (nombres) { scn.gadgetN = E('g', {}, gg); E('circle', { r: 14, fill: '#fff4dc', stroke: '#16323f', 'stroke-width': 2 }, scn.gadgetN); scn.gadgetT = E('text', { 'class': 'dents', y: 5.5 }, scn.gadgetN, ''); }
    }
    if (c && d.but && d.but.sens) {
      var autres = d.roues.concat(d.trous).filter(function (o) { return o !== c; }), mx = autres.reduce(function (t, o) { return t + o.x; }, 0) / Math.max(1, autres.length);
      var R = (c.r || 60) + 0.85 * 2 * d.m + 16, b = E('g', { 'class': 'but-sens', transform: 'translate(' + c.x + ',' + c.y + ') rotate(' + (c.x >= mx ? 90 : -90) + ')' }, gDessus);   // du côté de la roue où il y a de la place
      fleche(b, R, d.but.sens);
    }
    scn.compteurs = {};
    if (d.compteurs) d.roues.concat(d.trous).forEach(function (o) {
      if (!o.moteur && !o.cible) return;
      var g = E('g', { 'class': 'compteur' }, gDessus);
      E('rect', { x: -52, y: -17, width: 104, height: 34, rx: 17 }, g);
      scn.compteurs[o.id] = { g: g, t: E('text', { y: 7 }, g, '0 tour') };
    });
  }

  /* --- la balançoire (4 ans) et le levier (7 ans) : une barre sur un pivot --- */
  function machineBarre() {
    var lev = d.machine === 'levier', px = lev ? 330 : 500, py = lev ? 320 : 310, u = lev ? 118 : 96, sol = 440;
    var g0 = lev ? px - 190 : px - 440, g1 = lev ? px + 4 * u + 60 : px + 440;
    scn.px = px; scn.py = py; scn.u = u; scn.max = lev ? 6.5 : 9;
    E('rect', { x: 30, y: sol, width: W - 60, height: 14, rx: 7, fill: '#0e2630', opacity: 0.6 }, gMachine);
    if (lev) { E('rect', { x: g0 - 4, y: py + 24, width: 44, height: sol - py - 24, rx: 8, fill: '#9fb7c2', stroke: '#0e2630', 'stroke-width': 3 }, gMachine); }
    E('path', { d: 'M' + px + ' ' + (py - 4) + 'L' + (px + 62) + ' ' + sol + 'H' + (px - 62) + 'Z', fill: '#ffc93c', stroke: '#0e2630', 'stroke-width': 4, 'stroke-linejoin': 'round' }, gMachine);
    E('text', { 'class': 'etiquette', x: px, y: sol - 16 }, gMachine, lev ? 'pivot' : '');
    var b = E('g', {}, gMachine); scn.barre = b;
    E('rect', { x: g0, y: py - 20, width: g1 - g0, height: 24, rx: 11, fill: '#e0a96d', stroke: '#6e4424', 'stroke-width': 3.5 }, b);
    var k; for (k = -4; k <= 4; k++) { var x = px + k * u; if (x > g0 + 10 && x < g1 - 10 && k) E('path', { d: 'M' + x + ' ' + (py - 16) + 'V' + (py - 4), stroke: '#6e4424', 'stroke-width': 3, 'stroke-linecap': 'round' }, b); }
    E('circle', { cx: px, cy: py - 10, r: 7, fill: '#0e2630' }, b);
    if (lev) { var c = E('g', { transform: 'translate(' + (px - d.dCharge * u) + ',' + (py - 20) + ')' }, b); caisse(c, 96, 84, d.poids); }
    else d.fixes.forEach(function (f) { var c = E('g', { transform: 'translate(' + (px + f.d * u) + ',' + (py - 20) + ')' }, b); bete(c, f.m); });
    d.trous.forEach(function (t) {
      var lx = px + t.d * u, ly = py - 20, g = E('g', { 'class': 'trou', 'data-id': t.id, transform: 'translate(' + lx + ',' + ly + ')' }, b);
      E('rect', { x: -44, y: -100, width: 88, height: 118, 'class': 'touche' }, g);
      E('ellipse', { cx: 0, cy: -2, rx: 34, ry: 11, 'class': 'anneau' }, g);
      if (lev) E('text', { 'class': 'pas', y: 44 }, g, String(t.d));
      scn.trous[t.id] = { def: t, g: g, lx: lx, ly: ly, parent: b };
    });
    if (lev) {
      E('text', { 'class': 'pas', x: px - u, y: py + 24 }, b, '1');
      E('text', { 'class': 'etiquette', x: px + 2.5 * u, y: sol + 42 }, gMachine, 'distance au pivot, en pas');
      jauge(626, 30);
    }
    scn.angle = scn.cible = lev ? -scn.max : (Sim.juge(d, {}).moment < 0 ? -scn.max : scn.max);
    tourneBarre();
  }
  function tourneBarre() { scn.barre.setAttribute('transform', 'rotate(' + scn.angle.toFixed(2) + ' ' + scn.px + ' ' + scn.py + ')'); }
  function monde(t) {                                             // où est une place, vue de la scène (la barre penche)
    if (!t.parent) return { x: t.x, y: t.y };
    var a = scn.angle * RAD, dx = t.lx - scn.px, dy = t.ly - scn.py;
    return { x: scn.px + dx * Math.cos(a) - dy * Math.sin(a), y: scn.py + dx * Math.sin(a) + dy * Math.cos(a) };
  }

  /* --- la jauge des forces --- */
  function jauge(x, y, s) {
    var g = E('g', { 'class': 'jauge', transform: 'translate(' + x + ',' + y + ') scale(' + (s || 1) + ')' }, gDessus);
    E('rect', { x: 0, y: 0, width: 330, height: 98, rx: 16, fill: '#fff4dc', stroke: '#0e2630', 'stroke-width': 3 }, g);
    E('text', { x: 14, y: 33 }, g, 'Il faut'); E('text', { x: 14, y: 77 }, g, 'Boulon');
    E('rect', { x: 100, y: 15, width: 180, height: 24, rx: 12, fill: '#e8dcc0' }, g); E('rect', { x: 100, y: 59, width: 180, height: 24, rx: 12, fill: '#e8dcc0' }, g);
    scn.jFaut = E('rect', { x: 100, y: 15, width: 0, height: 24, rx: 12, fill: '#e5484d' }, g);
    E('rect', { x: 100, y: 59, width: 180 * d.force / d.poids, height: 24, rx: 12, fill: '#2bb39a' }, g);
    scn.jFautT = E('text', { 'class': 'val', x: 305, y: 34 }, g, '?'); E('text', { 'class': 'val', x: 305, y: 78 }, g, String(d.force));
  }
  function majJauge(j) {
    var f = j.faut; scn.jFaut.setAttribute('width', f === null ? 0 : Math.max(12, 180 * Math.min(1, f / d.poids)));
    scn.jFaut.setAttribute('fill', f !== null && f < d.force ? '#2bb39a' : '#e5484d');
    scn.jFautT.textContent = f === null ? '?' : String(Math.round(f * 10) / 10).replace('.', ',');
  }
  function porteFiche(x, y) {
    var g = E('g', { 'class': 'trou fiche', 'data-id': 'ici', transform: 'translate(' + x + ',' + y + ')' }, gMachine);
    E('rect', { x: -84, y: -62, width: 168, height: 124, rx: 16, 'class': 'anneau' }, g);
    E('text', { 'class': 'quoi', y: 14 }, g, '?');
    scn.trous.ici = { def: d.trous[0], g: g, x: x, y: y };
  }

  /* --- les poulies --- */
  var PR = 28;
  function machinePoulie() {
    var sol = 440;
    E('rect', { x: 30, y: sol, width: W - 60, height: 14, rx: 7, fill: '#0e2630', opacity: 0.6 }, gMachine);
    E('rect', { x: 226, y: 24, width: 310, height: 24, rx: 8, fill: '#9fb7c2', stroke: '#0e2630', 'stroke-width': 3.5 }, gMachine);
    E('path', { d: 'M226 36H150V440M536 36H600', fill: 'none', stroke: '#9fb7c2', 'stroke-width': 12, 'stroke-linejoin': 'round', 'stroke-linecap': 'round', opacity: 0.45 }, gFond);
    scn.rig = E('g', {}, gMachine);
    var r = E('g', { transform: 'translate(800,' + sol + ')' }, gMachine); scn.robot = boulon(r, { gauche: 1, force: d.force, bras: -20 });
    porteFiche(118, 240); jauge(14, 338, 0.8);
    scn.h = 0; scn.tire = 0;
    dessineRig(0);
  }
  function dessineRig(n) {
    var g = scn.rig; vide(g); scn.n = n;
    scn.corde = E('path', { 'class': 'corde' }, g); scn.brin = E('path', { 'class': 'brin' }, g);
    scn.mobiles = E('g', {}, g);
    var haut = 95, fixes = n === 1 ? [378] : n === 2 ? [406] : n === 4 ? [350, 462] : [];
    fixes.forEach(function (x) { E('path', { d: 'M' + x + ' 48V' + haut, stroke: '#0e2630', 'stroke-width': 6 }, g); poulie(g, x, haut, PR); });
    if (n >= 2) (n === 2 ? [322] : [266]).forEach(function (x) { E('circle', { cx: x, cy: 50, r: 7, fill: '#0e2630' }, g); });
    scn.charge = E('g', {}, g); caisse(scn.charge, 112, 92, d.poids);
    majRig();
  }
  function majRig() {                                             // la corde suit la caisse (h = hauteur gagnée) et la main de Boulon
    var n = scn.n, h = scn.h, sol = 440, top = sol - 92 - h, ym = 268 - h, s = '', m = scn.mobiles;
    scn.charge.setAttribute('transform', 'translate(350,' + (sol - h) + ')');
    vide(m);
    if (!n) { scn.corde.setAttribute('d', ''); scn.brin.setAttribute('d', ''); return; }
    function arcBas(x) { return 'A' + PR + ' ' + PR + ' 0 0 0 ' + (x + 2 * PR) + ' ' + ym; }
    function arcHaut(x) { return 'A' + PR + ' ' + PR + ' 0 0 1 ' + (x + 2 * PR) + ' 95'; }
    // le dernier brin passe sur la dernière poulie fixe et descend en biais jusqu'à la main : la tension y est la même
    var cx = n === 1 ? 378 : n === 2 ? 406 : 462, a = (-20 + scn.tire * 1.6) * RAD, hx = 800 - 20 - 42 * Math.cos(a), hy = sol - 64 + 42 * Math.sin(a);
    var dd = Math.hypot(hx - cx, hy - 95), t = Math.atan2(hy - 95, hx - cx) - Math.acos(PR / dd), tx = cx + PR * Math.cos(t), ty = 95 + PR * Math.sin(t);
    var fin = 'V95A' + PR + ' ' + PR + ' 0 0 1 ' + tx.toFixed(1) + ' ' + ty.toFixed(1) + 'L' + hx.toFixed(1) + ' ' + hy.toFixed(1) + 'V' + (sol - 8);
    if (n === 1) s = 'M350 ' + top + fin;
    else if (n === 2) { s = 'M322 50V' + ym + arcBas(322) + fin; poulie(m, 350, ym, PR); E('path', { d: 'M350 ' + ym + 'V' + top, stroke: '#0e2630', 'stroke-width': 6 }, m); }
    else {
      s = 'M266 50V' + ym + arcBas(266) + 'V95' + arcHaut(322) + 'V' + ym + arcBas(378) + fin;
      E('path', { d: 'M294 ' + ym + 'V' + (ym + 44) + 'H406V' + ym + 'M350 ' + (ym + 44) + 'V' + top, fill: 'none', stroke: '#0e2630', 'stroke-width': 6, 'stroke-linejoin': 'round' }, m);
      poulie(m, 294, ym, PR); poulie(m, 406, ym, PR);
    }
    scn.corde.setAttribute('d', s);
    scn.brin.setAttribute('d', 'M' + tx.toFixed(1) + ' ' + ty.toFixed(1) + 'L' + hx.toFixed(1) + ' ' + hy.toFixed(1));
    scn.brin.setAttribute('stroke-dashoffset', (-scn.h * n).toFixed(1));
    E('path', { d: 'M' + (hx - 14).toFixed(1) + ' ' + (sol - 5) + 'q14 -9 28 0', fill: 'none', stroke: '#f3e3bd', 'stroke-width': 5, 'stroke-linecap': 'round' }, m);
  }

  /* --- le plan incliné --- */
  var PX = 790, PH = 120;
  function machinePlan() {
    var sol = 440;
    E('rect', { x: 30, y: sol, width: W - 60, height: 14, rx: 7, fill: '#0e2630', opacity: 0.6 }, gMachine);
    E('rect', { x: PX, y: sol - PH, width: 176, height: PH, rx: 8, fill: '#9fb7c2', stroke: '#0e2630', 'stroke-width': 3.5 }, gMachine);
    E('path', { d: 'M' + (PX + 14) + ' ' + (sol - PH + 22) + 'H' + (PX + 162) + 'M' + (PX + 14) + ' ' + (sol - PH + 44) + 'H' + (PX + 162), stroke: '#0e2630', 'stroke-width': 3, opacity: 0.35 }, gMachine);
    E('path', { d: 'M' + (PX + 150) + ' ' + (sol - PH) + 'v-70', stroke: '#0e2630', 'stroke-width': 5, 'stroke-linecap': 'round' }, gMachine);
    E('path', { d: 'M' + (PX + 150) + ' ' + (sol - PH - 70) + 'l-44 14l44 16z', fill: '#ff7a59', stroke: '#0e2630', 'stroke-width': 3, 'stroke-linejoin': 'round' }, gMachine);
    E('path', { d: 'M' + (PX + 196) + ' ' + sol + 'v-' + PH, stroke: '#fff4dc', 'stroke-width': 3, 'stroke-dasharray': '6 7' }, gMachine);
    E('text', { 'class': 'etiquette', x: PX + 88, y: sol - 16 }, gMachine, 'hauteur 1');
    scn.planche = E('g', {}, gMachine);
    scn.convoi = E('g', {}, gMachine);
    var rb = E('g', { transform: 'translate(-104,0)' }, scn.convoi); scn.robot = boulon(rb, { force: d.force, bras: 0 });
    caisse(scn.convoi, 84, 66, d.poids, true);
    porteFiche(118, 110); jauge(622, 30);
    scn.s = 0; dessinePlanche(null);
  }
  function dessinePlanche(L) {
    var sol = 440, g = scn.planche; vide(g); scn.L = L;
    var base = L ? Math.sqrt(L * L - 1) * PH : 0, fx = PX - base;
    scn.route = L ? [[fx - 150, sol], [fx, sol], [PX, sol - PH], [PX + 96, sol - PH]] : [[250, sol], [250.01, sol]];
    if (L) {
      E('path', { d: 'M' + fx + ' ' + sol + 'L' + PX + ' ' + (sol - PH) + 'V' + sol + 'Z', fill: 'rgba(255,244,220,.1)' }, g);
      E('path', { d: 'M' + (fx - 6) + ' ' + (sol - 2) + 'L' + (PX + 4) + ' ' + (sol - PH - 2), stroke: '#6e4424', 'stroke-width': 17, 'stroke-linecap': 'round' }, g);
      E('path', { d: 'M' + (fx - 6) + ' ' + (sol - 2) + 'L' + (PX + 4) + ' ' + (sol - PH - 2), stroke: '#e0a96d', 'stroke-width': 10, 'stroke-linecap': 'round' }, g);
      var a = Math.atan2(-PH, base) / RAD;
      E('text', { 'class': 'etiquette', x: 0, y: 0, transform: 'translate(' + (fx + base / 2 + 14) + ',' + (sol - PH / 2 + 34) + ') rotate(' + a.toFixed(1) + ')' }, g, 'longueur ' + L);
    }
    poseConvoi();
  }
  function poseConvoi() {                                         // place le chariot et Boulon le long du trajet (s de 0 à 1)
    var R = scn.route, longs = [], tot = 0, i;
    for (i = 1; i < R.length; i++) { longs.push(Math.hypot(R[i][0] - R[i - 1][0], R[i][1] - R[i - 1][1])); tot += longs[i - 1]; }
    var reste = Math.max(0, Math.min(1, scn.s)) * tot, x = R[0][0], y = R[0][1], a = 0;
    for (i = 0; i < longs.length; i++) {
      var ai = Math.atan2(R[i + 1][1] - R[i][1], R[i + 1][0] - R[i][0]) / RAD;
      if (reste <= longs[i] || i === longs.length - 1) {
        var f = longs[i] ? reste / longs[i] : 0; x = R[i][0] + (R[i + 1][0] - R[i][0]) * f; y = R[i][1] + (R[i + 1][1] - R[i][1]) * f; a = ai;
        if (reste < 50 && i > 0) { var av = Math.atan2(R[i][1] - R[i - 1][1], R[i][0] - R[i - 1][0]) / RAD; a = av + (ai - av) * (0.5 + reste / 100); }
        else if (longs[i] - reste < 50 && i < longs.length - 1) { var ap = Math.atan2(R[i + 2][1] - R[i + 1][1], R[i + 2][0] - R[i + 1][0]) / RAD; a = ai + (ap - ai) * (0.5 - (longs[i] - reste) / 100); }
        break;
      }
      reste -= longs[i];
    }
    scn.convoi.setAttribute('transform', 'translate(' + x.toFixed(1) + ',' + y.toFixed(1) + ') rotate(' + a.toFixed(2) + ')');
  }

  /* ------------------------------------------------------------------ les pièces du tiroir */
  function creePieces() {
    pieces = []; pose = {}; choisie = null;
    d.tiroir.forEach(function (def, k) {
      var g = E('g', { 'class': 'piece', 'data-k': k }, gPieces), p = { k: k, def: def, g: g, lieu: null, bas: 0 };
      var dessous = E('g', {}, g), corps = E('g', {}, g);
      if (d.genre === 'roues') { p.r = Sim.rayon(def, d.m); p.w = p.h = 2 * (p.r + 2 * d.m); p.rot = roue(corps, def, p.r, { nombre: age === '7' }); p.etq = corps.querySelector('.etq'); }
      else if (d.genre === 'balance') { var R = def.m > 1 ? 48 : 33; p.w = 2 * R + 8; p.h = 2.1 * R; p.bas = R * 1.02; var b = E('g', { transform: 'translate(0,' + p.bas + ')' }, corps); bete(b, def.m); }
      else if (d.machine === 'levier') { p.w = 90; p.h = 140; p.bas = 70; var rb = E('g', { transform: 'translate(0,70)' }, corps); p.robot = boulon(rb, { force: d.force, bras: 80 }); }
      else { p.w = 160; p.h = 116; fiche(corps, def.v); }
      // l'ombre quand on la tient, le halo quand elle est choisie : deux formes toutes prêtes qu'on montre ou qu'on cache
      if (d.genre === 'roues') { E('circle', { cy: 9, r: p.r + 1.4 * d.m, 'class': 'ombre' }, dessous); E('circle', { r: p.r + 2 * d.m + 5, 'class': 'halo' }, dessous); }
      else { E('ellipse', { cy: p.h / 2 + 2, rx: p.w * 0.42, ry: 9, 'class': 'ombre' }, dessous); E('rect', { x: -p.w / 2 - 6, y: -p.h / 2 - 6, width: p.w + 12, height: p.h + 12, rx: 22, 'class': 'halo' }, dessous); }
      E('rect', { x: -Math.max(p.w, 100) / 2, y: -Math.max(p.h, 100) / 2, width: Math.max(p.w, 100), height: Math.max(p.h, 100), 'class': 'touche' }, g);
      pieces.push(p);
    });
    if (!pieces.length) return;
    // dans le tiroir, les grandes pièces sont rapetissées, mais une plus grande roue reste toujours plus grande
    var n = pieces.length, cols = TW ? (n > 3 ? 2 : 1) : n, rangs = Math.ceil(n / cols), caseW = TW ? (TW - 36) / cols : 1e9, caseH = TW ? (HB - 36) / rangs : TH - 34;
    var hs = pieces.map(function (p) { return Math.max(p.h, TW ? p.w : 0); }), maxH = Math.max.apply(null, hs), minH = Math.min.apply(null, hs), dispo = Math.min(caseW, caseH) - (TW ? 10 : 0), mini = Math.min(minH, 76);
    pieces.forEach(function (p, i) { p.cs = maxH <= dispo ? Math.min(1.5, dispo / maxH) : (maxH === minH ? dispo : mini + (hs[i] - minH) / (maxH - minH) * (dispo - mini)) / hs[i]; });
    if (TW) pieces.forEach(function (p, i) { p.cx = W + 18 + caseW * (i % cols + 0.5); p.cy = 18 + caseH * (Math.floor(i / cols) + 0.5); });
    else {
      var somme = pieces.reduce(function (t, p) { return t + p.w * p.cs + 30; }, 0), f = Math.min(1, (W - 60) / somme), x = (W - somme * f) / 2;
      pieces.forEach(function (p) { p.cs *= f; p.cx = x + (p.w * p.cs + 30 * f) / 2; p.cy = HB + TH / 2; x += p.w * p.cs + 30 * f; });
    }
    pieces.forEach(function (p) { p.x = p.cx; p.y = p.cy; p.s = p.cs; place(p); });
  }
  function fiche(g, v) {                                          // une fiche à glisser : un montage de poulies ou une planche
    E('rect', { x: -78, y: -56, width: 156, height: 112, rx: 14, fill: '#fff4dc', stroke: '#0e2630', 'stroke-width': 3.5 }, g);
    if (d.machine === 'poulie') {
      var pos = v === 1 ? [[0, -22]] : v === 2 ? [[14, -30], [-14, 2]] : [[-34, -30], [22, -30], [-6, 2], [50, 2]];
      E('path', { d: 'M-60 -46H60', stroke: '#0e2630', 'stroke-width': 4, 'stroke-linecap': 'round' }, g);
      pos.forEach(function (q) { E('circle', { cx: q[0], cy: q[1], r: 13, fill: '#ffc93c', stroke: '#cf9210', 'stroke-width': 2.5 }, g); E('circle', { cx: q[0], cy: q[1], r: 3.5, fill: '#16323f' }, g); });
      E('text', { 'class': 'nom', y: 44 }, g, v + (v > 1 ? ' poulies' : ' poulie'));
    } else {
      var b = Math.sqrt(v * v - 1) * 34, x0 = -b / 2;
      E('path', { d: 'M' + x0 + ' 14H' + (x0 + b) + 'V-20Z', fill: '#e8dcc0', stroke: '#0e2630', 'stroke-width': 2.5, 'stroke-linejoin': 'round' }, g);
      E('path', { d: 'M' + x0 + ' 14L' + (x0 + b) + ' -20', stroke: '#b9773f', 'stroke-width': 7, 'stroke-linecap': 'round' }, g);
      E('text', { 'class': 'nom', y: 44 }, g, 'longueur ' + v);
    }
  }
  function place(p) {
    p.g.setAttribute('transform', 'translate(' + p.x.toFixed(1) + ',' + p.y.toFixed(1) + ') scale(' + p.s.toFixed(3) + ')');
    if (p.etq && p.s !== p.sEtq) { p.sEtq = p.s; p.etq.setAttribute('transform', 'scale(' + Math.max(1, 0.8 / p.s).toFixed(3) + ')'); }     // le nombre de dents reste lisible dans le tiroir
  }
  function glisse(p, x, y, s, apres) {
    if (CALME) { p.x = x; p.y = y; p.s = s; place(p); if (apres) apres(); return; }
    var x0 = p.x, y0 = p.y, s0 = p.s, t0 = performance.now();
    p.anim = (p.anim || 0) + 1; var moi = p.anim;
    requestAnimationFrame(function pas(t) {
      if (p.anim !== moi) return;
      var f = Math.min(1, (t - t0) / 200), e = 1 - (1 - f) * (1 - f);
      p.x = x0 + (x - x0) * e; p.y = y0 + (y - y0) * e; p.s = s0 + (s - s0) * e; place(p);
      if (f < 1) requestAnimationFrame(pas); else if (apres) apres();
    });
  }
  function auTiroir(p, doux) {
    if (p.lieu) { delete pose[p.lieu]; p.lieu = null; }
    if (p.g.parentNode !== gPieces) {                              // la pièce quitte la barre : on la remet dans le repère de la scène
      var t = scn.trous[p.ancien]; if (t) { var m = monde(t); p.x = m.x; p.y = m.y - p.bas; }
      gPieces.appendChild(p.g);
    }
    p.g.classList.remove('posee');
    if (doux === false) { p.x = p.cx; p.y = p.cy; p.s = p.cs; place(p); } else glisse(p, p.cx, p.cy, p.cs);
  }
  function auTrou(p, t) {
    pose[t.def.id] = p.k; p.lieu = t.def.id; p.ancien = t.def.id; p.anim = (p.anim || 0) + 1;
    p.g.classList.add('posee');
    if (t.parent) { t.parent.appendChild(p.g); p.x = t.lx; p.y = t.ly - p.bas; }
    else { p.x = t.x; p.y = t.y; }
    p.s = 1; place(p);
  }

  /* ------------------------------------------------------------------ après chaque geste : on recalcule tout */
  function maj(posee) {
    var j = jugement = Sim.juge(d, pose);
    if (d.genre === 'roues') majRoues(j);
    else if (d.genre === 'balance') { scn.cible = Math.abs(j.moment) < 1e-9 ? 0 : (j.moment > 0 ? scn.max : -scn.max); }
    else {
      majJauge(j);
      var ok = j.gagne;
      if (d.machine === 'levier') { scn.cible = ok ? scn.max : -scn.max; scn.force = j.choix !== null && !ok ? performance.now() : 0; }
      else if (d.machine === 'poulie') { scn.h = 0; scn.tire = 0; dessineRig(j.choix || 0); scn.essai = j.choix ? { t: 0, ok: ok } : null; }
      else { scn.s = 0; dessinePlanche(j.choix); scn.essai = j.choix ? { t: 0, ok: ok } : null; }
      if (scn.robot) scn.robot.classList.toggle('effort', j.choix !== null && !ok);
      pieces.forEach(function (p) { if (p.robot) p.robot.classList.toggle('effort', !!p.lieu && !ok); });
      if (j.choix !== null) son(ok ? 'monte' : 'effort');
    }
    Object.keys(scn.trous).forEach(function (id) { scn.trous[id].g.classList.toggle('pris', pose[id] !== undefined); });
    cacheMain(); lance();
    if (posee) apres(posee, j);
    if (j.gagne && !fini) { verrou = true; plusTard(reussi, d.genre === 'roues' ? 1700 : d.genre === 'balance' ? 1500 : 2700); }
  }
  function majRoues(j) {
    var s = j.sim; scn.act = [];
    j.roues.forEach(function (o, i) {
      var el = o.piece !== undefined ? pieces[o.piece] : scn.fixes[o.id];
      if (ang[o.id] === undefined) ang[o.id] = 0;
      var a = { id: o.id, n: o.n, x: o.x, y: o.y, r: o.r, rot: el.rot, g: el.g, w: s.w[i], parent: s.parent[i], bloque: s.bloque[i], moteur: o.moteur };
      if (a.parent >= 0) { var q = j.roues[a.parent]; a.phi = Math.atan2(o.y - q.y, o.x - q.x) / RAD; a.k = q.n / o.n; a.pid = q.id; }
      var vieux = el.g.querySelector(':scope > .sens'); if (vieux) vieux.remove();
      if (a.w && (marche || a.moteur)) fleche(el.g, Math.max(22, o.r * 0.62), a.w);
      el.g.classList.toggle('coince', a.bloque);
      scn.act.push(a);
    });
    pieces.forEach(function (p) { if (!p.lieu) { var v = p.g.querySelector(':scope > .sens'); if (v) v.remove(); p.g.classList.remove('coince'); } });
    scn.ordre = s.ordre; scn.wm = j.wm; scn.wc = j.wc; scn.cibleId = j.cible >= 0 ? j.roues[j.cible].id : null;
    if (scn.gadgetG) {
      scn.gadgetG.classList.toggle('vif', j.tourne && marche);
      scn.gadgetG.classList.toggle('attend', j.cible < 0);
      if (scn.gadgetN) { scn.gadgetN.style.display = j.cible >= 0 ? '' : 'none'; if (j.cible >= 0) scn.gadgetT.textContent = j.roues[j.cible].n; }
    }
    tourM = 0;
    Object.keys(scn.compteurs).forEach(function (id) {
      var o = j.roues.filter(function (x) { return x.id === id; })[0];
      scn.compteurs[id].g.style.display = o ? '' : 'none';
      if (o) { scn.compteurs[id].rap = j.wm ? Math.abs(s.w[j.roues.indexOf(o)] / j.wm) : 0; scn.compteurs[id].g.setAttribute('transform', 'translate(' + o.x + ',' + Math.max(30, o.y - o.r - 2 * d.m - 30) + ')'); }
    });
    scn.tBloque = j.bloque ? performance.now() : 0;
    if (j.bloque && marche) son('coince'); else if (j.tourne && marche && !fini) son('tourne');
  }

  /* ------------------------------------------------------------------ l'animation */
  var avant = 0, vivant = false;
  function image(t) {
    if (!vivant) return;
    var dt = Math.max(0, Math.min(0.05, (t - avant) / 1000)), bouge = false; avant = t;
    if (!d || document.body.getAttribute('data-ecran') !== 'jeu') { vivant = false; return; }      // accueil, écran final : plus rien à animer ici
    if (scn.genre === 'roues') bouge = animeRoues(dt, t);
    else if (scn.barre) bouge = animeBarre(dt, t);
    else if (scn.essai) bouge = animeEssai(dt);
    if (bouge) requestAnimationFrame(image); else vivant = false;                                  // tout est immobile : on ne réveille plus le navigateur 60 fois par seconde
  }
  function lance() { if (!vivant) { vivant = true; avant = performance.now(); requestAnimationFrame(image); } }

  function animeRoues(dt, t) {
    var V = CALME ? (demo ? 108 : 45) : (demo ? 158 : 105);      // degrés par seconde pour la roue du moteur
    if (!scn.act) return false;
    var av = marche ? V * dt : 0, coince = !!scn.tBloque && marche && !CALME && t - scn.tBloque < 2600, bouge = !!demo || coince;
    if (demo && demo.reste !== undefined) { av = Math.min(av, demo.reste); demo.reste -= av; if (demo.reste <= 1e-6 && !demo.fait) { demo.fait = true; plusTard(demo.fin, 500); } }
    tourM += av;
    scn.ordre.forEach(function (i) {
      var a = scn.act[i];
      if (a.bloque) return;
      if (a.parent < 0) ang[a.id] += a.w * av;
      else ang[a.id] = a.phi + 180 + 180 / a.n - a.k * (ang[a.pid] - a.phi);
    });
    scn.act.forEach(function (a) {
      var v = ang[a.id] + (a.bloque && coince ? 2.2 * Math.sin(t / 38) : 0);
      if (a.w && marche) bouge = true;
      v = (Math.round(v * 100) / 100) % 360;
      if (v !== a.vu) { a.vu = v; a.rot.setAttribute('transform', 'rotate(' + v + ')'); }
    });
    if (scn.gadget && scn.cibleId) scn.gadget.setAttribute('transform', 'rotate(' + ang[scn.cibleId].toFixed(2) + ')');
    Object.keys(scn.compteurs).forEach(function (id) {
      var c = scn.compteurs[id], n = Math.floor(tourM * c.rap / 360 + 0.002), txt = n + (n > 1 ? ' tours' : ' tour');
      if (c.txt !== txt) { c.txt = txt; c.t.textContent = txt; if (n) { c.g.classList.remove('top'); void c.g.getBBox(); c.g.classList.add('top'); } }
    });
    return bouge;
  }
  function animeBarre(dt, t) {
    var k = CALME ? 400 : 60, c = CALME ? 40 : 9;
    scn.vit += ((scn.cible - scn.angle) * k - scn.vit * c) * dt; scn.angle += scn.vit * dt;
    if (scn.angle > scn.max) { scn.angle = scn.max; scn.vit *= -0.25; } else if (scn.angle < -scn.max) { scn.angle = -scn.max; scn.vit *= -0.25; }
    var tremble = scn.force && !CALME && t - scn.force < 1300 ? 0.5 * Math.sin(t / 30) + 0.5 : 0;
    var a0 = scn.angle; scn.angle = a0 + tremble; tourneBarre(); scn.angle = a0;
    if (!tremble && Math.abs(scn.cible - scn.angle) < 0.01 && Math.abs(scn.vit) < 0.05) { scn.angle = scn.cible; scn.vit = 0; tourneBarre(); return false; }
    return true;
  }
  function animeEssai(dt) {
    var e = scn.essai; e.t += dt * (CALME ? 3 : 1);
    function doux(x) { x = Math.max(0, Math.min(1, x)); return x * x * (3 - 2 * x); }
    if (d.machine === 'poulie') {
      if (e.ok) { scn.h = 116 * doux((e.t - 0.3) / 2); scn.tire = e.t < 2.3 ? 26 * Math.abs(Math.sin(e.t * 7)) : 0; }
      else { scn.h = e.t < 1.2 ? 2 * Math.abs(Math.sin(e.t * 16)) : 0; scn.tire = e.t < 1.2 ? 8 * Math.abs(Math.sin(e.t * 9)) : 0; }
      tourneBras(scn.robot, -20 + scn.tire * 1.6);
      majRig();
      if (e.t > 2.6) { scn.essai = null; }
    } else {
      var L = scn.route, pied = Math.hypot(L[1][0] - L[0][0], 0), tot = pied + Math.hypot(L[2][0] - L[1][0], L[2][1] - L[1][1]) + (L[3][0] - L[2][0]);
      if (e.ok) scn.s = doux(e.t / 2.4);
      else { var haut = (pied + 0.3 * (tot - pied - 96)) / tot; scn.s = e.t < 1 ? haut * doux(e.t) : haut - (haut - pied / tot * 0.6) * doux((e.t - 1.25) / 0.7) * (e.t > 1.25 ? 1 : 0); }
      poseConvoi();
      if (e.t > 2.6) scn.essai = null;
    }
    return !!scn.essai;
  }

  /* ------------------------------------------------------------------ les aides : expliquer, jamais punir */
  function fois(x) { var r = Math.round(x * 100) / 100; return String(r).replace('.', ','); }
  function apres(p, j) {
    if (j.gagne) { message(age === '4' ? 'Oui ! Ça marche !' : 'Oui ! Regarde bien ce qui se passe…', 'oui'); return; }
    var a = d.aides || {}, petit = age === '4';
    if (d.genre === 'roues') {
      var i = -1; j.roues.forEach(function (o, k) { if (o.id === p.lieu) i = k; });
      var s = j.sim, t = scn.trous[p.lieu].def, libres = d.trous.filter(function (x) { return pose[x.id] === undefined; }).length;
      if (j.bloque) return erreur(a.bloque || 'Tout est coincé ! Ces roues forment une boucle où deux voisines devraient tourner dans le même sens : impossible. Enlève une roue.');
      if (!s.voisins[i].length) {
        if ((t.moteur || t.cible) && d.trous.some(function (x) { return (x.moteur || x.cible) && pose[x.id] === undefined; })) return message('Bien. Pose maintenant l’autre roue : leurs dents doivent se toucher.', '');
        return erreur(petit ? 'Trop petite ! Elle ne touche pas les autres roues.' : 'Cette roue ne touche aucune voisine : pour qu’une roue en entraîne une autre, leurs dents doivent s’emboîter. Essaie une autre taille ou un autre axe.');
      }
      if (j.tourne && (!j.sensOk || !j.rapportOk)) return erreur(aideBut(j));
      if (s.w[i]) return libres ? message(petit ? 'Elle tourne ! Continue.' : 'Elle tourne ! La machine n’est pas encore réparée : continue.', 'oui')
        : erreur(petit ? 'Elle tourne, mais elle ne touche pas la roue d’après.' : 'Cette roue tourne, mais plus loin deux roues ne se touchent pas : la dernière reste immobile.');
      // elle touche une voisine, mais rien ne l'entraîne : ce n'est une erreur que s'il ne reste plus de place pour la relier au moteur
      if (libres) return message(petit ? 'Elle ne tourne pas encore : il manque une roue avant elle.' : 'Elle touche une voisine, mais rien ne la fait tourner encore : relie-la au moteur.', '');
      return erreur(petit ? 'Elle ne touche pas la roue du moteur. Essaie une autre roue.' : 'Cette roue ne touche pas celle qui devrait l’entraîner. Essaie une autre taille.');
    }
    if (d.genre === 'balance') {
      if (!j.tous) return message('Continue : il reste quelqu’un à asseoir.', '');
      var cote = scn.trous[p.lieu].def.d > 0 ? 1 : -1;                 // le côté où l'on vient de l'asseoir
      return erreur((j.moment * cote > 0 ? 'Trop loin ! Ça penche de son côté. Rapproche-le du milieu.' : 'Trop près ! Ça penche de l’autre côté. Éloigne-le du milieu.'));
    }
    var faut = fois(j.faut);
    if (d.machine === 'levier') return erreur('Trop dur ! À ' + j.choix + ' pas du pivot, il faut une force de ' + faut + ' : Boulon n’a que ' + d.force + '. Plus loin du pivot, il faut moins de force.');
    if (d.machine === 'poulie') return erreur(j.choix === 1 ? 'Trop lourd ! Avec une seule poulie, Boulon doit tirer aussi fort que le poids : ' + faut + '. La poulie change seulement le sens.'
      : 'Presque ! Deux brins de corde portent la caisse : chacun porte la moitié, soit ' + faut + '. Boulon n’a que ' + d.force + '.');
    return erreur('Trop raide ! Avec cette planche, il faut une force de ' + faut + ' : Boulon n’a que ' + d.force + '. Une pente plus douce demande moins de force.');
  }
  // ça tourne, mais pas comme demandé : on dit ce qu'on voit (sens, vitesse) et la loi qui permet de corriger
  function aideBut(j) {
    var a = d.aides || {}, nom = d.nom || 'l’hélice', Nom = nom.charAt(0).toUpperCase() + nom.slice(1), but = d.but.rapport, r = j.rapport;
    if (j.rapportOk) return a.sens || 'Ça tourne, mais à l’envers ! Chaque roue inverse le sens de la suivante : compte les roues.';
    var loi = 'Pour aller ' + fois(1 / but) + ' fois moins vite, il lui faut ' + fois(1 / but) + ' fois plus de dents que la roue du moteur.';
    if (!j.sensOk) return Nom + ' tourne à l’envers, et pas à la bonne vitesse. Chaque roue inverse le sens. ' + loi;
    if (Math.abs(r - 1) < 1e-6) return Nom + ' tourne aussi vite que le moteur : sa roue a autant de dents que celle du moteur. ' + loi;
    if (r > 1) return 'Oh là ! ' + Nom + ' tourne ' + fois(r) + ' fois plus vite que le moteur : une grande roue entraîne une plus petite. ' + loi;
    return Nom + ' tourne ' + fois(1 / r) + ' fois moins vite que le moteur : ' + (r < but ? 'c’est trop lent. ' : 'ce n’est pas assez lent. ') + loi;
  }
  function erreur(t) {
    fautes++; son(jugement && jugement.bloque ? 'coince' : 'non'); message(t, 'dit');
    if (fautes >= (age === '4' ? 2 : 3)) plusTard(function () { indice(true); }, age === '4' ? 2600 : 600);
  }
  function indice(auto) {
    if (fini || verrou) return;
    if (d.question) { if (!auto) { son('aide'); message(d.question.indice || d.question.aide, 'dit'); } if (/sens|tours/.test(d.question.type)) montre(); return; }
    son('aide');
    Array.prototype.forEach.call(scene.querySelectorAll('.indice'), function (e) { e.classList.remove('indice'); });
    cacheMain();
    var mal = pieces.filter(function (p) { return p.lieu && d.solution[p.lieu] === undefined || p.lieu && typeof p.def === 'number' && d.tiroir[d.solution[p.lieu]] !== p.def || p.lieu && typeof p.def !== 'number' && d.solution[p.lieu] !== p.k; })[0];
    if (mal) { mal.g.classList.add('indice'); return message(age === '4' ? 'Cette pièce n’est pas à sa place. Enlève-la.' : 'Un coup de pouce : la pièce qui clignote n’est pas à sa place, enlève-la.', 'dit'); }
    var id = Object.keys(d.solution).filter(function (t) { return pose[t] === undefined; })[0]; if (!id) return;
    var def = d.tiroir[d.solution[id]], p = pieces.filter(function (q) { return !q.lieu && (typeof def === 'number' ? q.def === def : q.k === d.solution[id]); })[0];
    if (p) p.g.classList.add('indice'); scn.trous[id].g.classList.add('indice');
    message(age === '4' ? 'Regarde : la pièce qui clignote va ici.' : 'Un coup de pouce : la pièce qui clignote va sur la place qui clignote.', 'dit');
    if (p) montreMain(p, scn.trous[id]);
  }
  // une main qui montre le geste, de la pièce jusqu'à sa place : pour ceux qui ne lisent pas encore (et quand il n'y a pas de voix)
  function cacheMain() { if (scn.main) { scn.main.remove(); scn.main = null; } }
  function montreMain(p, t) {
    cacheMain();
    if (CALME || p.lieu) return;
    var m = monde(t), g = E('g', { 'class': 'main' }, gDessus), h = E('g', { transform: 'rotate(-18)' }, g);
    g.style.setProperty('--x0', p.x.toFixed(0) + 'px'); g.style.setProperty('--y0', p.y.toFixed(0) + 'px');
    g.style.setProperty('--x1', m.x.toFixed(0) + 'px'); g.style.setProperty('--y1', (m.y - p.bas).toFixed(0) + 'px');
    E('rect', { x: -24, y: 36, width: 56, height: 50, rx: 18, fill: '#fff4dc', stroke: '#0e2630', 'stroke-width': 4 }, h);
    E('rect', { x: -11, y: 0, width: 22, height: 62, rx: 11, fill: '#fff4dc', stroke: '#0e2630', 'stroke-width': 4 }, h);
    E('path', { d: 'M-8 40v18M14 46v16M30 52v12', stroke: '#0e2630', 'stroke-width': 3, 'stroke-linecap': 'round', fill: 'none', opacity: 0.5 }, h);
    E('rect', { x: -9, y: 38, width: 18, height: 22, fill: '#fff4dc' }, h);
    g.addEventListener('animationend', function () { if (scn.main === g) cacheMain(); });
    scn.main = g;
  }

  /* ------------------------------------------------------------------ les questions */
  function dessineChoix() {
    var c = $('#choix'), q = d.question; vide(c); c.hidden = !(q && /sens|tours/.test(q.type));
    if (c.hidden) return;
    (q.type === 'sens' ? ['horaire', 'antihoraire'] : q.choix).forEach(function (v) {
      var b = document.createElement('button'); b.type = 'button'; b.className = 'rep'; b.dataset.v = v;
      if (q.type === 'sens') {
        var s = document.createElementNS(NS, 'svg'); s.setAttribute('viewBox', '-34 -34 68 60'); s.setAttribute('aria-hidden', 'true');
        fleche(s, 24, v === 'horaire' ? 1 : -1); b.appendChild(s);
        var l = document.createElement('span'); l.textContent = v === 'horaire' ? 'Comme les aiguilles d’une montre' : 'À l’envers des aiguilles d’une montre'; b.appendChild(l);
        b.setAttribute('aria-label', l.textContent);
      } else b.textContent = v + (v > 1 ? '\u00a0tours' : '\u00a0tour');
      b.addEventListener('click', function () { repond(v, b); });
      c.appendChild(b);
    });
  }
  function montre(fin) {                                          // la machine démarre pour montrer la réponse
    if (d.question.type === 'tours') { ang = {}; demo = { reste: d.question.tours * 360, fin: fin || function () { demo = null; marche = false; maj(null); } }; }
    else if (fin) plusTard(fin, 1900);
    marche = true; maj(null);
  }
  function repond(v, bouton) {
    if (fini || verrou) return;
    var q = d.question, bon = v === q.reponse;
    if (bon) {
      verrou = true; son('tic'); if (bouton) bouton.classList.add('bon');
      if (scn.fixes[v]) scn.fixes[v].g.classList.add('bon');
      message(age === '4' ? 'Oui !' : 'Oui ! Vérifions avec la machine…', 'oui');
      if (/rapide|lente/.test(q.type)) plusTard(reussi, 900); else montre(reussi);
      return;
    }
    fautes++; son('non'); if (bouton) bouton.classList.add('non');
    if (scn.fixes[v]) { scn.fixes[v].g.classList.add('non'); plusTard(function () { scn.fixes[v].g.classList.remove('non'); }, 900); }
    message(q.aide, 'dit');
    if (/sens|tours/.test(q.type) && (age === '4' || fautes >= 2)) montre();
  }

  /* ------------------------------------------------------------------ les gestes : glisser, ou toucher puis toucher */
  function point(ev, m) { var p = new DOMPoint(ev.clientX, ev.clientY).matrixTransform(m || scene.getScreenCTM().inverse()); return { x: p.x, y: p.y }; }
  function trouPres(pt, p) {
    var ids = Object.keys(scn.trous), best = null, bd = 1e9;
    ids.forEach(function (id) { var m = monde(scn.trous[id]), dd = Math.hypot(m.x - pt.x, m.y - (pt.y + (p ? p.bas : 0))); if (dd < bd) { bd = dd; best = scn.trous[id]; } });
    if (!best) return null;
    if (ids.length === 1) return pt.y < HB + 10 && pt.x < W + 10 ? best : null;
    return bd < 95 ? best : null;
  }
  function vise(t) { Object.keys(scn.trous).forEach(function (id) { scn.trous[id].g.classList.toggle('vise', scn.trous[id] === t); }); }
  function tente(p, t) {                                          // essaie de poser la pièce p à la place t
    var occupant = pieces.filter(function (q) { return q.lieu === t.def.id && q !== p; })[0];
    if (occupant) auTiroir(occupant);
    if (d.genre === 'roues') {
      var essai = {}, k; for (k in pose) essai[k] = pose[k]; essai[t.def.id] = p.k;
      var j = Sim.juge(d, essai);
      if (j.sim.chevauche.length) {
        fautes++; son('non'); auTiroir(p); p.g.classList.add('refus'); plusTard(function () { p.g.classList.remove('refus'); }, 600);
        message(age === '4' ? 'Trop grande ! Elle ne rentre pas, elle cogne sa voisine.' : 'Pas la place ! Cette roue est trop grande ici : elle cognerait sa voisine.', 'dit');
        if (occupant) maj(null);
        if (fautes >= (age === '4' ? 2 : 3)) plusTard(function () { indice(true); }, age === '4' ? 2600 : 600);
        return;
      }
    }
    Array.prototype.forEach.call(scene.querySelectorAll('.indice'), function (e) { e.classList.remove('indice'); });
    auTrou(p, t); son('pose'); maj(p);
  }
  function choisit(p) {
    if (choisie) choisie.g.classList.remove('choisie');
    choisie = p; if (p) p.g.classList.add('choisie');
  }
  scene.addEventListener('pointerdown', function (ev) {
    if (fini || verrou || geste || performance.now() < gele) return;          // un seul doigt à la fois ; rien juste après un changement de défi
    audio(); cacheMain();
    var e = ev.target.closest('.piece'), tr = ev.target.closest('.trou'), rf = ev.target.closest('.roue-fixe.reponse');
    if (e && choisie && choisie !== pieces[+e.dataset.k] && pieces[+e.dataset.k].lieu) {      // une pièce choisie, et on touche une roue déjà posée : on vise la place sous le doigt
      var tp = trouPres(point(ev), null), ch = choisie;
      if (tp) { choisit(null); tente(ch, tp); }
    } else if (e) {
      var m = scene.getScreenCTM().inverse(), p = pieces[+e.dataset.k], pt = point(ev, m);
      geste = { p: p, id: ev.pointerId, x0: ev.clientX, y0: ev.clientY, bouge: false, pt: pt, m: m };
      try { scene.setPointerCapture(ev.pointerId); } catch (x) { /* souris de test */ }
      ev.preventDefault();
    } else if (choisie) {                                                       // une pièce est choisie : la place touchée, ou la plus proche du doigt
      var t = tr ? scn.trous[tr.dataset.id] : trouPres(point(ev), null);
      if (t) { var c = choisie; choisit(null); tente(c, t); }
    }
    else if (rf) repond(rf.dataset.id, null);
  });
  scene.addEventListener('pointermove', function (ev) {
    if (!geste || ev.pointerId !== geste.id) return;
    var p = geste.p;
    if (!geste.bouge) {
      if (Math.hypot(ev.clientX - geste.x0, ev.clientY - geste.y0) < 9) return;
      geste.bouge = true; choisit(null); son('prend');
      var m = null;
      if (p.lieu) { m = monde(scn.trous[p.lieu]); auTiroir(p, false); p.x = m.x; p.y = m.y - p.bas; p.s = 1; maj(null); }
      p.anim = (p.anim || 0) + 1; geste.dx = p.x - geste.pt.x; geste.dy = p.y - geste.pt.y;
      gPieces.appendChild(p.g); p.g.classList.add('tenue');
    }
    var pt = point(ev, geste.m);
    geste.dx *= 0.8; geste.dy *= 0.8;                             // la pièce vient se centrer sous le doigt
    p.x = pt.x + geste.dx; p.y = pt.y + geste.dy - (ev.pointerType === 'touch' ? 26 : 0); p.s += (1 - p.s) * 0.3; place(p);
    vise(trouPres({ x: p.x, y: p.y }, p));
  });
  function lache(ev) {
    if (!geste || (ev && ev.pointerId !== geste.id)) return;
    var g = geste, p = g.p, annule = !ev || ev.type !== 'pointerup'; geste = null; p.g.classList.remove('tenue'); vise(null);
    try { scene.releasePointerCapture(g.id); } catch (x) { /* déjà relâché */ }
    if (annule && !g.bouge) return;                               // geste annulé avant d'avoir bougé : il ne s'est rien passé
    if (!g.bouge) {                                               // un simple toucher
      if (p.lieu) { son('retour'); auTiroir(p); maj(null); return; }
      var libres = Object.keys(scn.trous).filter(function (id) { return pose[id] === undefined; });
      if (libres.length === 1 || Object.keys(scn.trous).length === 1) { tente(p, scn.trous[libres[0] || Object.keys(scn.trous)[0]]); return; }
      if (choisie === p) choisit(null); else { choisit(p); son('prend'); message(age === '4' ? 'Touche maintenant l’endroit où la poser.' : 'Touche maintenant la place où la poser (ou fais-la glisser).', ''); }
      return;
    }
    var t = annule ? null : trouPres({ x: p.x, y: p.y }, p);
    if (t) tente(p, t); else { son('retour'); auTiroir(p); }
  }
  scene.addEventListener('pointerup', lache);
  scene.addEventListener('pointercancel', lache);
  scene.addEventListener('lostpointercapture', lache);            // le doigt nous a échappé (geste du système, fenêtre qui change) : la pièce rentre au tiroir
  window.addEventListener('blur', function () { lache(null); });

  /* ------------------------------------------------------------------ le déroulement */
  function ecran(q) {
    document.body.setAttribute('data-ecran', q);
    $('#accueil').hidden = q !== 'accueil'; $('#jeu').hidden = q === 'accueil'; $('#final').hidden = q !== 'final'; $('#maison').hidden = q === 'accueil';
  }
  function dessineEtapes() {
    var c = $('#etapes'), liste = Defis[age], premier = 0; vide(c);
    while (premier < liste.length && memo.fait[age][premier]) premier++;
    liste.forEach(function (def, k) {
      var b = document.createElement('button'); b.type = 'button'; b.className = 'etape' + (memo.fait[age][k] ? ' on' : '') + (k === num ? ' ici' : '');
      b.disabled = k > premier; b.setAttribute('aria-label', 'Défi ' + (k + 1) + (memo.fait[age][k] ? ', réussi' : ''));
      if (k === num) b.setAttribute('aria-current', 'step');
      var s = document.createElementNS(NS, 'svg'); s.setAttribute('viewBox', '-20 -20 40 40'); s.setAttribute('aria-hidden', 'true');
      E('path', { d: cheminRoue(8, 13.5) }, s); E('circle', { r: 5 }, s); b.appendChild(s);
      b.addEventListener('click', function () { if (k !== num && !geste) { son('tic'); charge(k); } });
      c.appendChild(b);
    });
  }
  function charge(n, garder) {                                    // garder : le même défi, présenté pareil (bouton « recommencer »)
    toutArreter();
    var def = Defis[age][n], cle = age + '-' + n, c, essais = 0;
    if (garder && tirage && tirage.cle === cle) c = tirage.c;
    else do { c = Defis.tirer(def); } while (++essais < 8 && dernier[cle] === c.v + '/' + c.miroir + '/' + c.sens);       // jamais deux fois de suite la même présentation
    tirage = { cle: cle, c: c }; dernier[cle] = c.v + '/' + c.miroir + '/' + c.sens;
    num = n; d = Defis.lire(def, c);
    fautes = 0; fini = false; verrou = false; demo = null; geste = null; ang = {}; tourM = 0;
    gele = performance.now() + 250;
    marche = !(d.question && /sens|tours/.test(d.question.type));
    $('#bandeau').hidden = true;
    $('#num').textContent = (n + 1) + '/' + Defis[age].length; $('#titre').textContent = typo(d.titre);
    ecran('jeu'); dessineEtapes(); dessineChoix(); dessineScene();
    message(d.consigne, '');
    lance();
    // le tout premier défi des petits : une main montre le geste, tant que rien n'est posé
    if (age === '4' && n === 0 && pieces.length === 1) (function montrer(ms) {
      plusTard(function () { if (!fini && !verrou && !geste && !pieces[0].lieu) { montreMain(pieces[0], scn.trous[d.trous[0].id]); montrer(9000); } }, ms);
    })(1400);
  }
  function reussi() {
    if (fini) return;
    fini = true; verrou = true;
    memo.fait[age][num] = 1; garde(); dessineEtapes();
    son('bravo');
    var r = scene.getBoundingClientRect(); confettis(r.left + r.width / 2, r.top + r.height * 0.35, 70);
    var m = $('#medaille'); vide(m); E('path', { d: cheminRoue(10, 20), fill: '#ffc93c', stroke: '#cf9210', 'stroke-width': 2.5, 'stroke-linejoin': 'round' }, m);
    E('path', { d: 'M-9 0l6 7 12-13', fill: 'none', stroke: '#16323f', 'stroke-width': 5, 'stroke-linecap': 'round', 'stroke-linejoin': 'round' }, m);
    // ce qu'il faut retenir, avec les nombres de ce que l'enfant vient de faire
    var lecon = d.bravos && jugement && d.bravos[jugement.choix] || d.bravo;
    if (jugement && jugement.choix) lecon = lecon.replace(/\{n\}/g, Math.abs(jugement.choix));
    $('#lecon').textContent = typo(lecon);
    $('#suivant').firstChild.textContent = num + 1 < Defis[age].length ? 'Défi suivant ' : 'Terminer ';
    $('#bandeau').hidden = false; $('#choix').hidden = true; tBandeau = performance.now();
    $('#consigne').textContent = typo('Bravo !'); $('#consigne').className = 'oui';
    if (age === '4') dire('Bravo ! ' + lecon);
    consigneDite = lecon;
    try { $('#suivant').focus({ preventScroll: true }); } catch (x) { /* vieux navigateur */ }
  }
  var tFeux = [];
  function final() {
    toutArreter(); ecran('final'); son('fin'); lache(null);
    $('#mot-fin').textContent = typo(age === '4' ? 'Les roues se touchent, se poussent et tournent : tu es un vrai mécano !'
      : 'Sens, vitesse, levier, poulies, plan incliné : tu connais les secrets des machines simples.');
    var adresse = '', j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2);
    // un paquet de Cartes des sciences par âge et par jour : la raison empêche d'en regagner en boucle
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age, 'engrenages-' + age + '-' + jour) || ''; } catch (x) { adresse = ''; }
    var lien = $('#paquet'); lien.hidden = !adresse; if (adresse) lien.href = adresse;
    tFeux.forEach(clearTimeout); tFeux = [];
    for (var k = 0; k < 8; k++) tFeux.push(setTimeout(function () {
      if (document.body.getAttribute('data-ecran') === 'final') confettis(innerWidth * (0.15 + Math.random() * 0.7), innerHeight * (0.15 + Math.random() * 0.3), 50);
    }, 200 + k * 600));
    if (age === '4') dire('Bravo ! Toutes les machines sont réparées !');
  }
  function accueil() { toutArreter(); lache(null); vivant = false; d = null; tirage = null; ecran('accueil'); }
  // le bouton « retour » du navigateur, en pleine partie, ramène à l'accueil du jeu au lieu de quitter le jeu
  function quitte() {
    try { if (history.state && history.state.atelier) { history.back(); return; } } catch (x) { /* pas d'historique */ }
    accueil();
  }
  window.addEventListener('popstate', function () { if (document.body.getAttribute('data-ecran') !== 'accueil') accueil(); });
  try { if (history.state && history.state.atelier) history.replaceState(null, ''); } catch (x) { /* pas d'historique */ }
  function commence(a) {
    if (document.body.getAttribute('data-ecran') !== 'accueil') return;        // deuxième toucher d'un double toucher
    try { if (!(history.state && history.state.atelier)) history.pushState({ atelier: 1 }, ''); } catch (x) { /* pas d'historique */ }
    age = a; document.body.setAttribute('data-age', a);
    var n = 0, liste = Defis[a]; while (n < liste.length && memo.fait[a][n]) n++;
    charge(n >= liste.length ? 0 : n);
  }

  /* ------------------------------------------------------------------ le décor de l'atelier et l'accueil */
  function decor() {
    var s = $('#decor'), k;
    var defs = E('defs', {}, s), g = E('linearGradient', { id: 'mur', x1: 0, y1: 0, x2: 0, y2: 1 }, defs);
    E('stop', { offset: 0, 'stop-color': '#1d4d57' }, g); E('stop', { offset: 1, 'stop-color': '#123039' }, g);
    var l = E('radialGradient', { id: 'lueur', cx: 0.5, cy: 0, r: 1 }, defs);
    E('stop', { offset: 0, 'stop-color': '#ffe08a', 'stop-opacity': 0.5 }, l); E('stop', { offset: 1, 'stop-color': '#ffe08a', 'stop-opacity': 0 }, l);
    E('rect', { width: 1200, height: 800, fill: 'url(#mur)' }, s);
    for (k = 0; k < 9; k++) E('path', { d: 'M' + (k * 150 - 20) + ' 0V640', stroke: '#0f2a32', 'stroke-width': 3, opacity: 0.5 }, s);
    function grande(x, y, n, r, duree, sens) {                 // les grandes roues du mur, qui tournent tout doucement (et à l'endroit)
      // si lentes qu'une dizaine de petits pas par seconde suffit : six fois moins d'images à redessiner qu'en continu
      var gg = E('g', { transform: 'translate(' + x + ',' + y + ')', opacity: 0.5 }, s), rr = E('g', { 'class': 'lente', style: 'animation-duration:' + duree + 's;animation-timing-function:steps(' + duree * 10 + ');animation-direction:' + (sens > 0 ? 'normal' : 'reverse') }, gg);
      E('path', { d: cheminRoue(n, r), fill: '#2b6470', stroke: '#0f2a32', 'stroke-width': 4, 'stroke-linejoin': 'round' }, rr);
      E('circle', { r: r * 0.62, fill: '#1d4d57', stroke: '#0f2a32', 'stroke-width': 4 }, rr);
      for (var i = 0; i < 4; i++) E('rect', { x: -r * 0.08, y: -r * 0.62, width: r * 0.16, height: r * 1.24, fill: '#2b6470', stroke: '#0f2a32', 'stroke-width': 3, transform: 'rotate(' + i * 45 + ')' }, rr);
      E('circle', { r: r * 0.16, fill: '#0f2a32' }, rr);
    }
    grande(1050, 150, 24, 150, 96, 1); grande(1050 - 225, 150, 12, 75, 48, -1); grande(110, 560, 20, 130, 80, -1);
    // une étagère, des bocaux, des outils
    E('rect', { x: 60, y: 250, width: 330, height: 16, rx: 6, fill: '#b9773f', stroke: '#0f2a32', 'stroke-width': 3 }, s);
    [[90, '#ff7a59'], [150, '#3fd0a8'], [210, '#ffc93c']].forEach(function (b) {
      E('rect', { x: b[0], y: 190, width: 44, height: 60, rx: 9, fill: 'rgba(255,244,220,.2)', stroke: '#fff4dc', 'stroke-width': 3 }, s);
      E('rect', { x: b[0] + 4, y: 218, width: 36, height: 28, rx: 6, fill: b[1], opacity: 0.85 }, s); E('rect', { x: b[0] - 2, y: 182, width: 48, height: 11, rx: 4, fill: '#0f2a32' }, s);
    });
    E('path', { d: 'M300 250v-58h18l14 14-14 14h-6v30z', fill: '#9fb7c2', stroke: '#0f2a32', 'stroke-width': 3, 'stroke-linejoin': 'round' }, s);
    E('path', { d: 'M350 250v-70M340 180h20', stroke: '#ffc93c', 'stroke-width': 8, 'stroke-linecap': 'round' }, s);
    // la lampe et l'établi
    E('path', { d: 'M600 0v70', stroke: '#0f2a32', 'stroke-width': 5 }, s);
    E('path', { d: 'M600 96L340 800H860Z', fill: 'url(#lueur)' }, s);
    E('path', { d: 'M548 110q52 -70 104 0z', fill: '#ff7a59', stroke: '#0f2a32', 'stroke-width': 4, 'stroke-linejoin': 'round' }, s); E('circle', { cx: 600, cy: 114, r: 13, fill: '#ffe08a' }, s);
    E('rect', { x: 0, y: 640, width: 1200, height: 160, fill: '#8f5a2e' }, s); E('rect', { x: 0, y: 628, width: 1200, height: 26, fill: '#c98a55', stroke: '#0f2a32', 'stroke-width': 4 }, s);
    for (k = 0; k < 7; k++) E('path', { d: 'M' + (k * 190 + 40) + ' 690q70 -10 140 0', fill: 'none', stroke: '#7a4a24', 'stroke-width': 4, 'stroke-linecap': 'round' }, s);
    var rb = E('g', { 'class': 'mascotte', transform: 'translate(1040,640) scale(1.7)' }, s); boulon(rb, { gauche: 1, bras: -62 });
  }
  function vignettes() {
    function chaine(svg, liste, m, x, y) {                        // des roues qui s'engrènent vraiment, animées en CSS au bon rapport
      var prec = null;
      liste.forEach(function (n, k) {
        var r = n * m, o = { n: n, r: r, x: prec ? prec.x + prec.r + r : x, y: y, w: prec ? -prec.w * prec.n / n : 1 };
        o.a0 = prec ? 180 + 180 / n - (prec.n / n) * prec.a0 : 0;
        var g = E('g', { transform: 'translate(' + o.x + ',' + o.y + ') rotate(' + o.a0.toFixed(2) + ')' }, svg);
        var t = E('g', { 'class': 'lente', style: 'animation-duration:' + (0.6 * n).toFixed(1) + 's;animation-timing-function:steps(' + 18 * n + ');animation-direction:' + (o.w > 0 ? 'normal' : 'reverse') }, g);      // 30 pas par seconde
        roue(t, n, r, { moteur: k === 0 });
        prec = o;
      });
    }
    chaine(document.querySelector('[data-dessin="petit"]'), [20, 15], 2.1, 88, 56);
    chaine(document.querySelector('[data-dessin="grand"]'), [10, 20, 15, 10], 1.85, 37, 56);
  }

  /* ------------------------------------------------------------------ branchements */
  decor(); vignettes(); taille();
  window.addEventListener('resize', function () { taille(); if (d && document.body.getAttribute('data-ecran') === 'jeu') redessine(); });
  var tRedim = 0;
  function redessine() {                                          // la fenêtre change de forme : on redessine en gardant les pièces posées
    clearTimeout(tRedim);
    tRedim = setTimeout(function () {
      if (!d || geste) return;
      var ft = d.tiroir.length ? formeTiroir() : { w: 0, h: 0 }; if (ft.h === TH && ft.w === TW) return;
      var garde2 = {}, k; for (k in pose) garde2[k] = pose[k];
      dessineScene();
      Object.keys(garde2).forEach(function (id) { auTrou(pieces[garde2[id]], scn.trous[id]); });
      maj(null);
    }, 150);
  }
  if (window.speechSynthesis) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (x) { /* pas de voix */ } }
  window.addEventListener('pagehide', chut);
  // onglet caché, tablette en veille : on se tait, on lâche la pièce tenue ; au retour, l'animation reprend d'elle-même
  document.addEventListener('visibilitychange', function () {
    if (document.hidden) { chut(); lache(null); try { if (ac && ac.state === 'running') ac.suspend(); } catch (x) { /* tant pis */ } }
    else if (d) lance();
  });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { audio(); son('tic'); commence(b.dataset.age); }); });
  $('#maison').addEventListener('click', function () { son('tic'); quitte(); });
  var bs = $('#son');
  function majSon() { bs.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); bs.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  bs.addEventListener('click', function () {
    memo.muet = !memo.muet; garde(); majSon();
    if (memo.muet) chut(); else { audio(); son('tic'); }
  });
  majSon();
  $('#redire').addEventListener('click', function () { audio(); son('tic'); if (consigneDite) dire(consigneDite); });
  $('#coup-de-pouce').addEventListener('click', function () { audio(); indice(false); });
  $('#refaire').addEventListener('click', function () { if (geste) return; son('tic'); charge(num, true); });
  $('#suivant').addEventListener('click', function () {
    if (!fini || performance.now() - tBandeau < 400) return;        // le bandeau vient d'apparaître sous le doigt : on laisse le temps de le voir
    son('tic'); if (num + 1 < Defis[age].length) charge(num + 1); else final();
  });
  $('#rejouer').addEventListener('click', function () { son('tic'); charge(0); });
  $('#changer').addEventListener('click', function () { son('tic'); quitte(); });

  // pour les essais automatiques (Playwright) : l'état du jeu, sans rien pouvoir changer
  window.__atelier = { etat: function () {
    return { age: age, num: num, fini: fini, verrou: verrou, fautes: fautes, pose: JSON.parse(JSON.stringify(pose)), solution: d && d.solution, question: d && d.question,
      reponse: d && d.question ? d.question.reponse : undefined, defi: d && JSON.parse(JSON.stringify(d)), anime: vivant,
      trous: Object.keys(scn.trous || {}).map(function (id) { var m = monde(scn.trous[id]); return { id: id, x: m.x, y: m.y }; }),
      pieces: pieces.map(function (p) { return { k: p.k, def: p.def, lieu: p.lieu, x: p.x, y: p.y }; }) };
  } };
})();
