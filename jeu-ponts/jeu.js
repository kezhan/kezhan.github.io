// Les bâtisseurs de ponts : le jeu. La physique est dans physique.js, les chantiers dans chantiers.js, les dessins
// dans dessin.js. Ici : les écrans, le doigt et la souris, les sons, et un contrôleur par sorte de chantier
// (planche, pile, bascule pour les 4 ans ; pont et balance pour les 7 ans). Rien ne sort du navigateur :
// la progression est gardée dans localStorage, c'est tout.
(function () {
  'use strict';
  var P = window.Physique, D = window.Dessin, CH = window.Chantiers, C = D.C;
  var $ = function (id) { return document.getElementById(id); };
  var cv = $('scene'), ctx = cv.getContext('2d');
  var arriere = document.createElement('canvas'), avant = document.createElement('canvas');
  var BARGE_Y = 598;                 // la hauteur de l'établi ; plus bas quand l'écran est debout (ouvrir)
  var V = { s: 1, ox: 0, oy: 0, gauche: 0, droite: P.L, haut: 0 }, V0 = { s: 1, ox: 0, oy: 0, gauche: 0, droite: P.L, haut: 0 }, dpr = 1;
  var calme = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var T = 0, jeu = null, age = null, index = 0, fete = null, parts = [], minuteries = [], secousse = 0;
  var hyp = Math.hypot, PI = Math.PI;
  function lerp(a, b, u) { return a + (b - a) * u; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function doux(u) { u = borne(u, 0, 1); return u * u * (3 - 2 * u); }

  // ---------- le niveau suit l'enfant (joueurs/joueurs.js) ----------
  // un niveau par chantier ; sans joueur choisi, chaque porte garde sa série
  var SERIES = ['4', '7', '9'], JR = window.Joueurs, ouvertes = {};
  var NIVEAUX = { 4: [3, 3.3, 3.6, 3.9, 4.2, 4.5, 4.8, 5.1, 5.4, 5.7], 7: [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.1, 8.4, 8.7], 9: [8.8, 9.3, 9.8, 10.3, 10.8, 11.2, 11.7, 12.2, 12.7, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo[a].faits.indexOf(CH[a].length - 1) >= 0; }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && memo[9].faits.length) ? '9' : p; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) ouvertes[porte] = JR.avance(porte === '4' ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return borne((ouvertes[porte] || 0) - (a === '9' ? 10 : 0), 0, 9);
  }
  function avis(juste) { if (index !== 'libre' && joueur() && memo[age].faits.indexOf(index) < 0) JR.resultat(!!juste); }      // un chantier déjà réussi ne compte pas deux fois
  function majSeries() {
    var i = SERIES.indexOf(age);
    $('plusFacile').hidden = i < 1;
    $('plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || memo[9].faits.length || cran() >= 8.8);
  }

  // ---------- mémoire locale ----------
  var memo = { son: true, 4: { faits: [] }, 7: { faits: [], record: 0 }, 9: { faits: [] } };
  try {      // on ne reprend d'une sauvegarde que ce qui a la bonne forme : une mémoire abîmée ne doit jamais bloquer le jeu
    var lu = JSON.parse(localStorage.getItem('ponts-progres') || 'null');
    if (lu && typeof lu === 'object') {
      if (typeof lu.son === 'boolean') memo.son = lu.son;
      SERIES.forEach(function (a) {
        var f = lu[a] && lu[a].faits, n = CH[a].length;
        if (Array.isArray(f)) memo[a].faits = f.filter(function (i, k) { return typeof i === 'number' && i >= 0 && i < n && Math.floor(i) === i && f.indexOf(i) === k; });
      });
      if (lu[7] && typeof lu[7].record === 'number' && lu[7].record > 0) memo[7].record = Math.min(12, Math.floor(lu[7].record));
    }
  } catch (e) {}
  function garder() { try { localStorage.setItem('ponts-progres', JSON.stringify(memo)); } catch (e) {} }

  // ---------- sons (Web Audio, rien à télécharger) ----------
  var son = (function () {
    var ac = null;
    document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    function audio() {
      if (!memo.son) return null;
      if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
      if (ac.state === 'suspended') ac.resume();
      return ac;
    }
    function note(f, d, o) {
      var a = audio(); if (!a) return; o = o || {};
      var t = a.currentTime + (o.quand || 0), osc = a.createOscillator(), g = a.createGain();
      osc.type = o.type || 'sine'; osc.frequency.setValueAtTime(f, t); if (o.vers) osc.frequency.exponentialRampToValueAtTime(o.vers, t + d);
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(o.vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      osc.connect(g); g.connect(a.destination); osc.start(t); osc.stop(t + d + 0.05);
    }
    function bruit(d, o) {
      var a = audio(); if (!a) return; o = o || {};
      var n = Math.floor(a.sampleRate * d), buf = a.createBuffer(1, n, a.sampleRate), x = buf.getChannelData(0), i;
      for (i = 0; i < n; i++) x[i] = Math.random() * 2 - 1;
      var src = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(), t = a.currentTime + (o.quand || 0);
      src.buffer = buf; fl.type = o.filtre || 'lowpass'; fl.frequency.setValueAtTime(o.f || 800, t); if (o.vers) fl.frequency.exponentialRampToValueAtTime(o.vers, t + d);
      g.gain.setValueAtTime(o.vol || 0.2, t); g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      src.connect(fl); fl.connect(g); g.connect(a.destination); src.start(t);
    }
    return {
      reveil: audio,
      pop: function () { note(520, 0.09, { vers: 880, vol: 0.1 }); },
      toc: function () { note(190, 0.1, { type: 'triangle', vers: 110, vol: 0.2 }); bruit(0.05, { f: 1800, vol: 0.12 }); },
      boing: function () { note(300, 0.32, { vers: 120, type: 'triangle', vol: 0.16 }); note(450, 0.2, { vers: 240, vol: 0.06, quand: 0.05 }); },
      plouf: function (gros) { bruit(0.5, { f: 1400, vers: 180, vol: 0.3 }); note(260, 0.3, { vers: 60, vol: 0.14 }); if (gros > 6) bruit(0.7, { f: 500, vers: 90, vol: 0.25, quand: 0.05 }); },
      crac: function () { bruit(0.16, { filtre: 'highpass', f: 900, vol: 0.32 }); note(140, 0.14, { type: 'square', vers: 60, vol: 0.1 }); },
      grince: function () { note(210, 0.16, { type: 'sawtooth', vers: 260, vol: 0.03 }); },
      pas: function () { note(700, 0.03, { type: 'triangle', vol: 0.03 }); },
      klaxon: function () { note(440, 0.13, { type: 'square', vol: 0.05 }); note(554, 0.2, { type: 'square', vol: 0.05, quand: 0.15 }); },
      rire: function () { for (var i = 0; i < 4; i++) note(620 + (i % 2) * 120, 0.08, { quand: i * 0.09, vol: 0.07, type: 'triangle' }); },
      bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.3, { quand: i * 0.11, vol: 0.13, type: 'triangle' }); }); note(1568, 0.6, { quand: 0.6, vol: 0.08 }); },
      fanfare: function () { [392, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, 0.26, { quand: i * 0.16, vol: 0.13, type: 'triangle' }); note(f / 2, 0.26, { quand: i * 0.16, vol: 0.07 }); }); }
    };
  })();
  function parler(texte) {
    if (!memo.son || !window.speechSynthesis || !texte) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) {}
  }
  // à 4 ans on ne lit pas : chaque écran dit ce qui est écrit et le bouton à toucher ; #redire le répète
  var annonce = '';
  function annoncer(texte, delai) {
    annonce = age === '4' ? texte : ''; $('redire').hidden = age !== '4' || !window.speechSynthesis;
    if (annonce) apres(delai, function () { if (annonce === texte) parler(texte); });
  }
  // l'aide dite aux 4 ans après une erreur : pourquoi ça n'a pas marché, et quoi essayer
  function aider(texte) { if (age === '4' && document.body.dataset.ecran === 'jeu') parler(texte); }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) {} }

  // ---------- la vue ----------
  function debout() { return window.innerHeight > window.innerWidth * 1.05; }
  function tailler() {
    var w = window.innerWidth, h = window.innerHeight;
    dpr = Math.max(1, Math.min(2, window.devicePixelRatio || 1) * FINESSES[finesse]);
    if (debout()) {
      // écran debout : le chantier prend toute la largeur utile, un peu au-dessus du milieu ; dessous, la rivière est profonde jusqu'en bas
      var sc = jeu && jeu.sc, b = jeu && jeu.barge, g = sc ? sc.xG - (jeu.g ? 178 : 128) : 0, d = sc ? sc.maison + 50 : P.L, milieu, sol = h * 0.46;
      if (b) { g = Math.min(g, b.x - 10); d = Math.max(d, b.x + b.l + 10); }
      if (jeu && jeu.niv.cables) { g = Math.min(g, 410); d = Math.max(d, 790); }
      milieu = (g + d) / 2; V.s = Math.min(w / (d - g), h * 0.5 / (BARGE_Y + 110 - P.SOL), h / 760);
      V.ox = w / 2 - milieu * V.s; V.oy = sol - P.SOL * V.s; V0.s = V.s * 1.45; V0.ox = w / 2 - P.L / 2 * V0.s; V0.oy = sol - 384 * V0.s;
    } else {
      // le ciel garde toujours la même échelle ; le chantier, lui, est vu de plus près quand il est petit
      var bas = BARGE_Y > 600 ? BARGE_Y + 102 : 700;      // commencé debout, puis l'écran tourné : tout reste visible
      [V0, V].forEach(function (v) { v.s = Math.min(w / P.L, h / bas) * (v === V && jeu && jeu.zoom && bas === 700 ? jeu.zoom : 1); v.ox = w / 2 - P.L / 2 * v.s; v.oy = h - bas * v.s; });
    }
    [V0, V].forEach(function (v) { v.gauche = -v.ox / v.s; v.droite = (w - v.ox) / v.s; v.haut = -v.oy / v.s; });
    P.H = Math.max(700, (h - V.oy) / V.s, (h - V0.oy) / V0.s);
    [cv, arriere, avant].forEach(function (k) { k.width = Math.round(w * dpr); k.height = Math.round(h * dpr); });
    peindreFond();
  }
  // La finesse du dessin : sur un écran très fin, la toile compte quatre fois plus de points à peindre. Si la tablette
  // n'arrive pas à suivre (moins de 40 images par seconde pendant une seconde), on peint moins fin : le mouvement compte plus.
  var FINESSES = [1, 0.75, 0.5], finesse = 0, lentes = [];
  try { finesse = Math.min(2, Math.max(0, parseInt(sessionStorage.getItem('ponts-finesse'), 10) || 0)); } catch (e) { /* pas de mémoire : on mesurera de nouveau */ }
  function surveiller(ms) {
    if (ms > 250) { lentes.length = 0; return; }          // un retour d'onglet, pas une image lente
    lentes.push(ms); if (lentes.length < 24) return;
    var somme = 0; for (var i = 0; i < lentes.length; i++) somme += lentes[i];
    lentes.length = 0;
    var moyenne = somme / 24, fin = Math.min(2, window.devicePixelRatio || 1);
    if (moyenne <= 25 || finesse >= FINESSES.length - 1 || fin * FINESSES[finesse] <= 1) return;
    finesse = moyenne > 45 ? FINESSES.length - 1 : finesse + 1;      // très lent : on descend d'un coup
    try { sessionStorage.setItem('ponts-finesse', finesse); } catch (e) { /* tant pis */ }
    tailler();
  }
  function monde(c, v) { v = v || V; c.setTransform(dpr * v.s, 0, 0, dpr * v.s, dpr * v.ox, dpr * v.oy); }
  function peindreFond() {
    if (!jeu) return;
    var a = arriere.getContext('2d'), b = avant.getContext('2d'), sc = jeu.sc;
    a.setTransform(1, 0, 0, 1, 0, 0); a.clearRect(0, 0, arriere.width, arriere.height); monde(a, V0);
    b.setTransform(1, 0, 0, 1, 0, 0); b.clearRect(0, 0, avant.width, avant.height); monde(b);
    D.fond(a, V0, { xG: -9999, xD: 9999 });                                 // ciel et collines
    monde(a); D.gorge(a, sc.xG, sc.xD);
    (sc.rochers || []).forEach(function (r) { D.rocher(b, r.x, r.y, r.l); });
    D.falaise(b, V, sc.xG, -1); D.falaise(b, V, sc.xD, 1);
    (sc.arbres || []).forEach(function (r) { if (r.sapin) D.sapin(b, r.x, P.SOL + 2, r.k, C.herbeF, true); else D.arbre(b, r.x, P.SOL + 2, r.k, r.coul); });
    if (sc.maison) D.maison(b, sc.maison, P.SOL + 2);
  }
  function decorDe(xG, xD, maison) {
    maison = (maison || xD + 190) - (debout() ? 98 : 0);      // debout, la maison se rapproche : tout le reste peut être plus grand
    return { xG: xG, xD: xD, rochers: [], maison: maison || xD + 190,
      arbres: [{ x: xG - 250, k: 1.05 }, { x: xG - 395, k: 0.8, sapin: true }, { x: xG - 520, k: 1.2, coul: '#3fa77a' }, { x: (maison || xD + 190) + 120, k: 1.1, coul: '#3fa77a' }, { x: (maison || xD + 190) + 235, k: 0.9, sapin: true }, { x: (maison || xD + 190) + 340, k: 1.25 }] };
  }

  // ---------- particules ----------
  function eclabousser(x, gros) {
    var n = calme ? 5 : 10 + Math.round(gros * 1.6), i;
    for (i = 0; i < n; i++) parts.push({ k: 'goutte', x: x + (Math.random() - 0.5) * 40, y: P.EAU, vx: (Math.random() - 0.5) * 300, vy: -(180 + Math.random() * 300) * (0.7 + gros / 14), vie: 1.3, r: 3 + Math.random() * 4 });
    parts.push({ k: 'rond', x: x, y: P.EAU + 8, vie: 1, r: 12 });
    if (!calme && gros > 3) parts.push({ k: 'poisson', x: x + 70, y: P.EAU, vx: 90, vy: -430, vie: 2, coul: C.jaune });
    son.plouf(gros);
  }
  function confettis(x, y, n) {
    if (calme) n = Math.ceil(n / 4);
    var coul = [C.corail, C.jaune, C.menthe, C.violet, '#fff', '#5fb7e8'];
    for (var i = 0; i < n; i++) parts.push({ k: 'confetti', x: x + (Math.random() - 0.5) * 80, y: y, vx: (Math.random() - 0.5) * 620, vy: -250 - Math.random() * 520, vie: 2.6 + Math.random(), r: 5 + Math.random() * 5, rot: Math.random() * 6, vr: (Math.random() - 0.5) * 14, coul: coul[i % coul.length] });
  }
  function etoiles(x, y, n) { for (var i = 0; i < n; i++) { var a = Math.random() * PI * 2; parts.push({ k: 'etoile', x: x, y: y, vx: Math.cos(a) * (90 + Math.random() * 160), vy: Math.sin(a) * (90 + Math.random() * 160) - 80, vie: 0.9, r: 7 + Math.random() * 7, rot: a, vr: 5 }); } }
  function eclats(x, y, n) { for (var i = 0; i < (n || 7); i++) parts.push({ k: 'eclat', x: x, y: y, vx: (Math.random() - 0.5) * 320, vy: -80 - Math.random() * 260, vie: 1.4, r: 3 + Math.random() * 5, rot: Math.random() * 6, vr: (Math.random() - 0.5) * 20 }); }
  function majParts(dt) {
    for (var i = parts.length - 1; i >= 0; i--) {
      var p = parts[i]; p.vie -= dt;
      if (p.k === 'rond') p.r += 90 * dt;
      else { p.vy += (p.k === 'confetti' ? 620 : p.k === 'etoile' ? 260 : 980) * dt; if (p.k === 'confetti') { p.vx *= 1 - 1.6 * dt; p.vy = Math.min(p.vy, 190); } p.x += p.vx * dt; p.y += p.vy * dt; if (p.vr) p.rot += p.vr * dt; }
      if (p.k === 'bout' && p.y > P.EAU && !p.mouille) { p.mouille = true; p.vy *= 0.2; p.vie = Math.min(p.vie, 0.7); parts.push({ k: 'rond', x: p.x, y: P.EAU + 8, vie: 0.8, r: 8 }); }
      if (p.vie <= 0 || ((p.k === 'goutte' || p.k === 'eclat') && p.y > P.EAU + 6 && p.vy > 0)) parts.splice(i, 1);
    }
  }
  function dessinerParts(c) {
    parts.forEach(function (p) {
      c.globalAlpha = borne(p.vie * 2, 0, 1);
      if (p.k === 'goutte') { c.fillStyle = C.ecume; c.beginPath(); c.arc(p.x, p.y, p.r, 0, PI * 2); c.fill(); }
      else if (p.k === 'rond') { c.strokeStyle = C.ecume; c.lineWidth = 3; c.beginPath(); c.ellipse(p.x, p.y, p.r, p.r * 0.28, 0, 0, PI * 2); c.stroke(); }
      else if (p.k === 'confetti') { c.save(); c.translate(p.x, p.y); c.rotate(p.rot); c.fillStyle = p.coul; c.fillRect(-p.r, -p.r * 0.45 * Math.cos(p.rot * 2), p.r * 2, p.r * 0.9 * Math.cos(p.rot * 2)); c.restore(); }
      else if (p.k === 'etoile') D.etoile(c, p.x, p.y, p.r, p.rot);
      else if (p.k === 'eclat') { c.save(); c.translate(p.x, p.y); c.rotate(p.rot); c.fillStyle = C.bois2; c.fillRect(-p.r, -2, p.r * 2, 4); c.restore(); }
      else if (p.k === 'bout') { c.save(); c.translate(p.x, p.y); c.rotate(p.rot); D.poutre(c, -p.l / 2, 0, p.l / 2, 0, { effort: 1, route: p.route }); c.restore(); }
      else if (p.k === 'poisson') { c.save(); c.translate(p.x, p.y); c.rotate(Math.atan2(p.vy, p.vx)); c.fillStyle = p.coul; c.beginPath(); c.ellipse(0, 0, 15, 8, 0, 0, PI * 2); c.fill(); c.beginPath(); c.moveTo(-12, 0); c.lineTo(-25, -9); c.lineTo(-25, 9); c.fill(); c.fillStyle = C.encre; c.beginPath(); c.arc(8, -2, 2, 0, PI * 2); c.fill(); c.restore(); if (p.y > P.EAU + 10 && p.vy > 0) p.vie = 0; }
    });
    c.globalAlpha = 1;
  }
  function apres(s, f) { minuteries.push({ t: s, f: f }); }

  // ---------- le voyageur : l'animal qui veut traverser (chantiers sans véhicule) ----------
  function creerVoyageur(type, x0) { return { type: type, x: x0, x0: x0, y: P.SOL, vy: 0, pas: 0, humeur: 'content', etat: 'attend', t: 0 }; }
  function majVoyageur(v, dt, surface, fin, arrive) {
    v.t += dt;
    if (v.etat === 'marche') {
      v.x += 125 * dt; v.pas += dt * 13; if (Math.sin(v.pas) > 0.95 && !v.tic) { son.pas(); v.tic = true; } else if (Math.sin(v.pas) < 0) v.tic = false;
      var y = surface(v.x);
      if (y === null) { v.etat = 'tombe'; v.vy = 0; v.humeur = 'peur'; } else v.y = y;
      if (v.x >= fin && v.etat === 'marche') { v.etat = 'arrive'; v.t = 0; if (arrive) arrive(); }
    } else if (v.etat === 'tombe') {
      v.vy += P.G * dt; v.y += v.vy * dt; v.angle = (v.angle || 0) + 5 * dt;
      if (v.y > P.EAU) { eclabousser(v.x, 5); v.etat = 'nage'; v.t = 0; v.humeur = 'rire'; v.angle = 0; son.rire(); }
    } else if (v.etat === 'nage') { if (v.t > 1.5) { v.etat = 'retour'; v.t = 0; v.xr = v.x; }
    } else if (v.etat === 'retour') {
      var u = Math.min(1, v.t / 0.7); v.x = lerp(v.xr, v.x0, u); v.y = lerp(P.EAU, P.SOL, u) - 130 * 4 * u * (1 - u);
      if (u >= 1) { v.etat = 'attend'; v.humeur = 'content'; v.y = P.SOL; v.t = 0; if (v.revenu) v.revenu(); }
    } else if (v.etat === 'glisse') {
      v.x -= 260 * dt; var yy = surface(v.x); v.y = yy === null ? P.SOL : yy;
      if (v.x <= v.x0) { v.x = v.x0; v.y = P.SOL; v.etat = 'attend'; v.humeur = 'content'; v.t = 0; if (v.revenu) v.revenu(); }
    }
  }
  function dessinerVoyageur(c, v) {
    if (v.etat === 'nage') return D.nageur(c, v.type, v.x, T);
    var y = v.y, o = { pas: v.pas, humeur: v.humeur, angle: v.etat === 'tombe' ? v.angle : 0, dir: v.etat === 'glisse' ? -1 : 1 };
    if (v.etat === 'attend') y -= Math.abs(Math.sin(v.t * 3.2)) * (calme ? 0 : 5);
    if (v.etat === 'arrive') { y -= Math.abs(Math.sin(v.t * 7)) * 22; o.humeur = 'rire'; }
    D.animal(c, v.type, v.x, y, 1, o);
  }

  // ---------- la fête ----------
  function gagner() {
    if (!jeu || jeu.gagne) return;
    jeu.gagne = true; fete = { t: 0, r: (jeu.sc.xD - jeu.sc.xG) / 2 + 70 };
    son.bravo(); confettis(jeu.sc.xD + 40, P.SOL - 40, 70); confettis(jeu.sc.xG - 40, P.SOL - 40, 40);
    if (!calme) for (var i = 0; i < 3; i++) parts.push({ k: 'poisson', x: 520 + i * 60, y: P.EAU, vx: 60 - i * 50, vy: -520 - i * 40, vie: 2.4, coul: [C.jaune, C.corail, '#fff'][i] });
    var libre = index === 'libre';
    if (!libre) avis(jeu.erreurs < (age === '4' ? 2 : 3) && !(jeu.indices || jeu.indiceVu));
    if (!libre && memo[age].faits.indexOf(index) < 0) { memo[age].faits.push(index); garder(); }
    apres(libre ? 1.2 : 2.3, function () {
      if (libre) return montrerBravo('Magnifique !', '', false, '', 'Magnifique ! Ta tour est très haute. Pour recommencer, touche la flèche qui tourne.');
      if (index === CH[age].length - 1) return montrerFinal();
      montrerBravo('Bravo !', age !== '4' ? (jeu.niv.lecon || LECONS[jeu.niv.forme ? 'forme' : jeu.niv.type] || '') : '', index < CH[age].length - 1, '', 'Bravo ! ' + REUSSITES[jeu.niv.type] + (index < CH[age].length - 1 ? ' Touche le bouton vert pour continuer.' : ' Pour choisir un autre chantier, touche les petits carrés, en haut.'));
    });
  }
  // ---------- la question posée après la réussite (série difficile) ----------
  // q : { texte, choix: [[mot, ce qu'on répond si c'est faux]], bonne }
  function demander(q) {
    var faute = false, z = $('reponses');
    jeu.phase = 'question'; jeu.question = q; message(q.texte); z.innerHTML = '';
    q.choix.forEach(function (x, i) {
      var b = document.createElement('button'); b.type = 'button'; b.textContent = x[0]; z.appendChild(b);
      b.addEventListener('click', function () {
        if (jeu.phase !== 'question') return;
        if (i !== q.bonne) { b.disabled = true; faute = true; son.boing(); message(x[1], true); return; }
        avis(!faute); jeu.phase = 'marche'; jeu.question = null; majBoutons(); message(''); q.suite();
      });
    });
    majBoutons();
  }
  var REUSSITES = { planche: 'La planche a la bonne longueur.', bascule: 'C’est aussi lourd des deux côtés.', pile: 'La tour est bien droite, elle tient.' };
  var LECONS = {
    pont: 'Un triangle ne peut pas se déformer : chaque poutre retient les deux autres.',
    forme: 'Le carré se couche, le triangle tient bon. Voilà pourquoi les ponts et les grues sont pleins de triangles.',
    balance: 'Poids × distance : un petit poids loin du pivot vaut un gros poids tout près. C’est le bras de levier.'
  };

  // =====================================================================================================
  //  LES CHANTIERS
  // =====================================================================================================
  var creer = {};
  var BARGE_H = 94;

  // ---------- la planche (4 ans) ----------
  creer.planche = function (niv) {
    var xG = Math.round(600 - niv.portee / 2 - 40), xD = xG + niv.portee, xR = xD + niv.rocher, EP = 16;
    var J = { niv: niv, zoom: 1.1, sc: decorDe(xG, xD, xR + 175), erreurs: 0, phase: 'jeu', prise: null, posee: null };
    var v = J.voyageur = creerVoyageur(niv.animal, xG - 80);
    // rangement sur la barge : des rangées de planches
    var rangs = [[]], larg = [0], i;
    niv.choix.forEach(function (l, k) { var r = rangs.length - 1; if (larg[r] + l + (larg[r] ? 34 : 0) > 880) { rangs.push([]); larg.push(0); r++; } rangs[r].push(k); larg[r] += l + (rangs[r].length > 1 ? 34 : 0); });
    var lmax = Math.max.apply(null, larg), bx = 600 - lmax / 2 - 30;
    J.barge = { x: bx, y: rangs.length > 1 ? BARGE_Y - 34 : BARGE_Y + 14, l: lmax + 60, h: rangs.length > 1 ? 130 : 76 };      // deux rangées : assez écartées pour un doigt
    J.planches = [];
    rangs.forEach(function (r, ri) { var x = 600 - larg[ri] / 2; r.forEach(function (k) { J.planches[k] = { k: k, l: niv.choix[k], bx: x, by: J.barge.y + 18 + ri * 58, etat: 'barge', x: x, y: 0, ang: 0, a: 1 }; x += niv.choix[k] + 34; }); });
    J.planches.forEach(function (p) { p.y = p.by; });
    var bonne = J.planches.filter(function (p) { return P.jugerPlanche(niv, p.l) === 'bonne'; })[0];
    J.montre = { de: [bonne.bx + bonne.l / 2, bonne.by + 8], vers: [(xG + xD) / 2, P.SOL - 6] };
    function surface(x) {
      var p = J.posee;
      if (x > xR - 4 && x < xR + 70) return P.SOL - 50 * Math.sin((x - xR + 4) / 74 * PI);      // un petit saut par-dessus le rocher
      if (x <= xG || x >= xD) { if (p && p.etat === 'posee' && x > xG - P.APPUI && x < xG - P.APPUI + p.l) return P.SOL - EP; return P.SOL; }
      if (!p) return null;
      if (p.etat === 'posee') return P.SOL - EP;
      if (p.etat === 'travers') return P.SOL - EP + (x - (xG - P.APPUI)) * Math.tan(p.ang);
      return null;
    }
    function poser(p) {
      if (J.phase !== 'jeu') return rendre(p);
      J.phase = 'vol'; J.posee = p; p.etat = 'vol'; p.t = 0; p.vx0 = p.x; p.vy0 = p.y; J.touche = true; son.pop();
    }
    function rendre(p) { p.etat = 'rentre'; p.t = 0; p.vx0 = p.x; p.vy0 = p.y; p.ang0 = p.ang; }
    function echec(longue) { J.erreurs++; J.phase = 'jeu'; J.posee = null; aider(longue ? 'Trop longue ! Elle bute sur le rocher et ça glisse. Essaie une planche plus courte.' : 'Trop courte ! Elle tombe dans l’eau. Essaie une planche plus longue.'); }
    v.revenu = function () { var longue = !!(J.posee && J.posee.etat === 'travers'); if (J.posee) { rendre(J.posee); } echec(longue); };
    J.maj = function (dt) {
      J.planches.forEach(function (p) {
        if (p.etat === 'vol') {
          p.t += dt / 0.45; var u = doux(p.t); p.x = lerp(p.vx0, xG - P.APPUI, u); p.y = lerp(p.vy0, P.SOL - EP, u) - 60 * Math.sin(u * PI);
          if (p.t >= 1) {
            son.toc(); var j = P.jugerPlanche(niv, p.l);
            if (j === 'bonne') { p.etat = 'posee'; v.etat = 'marche'; J.phase = 'marche'; }
            else if (j === 'courte') { p.etat = 'bascule'; p.w = 0.2; v.humeur = 'peur'; }
            else { p.etat = 'travers'; p.ang = -Math.asin((46 - EP + 8) / (xR + 10 - (xG - P.APPUI))); son.boing(); v.etat = 'marche'; J.phase = 'marche'; }
          }
        } else if (p.etat === 'bascule') {      // trop courte : elle pivote sur le bord de la berge, puis plonge
          p.w += (6 * Math.cos(p.ang) + 1) * dt; p.ang += p.w * dt;
          if (p.ang > 1.15) { p.etat = 'plonge'; p.vy = 120; }
        } else if (p.etat === 'plonge') {
          p.vy += P.G * dt; p.y += p.vy * dt; p.ang += p.w * 0.5 * dt;
          if (p.y > P.EAU - 30) { eclabousser(xG + 40, 6); p.etat = 'flotte'; p.t = 0; p.y = P.EAU - 4; v.humeur = 'rire'; son.rire(); }
        } else if (p.etat === 'flotte') {
          p.t += dt; p.ang += (0.04 * Math.sin(T * 3) - p.ang) * Math.min(1, 6 * dt); p.x += 46 * dt; p.y = P.EAU - 4 + Math.sin(T * 3) * 3;
          if (p.t > 1.5) { rendre(p); echec(); v.humeur = 'content'; }
        } else if (p.etat === 'rentre') {
          p.t += dt / 0.5; var w = doux(p.t); p.x = lerp(p.vx0, p.bx, w); p.y = lerp(p.vy0, p.by, w) - 50 * Math.sin(w * PI); p.ang = lerp(p.ang0 || 0, 0, w);
          if (p.t >= 1) { p.etat = 'barge'; p.x = p.bx; p.y = p.by; p.ang = 0; }
        }
      });
      if (J.posee && J.posee.etat === 'travers' && v.etat === 'marche' && v.x > xG + niv.portee * 0.55) { v.etat = 'glisse'; v.humeur = 'rire'; son.boing(); son.rire(); }
      majVoyageur(v, dt, surface, xR + 120, gagner);
      if (J.amis) J.amis.forEach(function (a) { if (a.t0 !== undefined && (a.t0 -= dt) < 0 && a.etat === 'attend') a.etat = 'marche'; majVoyageur(a, dt, surface, a.fin); });
      if (J.gagne && !J.amis) { J.amis = amisDe(niv.animal, xG - 80, xR + 60); }
    };
    J.dessiner = function (c) {
      // le rocher de l'autre berge
      c.fillStyle = C.roche; c.beginPath(); c.moveTo(xR, P.SOL + 3); c.quadraticCurveTo(xR + 4, P.SOL - 50, xR + 34, P.SOL - 46); c.quadraticCurveTo(xR + 68, P.SOL - 44, xR + 70, P.SOL + 3); c.fill();
      c.fillStyle = C.roche2; c.beginPath(); c.moveTo(xR + 40, P.SOL - 44); c.quadraticCurveTo(xR + 68, P.SOL - 44, xR + 70, P.SOL + 3); c.lineTo(xR + 50, P.SOL + 3); c.fill();
      J.planches.forEach(function (p) { if (p.etat !== 'barge' && p.etat !== 'rentre' && p !== (J.prise && J.prise.p)) dessinerPlanche(c, p); });
      if (J.amis) J.amis.forEach(function (a) { dessinerVoyageur(c, a); });
      dessinerVoyageur(c, v);
    };
    function dessinerPlanche(c, p) {
      if (p.etat === 'bascule' || p.etat === 'plonge') { c.save(); c.translate(xG, P.SOL + (p.etat === 'plonge' ? p.y - (P.SOL - EP) : 0)); c.rotate(p.ang); D.planche(c, -P.APPUI, -EP, p.l, 0, EP); c.restore(); }
      else D.planche(c, p.x, p.y, p.l, p.ang, EP);
    }
    J.dessinerDevant = function (c) {
      D.barge(c, J.barge.x, J.barge.y, J.barge.l, J.barge.h, T);
      J.planches.forEach(function (p) {
        if (p.etat === 'barge' && !(J.prise && J.prise.p === p)) {
          if (J.erreurs >= 2 && p === bonne) { c.save(); c.shadowColor = C.jaune; c.shadowBlur = 16 + 10 * Math.sin(T * 5); c.fillStyle = C.jaune; D.rr(c, p.bx - 5, p.by - 5, p.l + 10, EP + 10, 8); c.fill(); c.restore(); }
          D.planche(c, p.bx, p.by, p.l, 0, EP);
        } else if (p.etat === 'rentre') dessinerPlanche(c, p);
      });
      if (J.prise && J.prise.bouge) D.planche(c, J.prise.x - J.prise.p.l / 2, J.prise.y - 8, J.prise.p.l, -0.03, EP);
    };
    J.bas = function (x, y) {
      if (J.phase !== 'jeu') return;
      // la zone sensible fait au moins 44 px de haut à l'écran, quelle que soit sa taille ; entre deux rangées, la plus proche gagne
      var m = Math.max(21, 23 / V.s), p = J.planches.filter(function (q) { return q.etat === 'barge' && x > q.bx - 12 && x < q.bx + q.l + 12 && Math.abs(y - q.by - EP / 2) < m; })
        .sort(function (a, b) { return Math.abs(y - a.by - EP / 2) - Math.abs(y - b.by - EP / 2); })[0];
      if (p) { J.prise = { p: p, x: x, y: y, x0: x, y0: y, bouge: false }; son.reveil(); }
    };
    J.bouge = function (x, y) { var g = J.prise; if (!g) return; g.x = x; g.y = y; if (hyp(x - g.x0, y - g.y0) > 12) g.bouge = true; };
    J.haut = function (x, y) {
      var g = J.prise; J.prise = null; if (!g) return;
      if (g.bouge) { g.p.x = x - g.p.l / 2; g.p.y = y - 8; if (y < 585) poser(g.p); else rendre(g.p); }
      else poser(g.p);
    };
    return J;
  };
  // deux copains qui traversent derrière le héros quand c'est gagné
  function amisDe(type, x0, fin) {
    var autres = ['souris', 'lapin', 'renard', 'ours'].filter(function (a) { return a !== type; });
    return [0, 1].map(function (i) { var a = creerVoyageur(autres[(i * 2 + 1) % 3], x0 - 60 - i * 70); a.t0 = 0.3 + i * 0.7; a.fin = fin - 55 - i * 58; return a; });
  }

  // ---------- la pile de blocs (4 ans) ----------
  creer.pile = function (niv) {
    var xG = 380, xD = 820, yBase = niv.libre ? 528 : P.SOL + 16 + niv.cible;
    var J = { niv: niv, zoom: niv.libre ? 1 : 1.15, sc: decorDe(xG, xD), erreurs: 0, phase: 'jeu', prise: null, pile: [], groupes: [], pont: null, record: 0, boutons: niv.libre ? { effacer: true } : {} };
    J.sc.rochers.push({ x: 600, y: yBase, l: niv.baseL });
    var base = { x: 600, l: niv.baseL }, v = J.voyageur = niv.libre ? null : creerVoyageur(niv.animal, xG - 80);
    var ecart = niv.libre ? 22 : 14, total = niv.blocs.reduce(function (s, b) { return s + b.l + ecart; }, -ecart), x = 600 - total / 2;
    J.barge = { x: x - 30, y: BARGE_Y, l: total + 60, h: BARGE_H };
    J.blocs = niv.blocs.map(function (b, i) { var o = { i: i, l: b.l, h: b.h, bx: x + b.l / 2, by: BARGE_Y + 78, etat: 'barge', ang: 0 }; o.x = o.bx; o.y = o.by; x += b.l + ecart; return o; });
    var premier = J.blocs[niv.ordre ? niv.ordre[0] : 0];
    J.montre = { de: [premier.bx, premier.by - 30], vers: [600, yBase - 30] };
    function phys() { return J.pile.map(function (b) { return { x: b.x, l: b.l, h: b.h }; }); }
    function hauteur() { return P.hauteurPile(J.pile); }
    function rendre(b) { b.etat = 'rentre'; b.t = 0; b.vx0 = b.x; b.vy0 = b.y; }
    function poser(b, px) {
      if (J.phase !== 'jeu') return rendre(b);
      var dessous = J.pile.length ? J.pile[J.pile.length - 1] : base;
      if (px === null || Math.abs(px - dessous.x) < Math.max(20, 0.24 * Math.min(b.l, dessous.l))) px = dessous.x;
      if (Math.abs(px - dessous.x) > (b.l + dessous.l) / 2 - 6) return rendre(b);
      if (!niv.libre && hauteur() + b.h > niv.cible + 0.5) { son.boing(); return rendre(b); }
      J.touche = true; b.etat = 'vol'; b.t = 0; b.vx0 = b.x; b.vy0 = b.y; b.cx = px; b.cy = yBase - hauteur(); J.phase = 'vol';
    }
    function basculer(r) {
      var gr = J.pile.splice(r.etage), py = yBase - hauteur();
      gr.forEach(function (b) { b.etat = 'tombe'; });
      J.groupes.push({ blocs: gr, px: r.pivot, py: py, cote: r.cote, ang: 0, w: 0.5 * r.cote, dx: 0, dy: 0, vy: 0, t: 0 });
      J.erreurs++; son.boing();
      if (!niv.libre) aider(J.pont ? 'Oh ! La tour penche sous les pas. Pose les blocs bien au milieu, le plus large en bas.' : 'Oh ! Ça penche trop, tout tombe. Pose le plus large en bas, bien au milieu.');
    }
    J.maj = function (dt) {
      J.blocs.forEach(function (b) {
        if (b.etat === 'vol') {
          b.t += dt / 0.32; var u = Math.min(1, b.t); b.x = lerp(b.vx0, b.cx, doux(Math.min(1, u * 1.6))); b.y = lerp(b.vy0, b.cy, u * u);
          if (u >= 1) {
            b.etat = 'pile'; b.x = b.cx; b.y = b.cy; J.pile.push(b); son.toc(); J.phase = 'jeu';
            var r = P.jugerPile(base, phys());
            if (r) basculer(r);
            else if (!niv.libre && Math.abs(hauteur() - niv.cible) < 0.5) { J.phase = 'pont'; J.pont = { u: 0, ang: 0 }; J.risque = P.jugerTraversee(base, phys()); }
            else if (niv.libre) { if (hauteur() > J.record) { J.record = hauteur(); etoiles(600, yBase - hauteur() - 20, 6); son.pop(); } if (J.pile.length === J.blocs.length && !J.gagne) gagner(); }
          }
        } else if (b.etat === 'rentre') {
          b.t += dt / 0.5; var w = doux(b.t); b.x = lerp(b.vx0, b.bx, w); b.y = lerp(b.vy0, b.by, w) - 70 * Math.sin(w * PI); b.ang = 0;
          if (b.t >= 1) { b.etat = 'barge'; b.x = b.bx; b.y = b.by; }
        }
      });
      for (var i = J.groupes.length - 1; i >= 0; i--) {
        var g = J.groupes[i]; g.t += dt;
        if (Math.abs(g.ang) < 1.1) { g.w += g.cote * (2.5 + 9 * Math.abs(g.ang)) * dt; g.ang += g.w * dt; }
        else { g.vy += P.G * dt; g.dy += g.vy * dt; g.dx += g.cote * 90 * dt; g.ang += g.w * dt; }
        if (!g.plouf && g.py + g.dy > P.EAU + 20) { g.plouf = true; g.tp = g.t; eclabousser(g.px + g.dx + g.cote * 50, 9); }
        if (g.plouf && g.t > g.tp + 0.8) { g.blocs.forEach(function (b) { b.x = g.px + g.dx + g.cote * 60; b.y = P.EAU + 30; rendre(b); }); J.groupes.splice(i, 1); }
      }
      if (J.pont) {
        var pt = J.pont;
        if (J.phase === 'pont') { pt.u = Math.min(1, pt.u + dt / 0.7); if (pt.u >= 1) { J.phase = 'marche'; v.etat = 'marche'; son.toc(); } }
        if (pt.casse) { pt.ang = Math.min(1.2, pt.ang + (1.5 + pt.ang * 5) * dt); }
        if (J.phase === 'marche' && J.risque && !pt.casse) {
          var haut = J.pile[J.pile.length - 1], seuil = J.risque.cote < 0 ? haut.x - haut.l / 2 - 4 : haut.x + 6;
          if (v.x >= seuil) { pt.casse = true; basculer(J.risque); v.etat = 'tombe'; v.vy = 0; v.humeur = 'peur'; }
        }
      }
      if (v) {
        majVoyageur(v, dt, function () { return P.SOL; }, xD + 130, gagner);
        if (J.gagne && !J.amis) J.amis = amisDe(niv.animal, xG - 80, xD + 70);
        if (J.amis) J.amis.forEach(function (a) { if ((a.t0 -= dt) < 0 && a.etat === 'attend') a.etat = 'marche'; majVoyageur(a, dt, function () { return P.SOL; }, a.fin); });
      }
    };
    if (v) v.revenu = function () { J.pont = null; J.phase = 'jeu'; };
    J.dessiner = function (c) {
      var i;
      if (!niv.libre) {      // le trait à atteindre
        c.strokeStyle = C.encre; c.lineWidth = 3; c.setLineDash([10, 9]); c.beginPath(); c.moveTo(600 - niv.baseL / 2 - 26, P.SOL + 16); c.lineTo(600 + niv.baseL / 2 + 26, P.SOL + 16); c.stroke(); c.setLineDash([]);
        D.etoile(c, 600 + niv.baseL / 2 + 44, P.SOL + 16, 13 + Math.sin(T * 4) * 2, 0);
      } else {               // la toise du chantier libre
        var hx = 600 + niv.baseL / 2 + 60;
        c.strokeStyle = C.encre; c.lineWidth = 5; c.lineCap = 'round'; c.beginPath(); c.moveTo(hx, yBase); c.lineTo(hx, yBase - 380); c.stroke();
        [120, 240, 362].forEach(function (h) { D.etoile(c, hx, yBase - h, 15, 0, J.record >= h ? C.jaune : '#fff'); });
        if (J.record) { c.fillStyle = C.corail; c.beginPath(); c.moveTo(hx, yBase - J.record - 16); c.lineTo(hx - 34, yBase - J.record - 8); c.lineTo(hx, yBase - J.record); c.fill(); }
      }
      J.pile.forEach(function (b) { D.bloc(c, b.x, b.y, b.l, b.h, b.i); });
      J.groupes.forEach(function (g) { c.save(); c.translate(g.px + g.dx, g.py + g.dy); c.rotate(g.ang); g.blocs.forEach(function (b) { D.bloc(c, b.x - g.px, b.y - g.py, b.l, b.h, b.i); }); c.restore(); });
      J.blocs.forEach(function (b) { if (b.etat === 'vol') D.bloc(c, b.x, b.y, b.l, b.h, b.i); });
      if (J.pont) {          // les deux demi-planches sortent des berges
        var pt = J.pont, l = 220 * doux(pt.u);
        c.save(); c.translate(xG, P.SOL); c.rotate(pt.ang); D.planche(c, 0, 0, l, 0, 16); c.restore();
        c.save(); c.translate(xD, P.SOL); c.rotate(-pt.ang); D.planche(c, -l, 0, l, 0, 16); c.restore();
      }
      if (J.amis) J.amis.forEach(function (a) { dessinerVoyageur(c, a); });
      if (v) dessinerVoyageur(c, v);
      if (niv.libre && J.pile.length === J.blocs.length) D.animal(c, 'souris', 600, yBase - hauteur() - Math.abs(Math.sin(T * 6)) * 14, 1, { humeur: 'rire', sansOmbre: true });
    };
    J.dessinerDevant = function (c) {
      D.barge(c, J.barge.x, J.barge.y, J.barge.l, J.barge.h, T);
      J.blocs.forEach(function (b) {
        if ((b.etat === 'barge' && !(J.prise && J.prise.b === b)) || b.etat === 'rentre') {
          if (b.etat === 'barge' && J.erreurs >= 2 && niv.ordre && niv.ordre[J.pile.length] === b.i && J.phase === 'jeu') { c.save(); c.shadowColor = C.jaune; c.shadowBlur = 18 + 10 * Math.sin(T * 5); c.fillStyle = C.jaune; D.rr(c, b.x - b.l / 2 - 5, b.y - b.h - 5, b.l + 10, b.h + 10, 12); c.fill(); c.restore(); }
          D.bloc(c, b.x, b.y, b.l, b.h, b.i);
        }
      });
      if (J.prise && J.prise.bouge) { var b = J.prise.b; D.bloc(c, J.prise.x, J.prise.y + b.h / 2, b.l, b.h, b.i, 0.04); }
    };
    J.bas = function (x, y) {
      if (J.phase !== 'jeu') return;
      // même le plus petit bloc s'attrape sur au moins 44 px d'écran ; entre deux voisins, le plus proche gagne
      var m = 22 / V.s, b = J.blocs.filter(function (q) { return q.etat === 'barge' && Math.abs(x - q.bx) < Math.max(q.l / 2 + 8, m) && Math.abs(y - q.by + q.h / 2) < Math.max(q.h / 2 + 13, m); })
        .sort(function (a, c) { return Math.abs(x - a.bx) - Math.abs(x - c.bx); })[0];
      if (b) { J.prise = { b: b, x: x, y: y, x0: x, y0: y, bouge: false }; son.reveil(); return; }
      var haut = J.pile[J.pile.length - 1];      // reprendre le bloc du dessus
      if (haut && Math.abs(x - haut.x) < haut.l / 2 + 6 && y < haut.y + 6 && y > haut.y - haut.h - 6) { J.pile.pop(); rendre(haut); son.pop(); }
    };
    J.bouge = function (x, y) { var g = J.prise; if (!g) return; g.x = x; g.y = y; if (hyp(x - g.x0, y - g.y0) > 12) g.bouge = true; };
    J.haut = function (x, y) {
      var g = J.prise; J.prise = null; if (!g) return;
      if (g.bouge) { g.b.x = x; g.b.y = y + g.b.h / 2; if (y < 585) poser(g.b, x); else rendre(g.b); }
      else poser(g.b, null);
    };
    J.effacer = function () { if (J.phase !== 'jeu') return; J.pile.splice(0).forEach(rendre); J.gagne = false; son.pop(); };
    return J;
  };

  // ---------- bascule (4 ans) et balance (7 ans) : un bras sur un rocher ----------
  function creerBras(niv, deSept) {
    var xG = 330, xD = 870, PX = 600, PY = P.SOL + 7, DEMI = 264, U = !deSept ? 190 : niv.bras > 4 ? 50 : 58;
    var J = { niv: niv, zoom: 1.15, sc: decorDe(xG, xD), erreurs: 0, phase: 'jeu', prise: null, saut: 0, tCalme: 0 };
    J.sc.rochers.push({ x: PX, y: PY + 20, l: 70 });
    J.B = P.creerBalance(0.3, deSept ? 0 : -0.3);
    J.voyageur = creerVoyageur(niv.animal || 'renard', xG - 80);
    J.vers = function (u, dy) { var a = J.B.angle; return [PX + u * Math.cos(a) - (dy || 0) * Math.sin(a), PY + u * Math.sin(a) + (dy || 0) * Math.cos(a)]; };
    J.traverser = function () { J.phase = 'marche'; J.B.angle = 0; J.B.vitesse = 0; J.bloque = true; J.voyageur.etat = 'marche'; son.toc(); };
    J.majCommun = function (dt, charges) {
      J.B.pas(dt, charges, J.bloque);
      if (J.B.choc) { son.boing(); J.saut = 1; J.cote = J.B.angle > 0 ? -1 : 1; }
      J.saut = Math.max(0, J.saut - dt * 2.4);
      majVoyageur(J.voyageur, dt, function () { return P.SOL; }, xD + 130, gagner);
      if (J.gagne && !J.amis) J.amis = amisDe(J.voyageur.type, xG - 80, xD + 70);
      if (J.amis) J.amis.forEach(function (a) { if ((a.t0 -= dt) < 0 && a.etat === 'attend') a.etat = 'marche'; majVoyageur(a, dt, function () { return P.SOL; }, a.fin); });
    };
    J.dessinerBras = function (c, dessus) {
      c.fillStyle = C.encre; c.beginPath(); c.moveTo(PX - 24, PY + 22); c.lineTo(PX, PY - 2); c.lineTo(PX + 24, PY + 22); c.fill();
      c.save(); c.translate(PX, PY); c.rotate(J.B.angle);
      D.planche(c, -DEMI, -7, DEMI * 2, 0, 14);
      if (dessus) dessus(c);
      c.fillStyle = C.jaune; c.beginPath(); c.arc(0, 0, 9, 0, PI * 2); c.fill(); c.fillStyle = C.encre; c.beginPath(); c.arc(0, 0, 3.5, 0, PI * 2); c.fill();
      c.restore();
    };
    J.xG = xG; J.xD = xD; J.PX = PX; J.PY = PY; J.U = U;
    return J;
  }
  creer.bascule = function (niv) {
    var J = creerBras(niv, false), U = J.U, n = niv.choix.length, pasB = Math.min(128, 660 / n);
    function poids(liste) { return liste.reduce(function (s, a) { return s + CH.POIDS[a.type]; }, 0); }
    J.gauche = niv.gauche.map(function (t, i) { return { type: t, u: -U + (i - (niv.gauche.length - 1) / 2) * 50 }; });
    J.barge = { x: 600 - n * pasB / 2 - 24, y: BARGE_Y, l: n * pasB + 48, h: BARGE_H };
    J.choix = niv.choix.map(function (t, i) { var bx = 600 - (n - 1) * pasB / 2 + i * pasB; return { i: i, type: t, bx: bx, by: BARGE_Y + 76, x: bx, y: BARGE_Y + 76, etat: 'barge' }; });
    J.droite = [];
    J.montre = { de: [J.choix[niv.solution[0]].bx, BARGE_Y + 50], vers: [J.PX + U, P.SOL - 20] };
    function placeDe(a) { var k = J.droite.indexOf(a); return U + (k - (J.droite.length - 1) / 2) * 52; }
    function charges() { return [{ d: -1, p: poids(J.gauche) }, { d: 1, p: poids(J.droite.filter(function (a) { return a.etat === 'assis'; })) }]; }
    // les animaux qui, ajoutés à ceux déjà assis, font l'équilibre : ce sont eux qui brillent après deux erreurs
    function aideA() {
      if (!J.droite.length) return niv.solution;
      var manque = poids(J.gauche) - poids(J.droite), reste = J.choix.filter(function (a) { return J.droite.indexOf(a) < 0; });
      for (var m = 1; m < (1 << reste.length); m++) { var l = reste.filter(function (a, k) { return m & (1 << k); }); if (poids(l) === manque) return l.map(function (a) { return a.i; }); }
      return [];
    }
    // ce qui est assis peut-il encore mener à l'équilibre avec ceux qui restent sur la barge ?
    function rattrapable() {
      var manque = poids(J.gauche) - poids(J.droite), reste = J.choix.filter(function (a) { return J.droite.indexOf(a) < 0; });
      for (var m = 0; m < (1 << reste.length); m++) { var s = 0; reste.forEach(function (a, k) { if (m & (1 << k)) s += CH.POIDS[a.type]; }); if (s === manque) return true; }
      return false;
    }
    function monter(a) { if (J.phase !== 'jeu') return rendre(a); J.touche = true; J.droite.push(a); a.etat = 'saut'; a.t = 0; a.vx0 = a.x; a.vy0 = a.y; son.pop(); }
    function rendre(a) { var k = J.droite.indexOf(a); if (k >= 0) J.droite.splice(k, 1); a.etat = 'rentre'; a.t = 0; a.vx0 = a.x; a.vy0 = a.y; }
    J.maj = function (dt) {
      var ch = charges();
      J.majCommun(dt, ch);
      J.choix.forEach(function (a) {
        if (a.etat === 'saut') { a.t += dt / 0.45; var u = Math.min(1, a.t), cible = J.vers(placeDe(a), -7); a.x = lerp(a.vx0, cible[0], u); a.y = lerp(a.vy0, cible[1], u) - 130 * 4 * u * (1 - u) * 0.5; if (u >= 1) { a.etat = 'assis'; son.toc(); if (!rattrapable()) { J.erreurs++; aider((poids(J.droite) > poids(J.gauche) ? 'Trop lourd de ce côté ! ' : 'Comme ça, on ne peut plus faire pareil. ') + 'Touche un animal assis pour le faire redescendre.'); } } }
        else if (a.etat === 'assis') { var p = J.vers(placeDe(a), -7); a.x += (p[0] - a.x) * Math.min(1, dt * 14); a.y = p[1]; }
        else if (a.etat === 'rentre') { a.t += dt / 0.45; var w = Math.min(1, a.t); a.x = lerp(a.vx0, a.bx, w); a.y = lerp(a.vy0, a.by, w) - 110 * 4 * w * (1 - w) * 0.5; if (w >= 1) { a.etat = 'barge'; a.x = a.bx; a.y = a.by; } }
      });
      if (J.phase === 'jeu' && ch[1].p > 0 && P.equilibre(ch) && Math.abs(J.B.angle) < 0.02 && J.B.calme() && !J.droite.some(function (a) { return a.etat !== 'assis'; })) { J.tCalme += dt; if (J.tCalme > 0.45) J.traverser(); } else J.tCalme = 0;
    };
    J.dessiner = function (c) {
      if (J.amis) J.amis.forEach(function (a) { dessinerVoyageur(c, a); });
      dessinerVoyageur(c, J.voyageur);
      J.dessinerBras(c, function (c2) {
        J.gauche.forEach(function (a) { D.animal(c2, a.type, a.u, -7 - (J.cote < 0 ? Math.sin(J.saut * PI) * 16 : 0), 1, { assis: true, sansOmbre: true, humeur: J.gagne || J.saut > 0 ? 'rire' : 'content' }); });
      });
      J.choix.forEach(function (a) { if (a.etat === 'assis' || a.etat === 'saut') D.animal(c, a.type, a.x, a.y - (a.etat === 'assis' && J.cote > 0 ? Math.sin(J.saut * PI) * 16 : 0), 1, { assis: a.etat === 'assis', dir: -1, sansOmbre: true, angle: a.etat === 'assis' ? J.B.angle : 0, humeur: J.gagne || J.saut > 0 ? 'rire' : 'content' }); });
    };
    J.dessinerDevant = function (c) {
      D.barge(c, J.barge.x, J.barge.y, J.barge.l, J.barge.h, T);
      var aide = J.erreurs >= 2 && J.phase === 'jeu' ? aideA() : [];
      J.choix.forEach(function (a) {
        if (a.etat === 'barge' && !(J.prise && J.prise.a === a && J.prise.bouge)) {
          if (aide.indexOf(a.i) >= 0) { c.fillStyle = 'rgba(255,201,60,' + (0.55 + 0.3 * Math.sin(T * 5)) + ')'; c.beginPath(); c.arc(a.bx, a.by - 26, 46, 0, PI * 2); c.fill(); }
          D.animal(c, a.type, a.bx, a.by - Math.abs(Math.sin(T * 2.4 + a.i)) * (calme ? 0 : 3), 1, { assis: true });
        } else if (a.etat === 'rentre') D.animal(c, a.type, a.x, a.y, 1, { sansOmbre: true });
      });
      if (J.prise && J.prise.bouge) D.animal(c, J.prise.a.type, J.prise.x, J.prise.y + 26, 1.08, { sansOmbre: true, humeur: 'rire', angle: Math.sin(T * 9) * 0.08 });
    };
    J.bas = function (x, y) {
      if (J.phase !== 'jeu') return;
      var a = J.choix.filter(function (q) { return q.etat === 'barge' && Math.abs(x - q.bx) < pasB / 2 && y > BARGE_Y - 30; })[0];
      if (a) { J.prise = { a: a, x: x, y: y, x0: x, y0: y, bouge: false }; son.reveil(); return; }
      a = J.choix.filter(function (q) { return q.etat === 'assis' && hyp(x - q.x, y - (q.y - 30)) < 44; })[0];
      if (a) { rendre(a); son.pop(); }
    };
    J.bouge = function (x, y) { var g = J.prise; if (!g) return; g.x = x; g.y = y; if (hyp(x - g.x0, y - g.y0) > 12) g.bouge = true; };
    J.haut = function (x, y) {
      var g = J.prise; J.prise = null; if (!g) return;
      if (g.bouge) { g.a.x = x; g.a.y = y + 26; if (y < 585) monter(g.a); else rendre(g.a); } else monter(g.a);
    };
    return J;
  };
  creer.balance = function (niv) {
    var J = creerBras(niv, true), U = J.U, n = niv.poids.length, K = U / 58, ECART = niv.bras > 4 ? 165 : 150;
    var aGauche = niv.posees.filter(function (q) { return q.d < 0; }), aDroite = niv.posees.filter(function (q) { return q.d > 0; });
    J.boutons = { tester: true, indice: true };
    J.bloque = true;
    J.barge = { x: 600 - n * 60 - 40, y: BARGE_Y + 6, l: n * 120 + 80, h: BARGE_H - 8 };
    J.poids = niv.poids.map(function (p, i) { var bx = 600 - (n - 1) * 60 + i * 120; return { i: i, p: p, bx: bx, by: BARGE_Y + 18, x: bx, y: BARGE_Y + 18, d: 0, etat: 'barge' }; });
    function charges() { return niv.posees.concat(J.poids.filter(function (q) { return q.d; }).map(function (q) { return { d: q.d, p: q.p }; })); }
    function rendre(q) { q.d = 0; q.etat = 'rentre'; q.t = 0; q.vx0 = q.x; q.vy0 = q.y; }
    // où pend un poids : sous sa cheville, sous ceux déjà accrochés au même endroit
    function accroche(d, rang, liste) {
      var p = J.vers(d * U, 7), y = p[1];
      aDroite.forEach(function (q) { if (q.d === d) y += D.hauteurPoids(q.p) * K + 2; });
      for (var i = 0; i < rang; i++) y += D.hauteurPoids(liste[i].p) * K + 2;
      return [p[0], y];
    }
    function pendus(d) { return J.poids.filter(function (q) { return q.d === d; }); }
    J.maj = function (dt) {
      J.majCommun(dt, charges());
      J.poids.forEach(function (q) {
        if (q.d) { var l = pendus(q.d), a = accroche(q.d, l.indexOf(q), l); q.x += (a[0] - q.x) * Math.min(1, dt * 16); q.y += (a[1] - q.y) * Math.min(1, dt * 16); }
        else if (q.etat === 'rentre') { q.t += dt / 0.4; var w = doux(q.t); q.x = lerp(q.vx0, q.bx, w); q.y = lerp(q.vy0, q.by, w); if (q.t >= 1) { q.etat = 'barge'; q.x = q.bx; q.y = q.by; } }
      });
      if (J.phase === 'essai') {
        J.tEssai += dt;
        if (J.tEssai > 1.5) {
          var ch = charges(), m = P.moment(ch);
          if (m === 0 && J.poids.every(function (q) { return q.d; })) {
            if (!niv.mystere) J.traverser();
            else {
              J.bloque = true; J.B.angle = 0; J.B.vitesse = 0; son.bravo(); etoiles(J.PX, P.SOL - 30, 8);
              demander({ texte: 'Équilibre ! Les deux côtés font ' + P.moment(ch.filter(function (q) { return q.d > 0; })) + '. Combien pèse ' + (aGauche.filter(function (q) { return q.m; }).length > 1 ? 'chaque poids mystère ?' : 'le poids mystère ?'),
                choix: niv.choix.map(function (v) { return [String(v), 'Essaie avec ' + v + ' : ' + ecrire(aGauche, v) + ' = ' + aGauche.reduce(function (s, q) { return s - q.d * (q.m ? v : q.p); }, 0) + '. À droite, il y a ' + P.moment(ch.filter(function (q) { return q.d > 0; })) + '.']; }),
                bonne: niv.choix.indexOf(niv.mystere), suite: function () { J.trouve = true; J.traverser(); } });
            }
          }
          else { J.phase = 'retour'; J.erreurs++; var g = -P.moment(aGauche), dr = P.moment(ch) + g;
            message(J.poids.some(function (q) { return !q.d; }) ? 'Il reste un poids à accrocher.' : (niv.mystere ? 'À droite ' + dr + ' : c’est trop ' : 'À gauche ' + g + ', à droite ' + dr + ' : c’est trop ') + (dr > g ? 'lourd' : 'léger') + ' à droite. ' + (dr > g ? 'Rapproche un poids du pivot.' : 'Éloigne un poids du pivot.')); }
        }
      } else if (J.phase === 'retour') {
        J.bloque = true; J.B.angle += (0 - J.B.angle) * Math.min(1, dt * 6);
        if (Math.abs(J.B.angle) < 0.004) { J.B.angle = 0; J.phase = 'jeu'; majBoutons(); }
      }
    };
    function etiquette(c, x, y, texte, coul) {
      c.font = '800 22px "Baloo 2", system-ui, sans-serif'; var w = c.measureText(texte).width + 26;
      c.fillStyle = coul; D.rr(c, x - w / 2, y - 17, w, 34, 17); c.fill(); c.strokeStyle = C.encre; c.lineWidth = 3; c.stroke();
      c.fillStyle = C.encre; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(texte, x, y + 2);
    }
    function ecrire(liste, v) { return liste.map(function (q) { return (q.m ? v : q.p) + ' × ' + Math.abs(q.d); }).join(' + '); }
    function somme(liste) { var cache = !J.trouve && liste.some(function (q) { return q.m; }); return ecrire(liste, J.trouve ? niv.mystere : '?') + ' = ' + (cache && J.phase !== 'question' ? '?' : Math.abs(P.moment(liste))); }
    J.dessiner = function (c) {
      var i;
      if (J.amis) J.amis.forEach(function (a) { dessinerVoyageur(c, a); });
      dessinerVoyageur(c, J.voyageur);
      // les poids de gauche et ceux qu'on a accrochés
      niv.posees.forEach(function (q) { var a = J.vers(q.d * U, 7); c.strokeStyle = C.encre; c.lineWidth = 3; D.poids(c, a[0], a[1], q.m ? 4 : q.p, K, q.m && !J.trouve ? '?' : q.m ? String(q.p) : ''); });
      J.poids.forEach(function (q) { if (q.d && !(J.prise && J.prise.q === q)) D.poids(c, q.x, q.y, q.p, K); });
      J.dessinerBras(c, function (c2) {
        c2.font = '800 17px "Baloo 2", system-ui, sans-serif'; c2.textAlign = 'center'; c2.textBaseline = 'middle';
        for (i = -niv.bras; i <= niv.bras; i++) if (i) {
          var vise = J.prise && J.prise.vise === i;
          c2.fillStyle = vise ? C.jaune : '#fff8ea'; c2.beginPath(); c2.arc(i * U, -1, vise ? 15 : 11.5, 0, PI * 2); c2.fill(); c2.strokeStyle = C.encre; c2.lineWidth = 2.5; c2.stroke();
          c2.fillStyle = C.encre; c2.fillText(Math.abs(i), i * U, 0.5);
        }
      });
      if (J.bloque && J.phase !== 'marche' && !J.gagne) {      // les deux cales qui tiennent le bras
        [-1, 1].forEach(function (s) { c.fillStyle = C.corail; D.rr(c, J.PX + s * 262 - 7, P.SOL + 14, 14, 30, 5); c.fill(); c.fillStyle = C.encre; D.rr(c, J.PX + s * 262 - 12, P.SOL + 12, 24, 7, 3); c.fill(); c.strokeStyle = C.encre; c.lineWidth = 4; c.beginPath(); c.moveTo(J.PX + s * 262, P.SOL + 44); c.lineTo(J.PX + s * 284, P.SOL + 60); c.stroke(); });
      }
      var dr = J.poids.filter(function (q) { return q.d; }).concat(aDroite);
      etiquette(c, J.PX - ECART, P.SOL - 86, somme(aGauche), '#fff8ea');
      etiquette(c, J.PX + ECART, P.SOL - 86, dr.length ? somme(dr) : '? × ? = ?', dr.length && P.moment(charges()) === 0 && (!niv.mystere || J.phase !== 'jeu') ? '#bdf0c9' : '#fff8ea');
    };
    J.dessinerDevant = function (c) {
      if (J.phase === 'question') return;
      D.barge(c, J.barge.x, J.barge.y, J.barge.l, J.barge.h, T);
      J.poids.forEach(function (q) { if (!q.d && !(J.prise && J.prise.q === q)) D.poids(c, q.x, q.y, q.p, 1); });
      if (J.prise) D.poids(c, J.prise.x, J.prise.y - 20, J.prise.q.p, 1.08);
      if (J.indiceVu && J.phase === 'jeu') {
        var k = 0; J.poids.forEach(function (q, i) { if (k < J.indiceVu && q.d !== niv.solution[i]) { k++; var a = J.vers(niv.solution[i] * U, 7); c.globalAlpha = 0.45 + 0.25 * Math.sin(T * 5); D.poids(c, a[0], a[1], q.p, K); c.globalAlpha = 1; } });
      }
    };
    function chevillePres(x, y) { var best = 0, bd = 60; for (var d = 1; d <= niv.bras; d++) { var a = J.vers(d * U, 7), dd = hyp(x - a[0], (y - a[1]) * 0.35); if (dd < bd && y < 585) { bd = dd; best = d; } } return best; }
    J.bas = function (x, y) {
      if (J.phase !== 'jeu') return;
      var q = J.poids.filter(function (k) { var h = D.hauteurPoids(k.p); return Math.abs(x - k.x) < 38 && y > k.y - 14 && y < k.y + h + 14; })[0];
      if (q) { J.prise = { q: q, x: x, y: y, x0: x, y0: y, vise: 0, bouge: false, avant: q.d }; q.d = 0; J.touche = true; son.pop(); }
    };
    J.bouge = function (x, y) { var g = J.prise; if (!g) return; g.x = x; g.y = y; if (hyp(x - g.x0, y - g.y0) > 12) g.bouge = true; g.vise = chevillePres(x, y); };
    J.haut = function (x, y) {
      var g = J.prise; J.prise = null; if (!g) return;
      g.q.x = x; g.q.y = y - 20;
      var d = g.bouge ? chevillePres(x, y) : 0;
      if (!g.bouge && !g.avant) { for (d = 1; d <= niv.bras && pendus(d).length; d++); if (d > niv.bras) d = 1; }      // un simple toucher : première cheville libre
      if (d) { g.q.d = d; g.q.etat = 'pendu'; son.toc(); message(''); } else rendre(g.q);
    };
    J.tester = function () { if (J.phase !== 'jeu') return; J.phase = 'essai'; J.tEssai = 0; J.bloque = false; son.pop(); majBoutons(); };
    J.indice = function () { J.indiceVu = Math.min(n, (J.indiceVu || 0) + 1); son.pop(); };
    return J;
  };

  // ---------- le pont de poutres (7 ans) ----------
  function gainAff(d) { return 1 + 5 / (1 + d * d / 9); }      // on grossit les petites flexions pour qu'elles se voient
  function aff(n) { var dx = n.x - n.x0, dy = n.y - n.y0, k = gainAff(hyp(dx, dy)); return [n.x0 + dx * k, n.y0 + dy * k]; }
  creer.pont = function (niv) {
    var g = P.geometrie(niv), pts = P.points(niv);
    var J = { niv: niv, g: g, zoom: niv.forme ? 1.25 : [1, 1, 1.3, 1.2, 1.1, 1, 1][niv.portee], sc: decorDe(g.xG, g.xD), poutres: [], essai: null, dernier: null, indices: 0, cable: niv.budget ? 0 : 1, sel: null, glisse: null, erreurs: 0, lu: 0, acc: 0,
      boutons: { tester: true, effacer: true, indice: !niv.libre } };
    niv.ancres.forEach(function (a) { if (a[1] > 0 && ((a[0] > 0 && a[0] < niv.portee) || niv.retrait)) J.sc.rochers.push({ x: g.x(a[0]), y: g.y(a[1]) + 6, l: 64 }); });
    pts.forEach(function (q) { q.x = g.x(q.c); q.y = g.y(q.r); });
    var listeV = niv.libre ? [0, 1, 2, 3].map(P.vehiculeLibre) : niv.vehicules.map(P.vehicule);
    function proche(x, y, rayon) { var best = null, bd = rayon; pts.forEach(function (q) { var d = hyp(x - q.x, y - q.y); if (d < bd) { bd = d; best = q; } }); return best; }
    function voisins(a, b) { return a !== b && Math.abs(a.c - b.c) <= 1 && Math.abs(a.r - b.r) <= 1; }
    function estFixe(p) { return niv.fixes.some(function (f) { return P.memePoutre(f, p); }); }
    function rang(p) { for (var i = 0; i < J.poutres.length; i++) if (P.memePoutre(J.poutres[i], p)) return i; return -1; }
    var LB = niv.budget && niv.cables ? 360 : 300, XB = 600 - LB / 2;      // l'établi ; avec deux matières, chacune y a son côté
    function poses(cable) { return J.poutres.filter(function (p) { return !!p[4] === !!cable; }).length; }
    function reste(cable) { return (cable ? niv.cables || 0 : niv.budget) - poses(cable); }
    function ajouter(a, b) {
      var p = [a.c, a.r, b.c, b.r], essai; J.touche = true; if (J.cable) p.push(1);
      if (estFixe(p)) return son.boing();
      var k = rang(p);
      if (k >= 0 && !!J.poutres[k][4] === !!J.cable) { J.poutres.splice(k, 1); son.pop(); J.dernier = null; return; }
      essai = J.poutres.filter(function (q, i) { return i !== k; }).concat([p]);      // sur une pièce de l'autre matière, on la remplace
      if (!P.permis(niv, essai)) {
        son.boing(); J.secoue = 0.5;
        message(niv.pieces && P.cout(essai) > niv.pieces ? 'Il te reste ' + (niv.pieces - P.cout(J.poutres)) + ' pièces, et cette poutre en coûte ' + P.prix(p) + '. Touche une poutre pour la reprendre.'
          : J.cable ? 'Tu as utilisé tous tes câbles. Touche un câble pour le reprendre.' : 'Tu as utilisé toutes tes poutres. Touche une poutre pour la reprendre.'); return;
      }
      if (k >= 0) J.poutres.splice(k, 1);
      J.poutres.push(p); J.dernier = null; son.toc(); message('');
    }
    J.bas = function (x, y) {
      if (J.essai || J.demo) return;
      if (niv.budget && niv.cables && y > BARGE_Y && Math.abs(x - 600) < LB / 2) { J.cable = x > 600 ? 1 : 0; J.sel = null; son.pop(); return; }
      J.glisse = { de: proche(x, y, 40), x: x, y: y, x0: x, y0: y, vers: null }; son.reveil(); };
    J.bouge = function (x, y) {
      var G = J.glisse; if (!G || !G.de) return; G.x = x; G.y = y; G.vers = null;
      if (hyp(x - G.de.x, y - G.de.y) > 34) { var bd = 70; pts.forEach(function (q) { if (voisins(G.de, q)) { var d = hyp(x - q.x, y - q.y); if (d < bd) { bd = d; G.vers = q; } } }); }
    };
    J.haut = function (x, y) {
      var G = J.glisse; J.glisse = null; if (!G) return;
      if (G.de && G.vers) { ajouter(G.de, G.vers); J.sel = null; return; }
      if (hyp(x - G.x0, y - G.y0) > 14) return;
      if (G.de) { if (J.sel && voisins(J.sel, G.de)) { ajouter(J.sel, G.de); J.sel = null; } else { J.sel = J.sel === G.de ? null : G.de; son.pop(); } return; }
      var best = -1, bd = 20;      // toucher une poutre posée la reprend
      J.poutres.forEach(function (p, i) { var x1 = g.x(p[0]), y1 = g.y(p[1]), x2 = g.x(p[2]), y2 = g.y(p[3]), u = borne(((x - x1) * (x2 - x1) + (y - y1) * (y2 - y1)) / ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)), 0, 1), d = hyp(x - x1 - u * (x2 - x1), y - y1 - u * (y2 - y1)); if (d < bd) { bd = d; best = i; } });
      if (best >= 0) { J.poutres.splice(best, 1); J.dernier = null; son.pop(); }
      J.sel = null;
    };
    J.tester = function () {
      if (J.essai) return;
      J.essai = P.creerEssai(niv, J.poutres, niv.libre ? Array.apply(null, Array(12)).map(function (_, i) { return P.vehiculeLibre(i); }) : null);
      J.lu = 0; J.acc = 0; J.sel = null; J.finVu = false; J.dernier = null; message(''); son.pop(); majBoutons();
    };
    J.effacer = function () { if (J.essai) return; J.poutres = []; J.dernier = null; J.sel = null; J.indices = 0; son.pop(); message(''); };
    J.indice = function () { if (J.essai) return; J.indices++; son.pop(); };
    function finEssai() {
      var E = J.essai, d = { efforts: {}, casses: {}, mous: {} }, mous = 0;
      E.T.b.forEach(function (b) { if (!b.ref) return; var k = b.ref.join(','); d.efforts[k] = b.effortMax; if (b.casse) d.casses[k] = true; if (b.cable && b.effortMax < 0.03) { d.mous[k] = true; mous++; } });
      J.dernier = d; J.essai = null; J.erreurs++; majBoutons();
      if (niv.libre) {
        var n = E.i; if (n > (memo[7].record || 0)) { memo[7].record = n; garder(); }
        if (n > 0) { confettis(600, 300, 40); son.bravo(); }
        montrerBravo(n === 0 ? 'Plouf !' : n === 1 ? '1 véhicule est passé !' : n + ' véhicules sont passés !', (n === 0 ? 'Le premier véhicule est tombé. Les poutres rouges ont trop forcé : ajoute des triangles.' : 'Puis le pont a cédé. Les poutres rouges sont celles qui ont le plus forcé.') + ' Ton record : ' + (memo[7].record || 0) + '.', false, 'Améliorer');
        return;
      }
      message(mous ? (mous > 1 ? 'Des câbles sont restés tout mous' : 'Un câble est resté tout mou') + ' : un câble ne sait que tirer. Attache-le plus haut que ce qu’il doit retenir.'
        : E.cause === 'plie' ? (niv.forme ? 'Le carré s’est couché ! Une poutre en travers le changerait en deux triangles.' : 'Le pont s’est plié : il reste un endroit sans triangle.')
        : E.cause === 'trou' ? 'Il manque un morceau de route.'
        : Object.keys(d.casses).length && !J.poutres.length ? 'Crac ! Le tablier tout seul est trop souple. Soutiens-le avec des ' + (niv.budget ? 'poutres.' : 'câbles.') : 'Crac ! La poutre rouge a trop forcé. Soulage-la avec un triangle de plus.', true);
    }
    J.maj = function (dt) {
      if (J.secoue) J.secoue = Math.max(0, J.secoue - dt);
      var E = J.essai; if (!E) return;
      J.acc += dt; var n = 0;
      while (J.acc >= 1 / 60 && n++ < 3) { E.pas(1 / 60); J.acc -= 1 / 60; }
      if (n >= 3) J.acc = 0;
      E.mobiles.forEach(function (m) { if (m.etat === 'arrive') m.x += P.VITESSE * dt; });
      for (; J.lu < E.evenements.length; J.lu++) {
        var ev = E.evenements[J.lu];
        if (ev.type === 'casse') {
          son.crac(); eclats(ev.x, ev.y, 8); if (!calme) secousse = 0.25;
          var b = E.T.b[ev.poutre], a = E.T.n[b.a], c2 = E.T.n[b.b], ang = Math.atan2(c2.y - a.y, c2.x - a.x);
          [0.25, 0.75].forEach(function (u, i) { parts.push({ k: 'bout', x: lerp(a.x, c2.x, u), y: lerp(a.y, c2.y, u), vx: (i ? 1 : -1) * 40, vy: -60, vie: 2.2, rot: ang, vr: (i ? 1 : -1) * 3, l: b.L / 2 - 6, route: b.route }); });
        } else if (ev.type === 'plouf') { eclabousser(ev.x, ev.gros); son.rire(); }
        else if (ev.type === 'passe') { if (!J.demo) { son.klaxon(); etoiles(g.xD + 60, P.SOL - 50, 8); } }
        else if (ev.type === 'pose') son.toc();
      }
      var maxi = 0; E.T.b.forEach(function (b) { if (!b.casse && b.effort > maxi) maxi = b.effort; }); J.effort = maxi;
      if (maxi > 0.8 && Math.random() < dt * 5) son.grince();
      if (E.fini() && !J.finVu) {
        J.finVu = true;
        if (J.demo) apres(2.5, function () { J.essai = null; J.tester(); });
        else if (E.etat === 'reussi') { if (niv.libre) apres(1, function () { if (J.essai === E) { J.essai = null; majBoutons(); memo[7].record = 12; garder(); montrerBravo('Incassable !', 'Douze véhicules sont passés, même les camions les plus chargés. Quel pont !', false, 'Continuer'); } }); else if (niv.demande) apres(0.6, function () { if (J.essai === E) interroger(E); }); else gagner(); }
        else apres(1.6, function () { if (J.essai === E) finEssai(); });
      }
    };
    // tirée ou poussée ? La question porte sur la poutre qui a le plus forcé dans le sens voulu (sinon, sur la plus chargée)
    function interroger(E) {
      var b = P.poutreDemandee(E, niv.demande), tire = b.pointe > 0; J.montree = b;
      demander({ texte: 'Regarde la poutre qui brille. Au passage du plus lourd, était-elle tirée ou poussée ?', bonne: tire ? 0 : 1, suite: function () { J.montree = null; gagner(); },
        choix: [['Tirée ← →', 'Non : ses deux bouts se rapprochaient, elle était écrasée. Un câble à sa place serait devenu tout mou.'], ['Poussée → ←', 'Non : ses deux bouts s’éloignaient, elle était étirée. Un câble aurait suffi à sa place.']] });
    }
    function dessinerMobile(c, m, E) {
      var humeur = m.etat === 'chute' ? (m.plouf ? 'rire' : 'peur') : (J.effort > 0.85 && m.etat === 'roule' ? 'peur' : 'content');
      var y = m.y; if (m.etat === 'roule' && !m.def.sauteur) y = P.SOL + (m.y - P.SOL) * gainAff(m.y - P.SOL);
      if (m.def.sauteur) { if (m.plouf) return D.nageur(c, 'grenouille', m.x, T); D.animal(c, 'grenouille', m.x, y, 1, { enLair: m.phase === 1 || m.phase === 3, humeur: humeur, angle: m.etat === 'chute' ? m.angle : 0 }); return; }
      if (m.plouf) { c.globalAlpha = 0.9; D.vehicule(c, m.def, m.x, Math.min(m.y, P.EAU + 34), m.angle, 'rire'); c.globalAlpha = 1; D.nageur(c, m.def.animal, m.x + 54, T + 1); return; }
      D.vehicule(c, m.def, m.x, y, m.angle * (m.etat === 'roule' ? gainAff(Math.abs(m.angle) * 30) : 1), humeur);
    }
    J.dessiner = function (c) {
      var E = J.essai, i;
      (niv.mats || []).forEach(function (k) { var bord = k === 0 || k === niv.portee, haut = Math.min.apply(null, niv.ancres.map(function (a) { return a[0] === k ? a[1] : 0; })); D.mat(c, g.x(k), g.y(haut), bord ? P.SOL + 4 : P.H + 40); });
      if (E) {
        var Tr = E.T, pos = Tr.n.map(aff);
        [false, true].forEach(function (route) {
          Tr.b.forEach(function (b) {
            if (b.casse || b.route !== route) return;
            var a = pos[b.a], d = pos[b.b], tr = b.effort > 0.8 && !calme ? (Math.random() - 0.5) * 2.4 : 0;
            if (J.montree === b) { c.strokeStyle = C.violet; c.lineWidth = 28 + 5 * Math.sin(T * 5); c.lineCap = 'round'; c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(d[0], d[1]); c.stroke(); }
            D.poutre(c, a[0] + tr, a[1] + tr, d[0] + tr, d[1] - tr, { effort: b.effort, route: route, cable: b.cable, mou: b.cable ? Math.min(26, Math.max(0, b.L - hyp(d[0] - a[0], d[1] - a[1])) * 2 + (b.effort < 0.01 ? 5 : 0)) : 0 });
          });
        });
        Tr.n.forEach(function (n, k) { D.boulon(c, pos[k][0], pos[k][1], n.fixe); });
        E.mobiles.forEach(function (m) { dessinerMobile(c, m, E); });
      } else {
        var d = J.dernier;
        niv.fixes.forEach(function (p) { var k = p.join(','); if (d && d.casses[k]) return; D.poutre(c, g.x(p[0]), g.y(p[1]), g.x(p[2]), g.y(p[3]), { route: p[1] === 0 && p[3] === 0, fixe: true, effort: d ? d.efforts[k] : undefined }); });
        if (d) niv.fixes.forEach(function (p) { if (d.casses[p.join(',')]) { c.globalAlpha = 0.35; D.poutre(c, g.x(p[0]), g.y(p[1]), g.x(p[2]), g.y(p[3]), { route: p[1] === 0 && p[3] === 0, effort: 1 }); c.globalAlpha = 1; } });
        if (J.indices && !J.demo) {      // l'indice : des poutres fantômes
          var k2 = 0; niv.solution.forEach(function (p) { if (k2 < J.indices && (rang(p) < 0 || !J.poutres[rang(p)][4] !== !p[4])) { k2++; c.globalAlpha = 0.5 + 0.3 * Math.sin(T * 5); D.poutre(c, g.x(p[0]), g.y(p[1]), g.x(p[2]), g.y(p[3]), { fantome: true, cable: p[4] }); c.globalAlpha = 1; } });
        }
        J.poutres.forEach(function (p) { var k = p.join(','); D.poutre(c, g.x(p[0]), g.y(p[1]), g.x(p[2]), g.y(p[3]), { effort: d ? d.efforts[k] : undefined, cable: p[4], mou: d && d.mous[k] ? 16 : 0 }); });
        if (!J.demo) pts.forEach(function (q) {
          var pris = q.ancre || niv.fixes.some(function (p) { return (p[0] === q.c && p[1] === q.r) || (p[2] === q.c && p[3] === q.r); }) || J.poutres.some(function (p) { return (p[0] === q.c && p[1] === q.r) || (p[2] === q.c && p[3] === q.r); });
          var vif = q === J.sel || (J.glisse && (J.glisse.de === q || J.glisse.vers === q));
          if (vif) { c.fillStyle = 'rgba(255,201,60,.6)'; c.beginPath(); c.arc(q.x, q.y, 22 + 3 * Math.sin(T * 6), 0, PI * 2); c.fill(); }
          if (pris) D.boulon(c, q.x, q.y, q.ancre, vif);
          else { c.fillStyle = 'rgba(255,255,255,.85)'; c.beginPath(); c.arc(q.x, q.y, 7, 0, PI * 2); c.fill(); c.strokeStyle = 'rgba(43,37,64,.55)'; c.lineWidth = 2.5; c.stroke(); }
        });
        var G = J.glisse;
        if (G && G.de) { if (G.vers) { c.globalAlpha = 0.75; D.poutre(c, G.de.x, G.de.y, G.vers.x, G.vers.y, { cable: J.cable }); c.globalAlpha = 1; } else if (hyp(G.x - G.de.x, G.y - G.de.y) > 14) { c.strokeStyle = C.encre; c.lineWidth = 4; c.setLineDash([8, 8]); c.beginPath(); c.moveTo(G.de.x, G.de.y); c.lineTo(G.x, G.y); c.stroke(); c.setLineDash([]); } }
        if (!J.demo) listeV.forEach(function (v, k) { var x = g.xG - 130 - 125 * k; if (v.sauteur) D.animal(c, 'grenouille', x + 60, P.SOL - Math.abs(Math.sin(T * 3)) * 5, 1, {}); else D.vehicule(c, v, x, P.SOL, 0, 'content'); });
      }
    };
    J.dessinerDevant = function (c) {
      if (J.demo || J.phase === 'question') return;
      var l = LB, x = XB, y = D.barge(c, x, BARGE_Y + 16, l, 70, T), i;
      c.textBaseline = 'middle'; c.fillStyle = C.encre;
      if (J.essai) {      // la jauge d'effort
        c.font = '800 19px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'left'; c.fillText('Effort', x + 22, y + 28);
        c.fillStyle = 'rgba(43,37,64,.25)'; D.rr(c, x + 92, y + 17, 186, 20, 10); c.fill();
        c.fillStyle = D.couleurEffort(J.effort || 0); D.rr(c, x + 92, y + 17, Math.max(20, 186 * Math.min(1, J.effort || 0)), 20, 10); c.fill();
      } else {
        var dx = J.secoue ? Math.sin(J.secoue * 50) * 5 : 0, nb = reste(J.cable);
        if (niv.budget && niv.cables) {      // deux matières : on touche celle qu'on veut poser
          [0, 1].forEach(function (k) {
            var xk = x + 10 + k * (l / 2 - 5), pris = J.cable === k, dk = pris ? dx : 0;
            if (pris) { c.fillStyle = C.jaune; D.rr(c, xk, y + 8, l / 2 - 15, 47, 10); c.fill(); }
            D.poutre(c, xk + 14 + dk, y + 42, xk + 32 + dk, y + 20, { cable: k });
            c.fillStyle = C.encre; c.font = '800 21px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'left'; c.fillText((k ? 'Câbles : ' : 'Poutres : ') + reste(k), xk + 46 + dk, y + 32);
          });
          return;
        }
        c.font = '800 21px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'left';
        if (niv.pieces) { c.fillText('Pièces : ' + (niv.pieces - P.cout(J.poutres)), x + 22 + dx, y + 28); c.font = '700 17px "Baloo 2", system-ui, sans-serif'; c.fillText('│ = 10    ╱ = 14', x + 168, y + 28); return; }
        c.fillText(J.cable ? (nb ? 'Câbles : ' + nb : 'Plus de câble') : nb > 1 ? 'Poutres : ' + nb : nb === 1 ? 'Poutre : 1' : 'Plus de poutre', x + 22 + dx, y + 28);
        for (i = 0; i < Math.min(nb, 9); i++) D.poutre(c, x + 168 + i * 13 + dx, y + 40, x + 176 + i * 13 + dx, y + 16, { cable: J.cable });
        if (nb > 9) { c.fillStyle = C.encre; c.fillText('…', x + 288, y + 28); }
      }
    };
    return J;
  };

  // =====================================================================================================
  //  LES ÉCRANS
  // =====================================================================================================
  function ecran(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'bravo', 'final'].forEach(function (id) { $(id).hidden = id !== (nom === 'titre' ? 'accueil' : nom); });
    $('maison').hidden = nom === 'titre' || nom === 'carte';
    majBoutons();
  }
  function majBoutons() {
    var b = (jeu && jeu.boutons) || {}, enJeu = document.body.dataset.ecran === 'jeu';
    if (jeu && jeu.phase === 'question') b = {}; else $('reponses').innerHTML = '';
    $('reponses').hidden = !(enJeu && jeu && jeu.phase === 'question');
    $('tester').hidden = !(enJeu && b.tester); $('effacer').hidden = !(enJeu && b.effacer); $('indice').hidden = !(enJeu && b.indice);
    var occupe = !!(jeu && (jeu.essai || (jeu.phase && jeu.phase !== 'jeu')));
    $('tester').disabled = occupe; $('effacer').disabled = occupe; $('indice').disabled = occupe;
  }
  function message(texte, alerte) {
    if (!jeu || !age || age === '4') return;
    var c = $('consigne'); $('texte').textContent = texte || jeu.niv.consigne || '';
    c.classList.remove('alerte'); if (texte && alerte) { void c.offsetWidth; c.classList.add('alerte'); }
  }
  // 4 ans : les planches, les blocs et les animaux ne sont jamais rangés deux fois pareil sur la barge, pour qu'on ne
  // réussisse pas en retenant « c'est celle de droite ». La solution suit le mélange.
  function melanger(niv) {
    var liste = niv.type === 'pile' ? niv.blocs : niv.choix, ordre = [], copie = {}, i, j, t, k;
    if (age !== '4' || niv.libre || !liste) return niv;
    for (i = 0; i < liste.length; i++) ordre.push(i);
    for (i = ordre.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); t = ordre[i]; ordre[i] = ordre[j]; ordre[j] = t; }
    for (k in niv) copie[k] = niv[k];
    function place(ancien) { return ordre.indexOf(ancien); }
    if (niv.type === 'pile') { copie.blocs = ordre.map(function (a) { return niv.blocs[a]; }); copie.ordre = niv.ordre.map(place); }
    else { copie.choix = ordre.map(function (a) { return niv.choix[a]; }); if (niv.solution) copie.solution = niv.solution.map(place); }
    return copie;
  }
  function ouvrir(i) {
    index = i; var niv = melanger(i === 'libre' ? CH.libre[age] : CH[age][i]);
    parts = []; minuteries = []; fete = null; taire();
    BARGE_Y = debout() ? 660 : 598; jeu = creer[niv.type](niv);
    document.body.dataset.age = age;
    $('consigne').hidden = false; $('titre').textContent = niv.titre || ''; $('texte').textContent = niv.consigne || niv.dire || ''; $('consigne').classList.remove('alerte');
    $('num').hidden = false; $('num').textContent = i === 'libre' ? '★' : (i + 1) + ' / ' + CH[age].length;
    ecran('jeu'); tailler();
    annoncer(niv.dire, 0.5);
  }
  function montrerBravo(titre, texte, suivant, motRefaire, voix) {
    $('bravoTitre').textContent = titre; $('bravoTexte').textContent = texte || '';
    $('suivant').hidden = !suivant; $('refaire').querySelector('.mot').textContent = motRefaire || 'Refaire';
    $('refaire').dataset.garde = motRefaire ? '1' : '';
    document.body.dataset.ecran = 'bravo'; $('bravo').hidden = false; majBoutons(); annoncer(voix, 0.3);
    if (suivant) $('suivant').focus({ preventScroll: true });
  }
  function montrerFinal() {
    var adresse = '';
    try { if (window.Paquet) adresse = window.Paquet.donner(age === '4' ? '4' : '7', 'ponts-' + age + '-' + new Date().toISOString().slice(0, 10)); } catch (e) {}
    $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
    $('finalTexte').textContent = age === '4' ? 'Les animaux traversent la rivière grâce à toi.' : age === '9' ? 'Poutres, câbles, pièces et leviers : tu sais maintenant penser comme un ingénieur !' : 'Dix chantiers réussis : tu connais maintenant les secrets des ponts qui tiennent !';
    son.fanfare(); confettis(600, 200, 90);
    ecran('final');
    annoncer('Bravo ! Tous les ponts sont construits. ' + $('finalTexte').textContent + (adresse ? ' Tu as gagné un paquet de cartes : touche les cartes pour l’ouvrir.' : ' Pour jouer encore, touche le bouton vert.'), 1.4);
  }
  function montrerCarte() {
    taire(); var ol = $('pierres'), faits = memo[age].faits, prochain = 0;
    while (faits.indexOf(prochain) >= 0) prochain++;
    if (prochain < CH[age].length) { for (var saut = dAvance(age); saut < CH[age].length && faits.indexOf(saut) >= 0;) saut++; if (saut < CH[age].length) prochain = Math.max(prochain, saut); }      // les chantiers trop faciles restent ouverts, on propose le bon
    majSeries();
    ol.innerHTML = '';
    CH[age].forEach(function (niv, i) {
      var li = document.createElement('li'), b = document.createElement('button');
      b.type = 'button'; b.textContent = i + 1; b.disabled = i > prochain;
      b.className = faits.indexOf(i) >= 0 ? 'fait' : i === prochain ? 'ici' : '';
      b.setAttribute('aria-label', 'Chantier ' + (i + 1) + (faits.indexOf(i) >= 0 ? ', réussi' : i > prochain ? ', pas encore ouvert' : ''));
      b.addEventListener('click', function () { son.pop(); ouvrir(i); });
      li.appendChild(b); ol.appendChild(li);
    });
    document.body.dataset.age = age;
    lancerDemo(); ecran('carte');
    annoncer(prochain < CH[age].length ? 'Voici les chantiers. Touche le caillou rouge qui bouge !' : 'Tous les chantiers sont finis ! Touche le caillou que tu veux refaire, ou le bouton vert pour construire une grande tour.', 0.4);
  }
  function lancerDemo() {      // derrière l'accueil : le grand pont, et des véhicules qui passent
    var niv = CH[7][9]; parts = []; minuteries = []; fete = null;
    jeu = creer.pont(niv); jeu.demo = true; jeu.boutons = {}; jeu.poutres = niv.solution.slice(); jeu.tester(); tailler();
  }
  function portraits() {
    Array.prototype.forEach.call(document.querySelectorAll('[data-portrait]'), function (k) {
      var c = k.getContext('2d'); c.clearRect(0, 0, 220, 150);
      c.fillStyle = C.eau2; c.fillRect(0, 118, 220, 32); c.fillStyle = C.herbe; D.rr(c, -10, 104, 60, 60, 10); c.fill(); D.rr(c, 170, 104, 60, 60, 10); c.fill();
      if (k.dataset.portrait === '4') { D.planche(c, 30, 92, 160, 0, 13); D.animal(c, 'lapin', 82, 92, 1.1, { pas: 1 }); D.animal(c, 'souris', 150, 92, 1.1, { pas: 2.5 }); }
      else { [[40, 100, 110, 40], [110, 40, 180, 100], [110, 40, 110, 100]].forEach(function (p) { D.poutre(c, p[0], p[1], p[2], p[3], {}); }); D.poutre(c, 40, 100, 180, 100, { route: true }); [[40, 100], [180, 100], [110, 40], [110, 100]].forEach(function (p) { D.boulon(c, p[0], p[1], p[1] === 100 && p[0] !== 110); }); c.save(); c.scale(0.8, 0.8); D.vehicule(c, P.vehicule('voiture'), 112, 122, 0, 'content'); c.restore(); }
    });
  }

  // ---------- la boucle ----------
  function maj(dt) {
    T += dt;
    for (var i = minuteries.length - 1; i >= 0; i--) { var m = minuteries[i]; if ((m.t -= dt) <= 0) { minuteries.splice(i, 1); m.f(); } }
    if (jeu) jeu.maj(dt);
    if (fete) fete.t += dt;
    if (secousse) secousse = Math.max(0, secousse - dt);
    majParts(dt);
  }
  function premier() { return index === 'libre' || !CH[4].slice(0, index).some(function (n) { return n.type === jeu.niv.type; }); }
  function dessiner() {
    var c = ctx; if (!jeu) return;
    c.setTransform(1, 0, 0, 1, 0, 0); c.drawImage(arriere, 0, 0);
    var t = calme ? 0 : T;
    monde(c, V0); D.nuages(c, V0, t);
    monde(c); if (secousse) c.translate((Math.random() - 0.5) * 10 * secousse * 4, (Math.random() - 0.5) * 10 * secousse * 4);
    if (fete) D.arcEnCiel(c, 600, P.SOL + 30, fete.r + 60, calme ? 1 : fete.t / 1.1);
    c.save(); c.beginPath(); c.rect(jeu.sc.xG - 2, P.EAU - 20, jeu.sc.xD - jeu.sc.xG + 4, P.H - P.EAU + 40); c.clip(); D.eau(c, V, t); c.restore();
    c.save(); c.setTransform(1, 0, 0, 1, 0, 0); c.drawImage(avant, 0, 0); c.restore();
    jeu.dessiner(c);
    c.save(); c.beginPath(); var yy;      // l'eau de devant s'arrête aux parois
    for (yy = P.EAU - 26; yy <= P.H + 26; yy += 26) c.lineTo(D.paroi(jeu.sc.xG, -1, yy) + 1, yy);
    for (yy = P.H + 26; yy >= P.EAU - 26; yy -= 26) c.lineTo(D.paroi(jeu.sc.xD, 1, yy) - 1, yy);
    c.clip(); D.vagues(c, V, t); if (P.H > 860) D.profondeurs(c, jeu.sc.xG, jeu.sc.xD, BARGE_Y + 130, t); c.restore();
    if (jeu.dessinerDevant) jeu.dessinerDevant(c);
    dessinerParts(c);
    // la main qui montre le geste, tant que l'enfant de 4 ans n'a rien touché
    // (seulement au premier chantier de chaque sorte : après, elle donnerait la réponse)
    if (age === '4' && premier() && jeu.montre && !jeu.touche && !jeu.prise && jeu.phase === 'jeu' && document.body.dataset.ecran === 'jeu') {
      var u = (T % 2.6) / 1.7; if (u <= 1.15) { var k = doux(Math.min(1, u)); D.main(c, lerp(jeu.montre.de[0], jeu.montre.vers[0], k) + 8, lerp(jeu.montre.de[1], jeu.montre.vers[1], k) + 34 - 40 * Math.sin(k * PI), 1.25); }
    }
  }
  var dernier = 0, tourne = false;
  function image(ts) {
    tourne = false; if (document.hidden) return;           // onglet caché : la boucle s'arrête, elle repart au retour
    var ecart = ts - dernier, dt = Math.min(0.05, ecart / 1000 || 0); dernier = ts;
    maj(dt); dessiner(); if (dernier && ecart) surveiller(ecart);
    boucle();
  }
  function boucle() { if (!tourne) { tourne = true; requestAnimationFrame(image); } }

  // ---------- doigt et souris ----------
  function versMonde(e) { return [(e.clientX - V.ox) / V.s, (e.clientY - V.oy) / V.s]; }
  var doigt = null;
  cv.addEventListener('pointerdown', function (e) {
    if (doigt !== null || !jeu || !jeu.bas || document.body.dataset.ecran !== 'jeu') return;
    doigt = e.pointerId; try { cv.setPointerCapture(e.pointerId); } catch (x) {}
    var p = versMonde(e); jeu.bas(p[0], p[1]); e.preventDefault();
  });
  cv.addEventListener('pointermove', function (e) { if (e.pointerId !== doigt || !jeu) return; var p = versMonde(e); jeu.bouge(p[0], p[1]); });
  function lacher(e) { if (e.pointerId !== doigt) return; doigt = null; if (!jeu) return; var p = versMonde(e); jeu.haut(p[0], e.type === 'pointercancel' ? 9999 : p[1]); majBoutons(); }
  cv.addEventListener('pointerup', lacher); cv.addEventListener('pointercancel', lacher);
  cv.addEventListener('contextmenu', function (e) { e.preventDefault(); });

  // ---------- boutons ----------
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { age = choisirPorte(b.dataset.age); son.pop(); montrerCarte(); }); });
  [['plusFacile', -1], ['plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { age = SERIES[SERIES.indexOf(age) + x[1]]; son.pop(); montrerCarte(); }); });
  $('changer').addEventListener('click', function () { taire(); age = null; annoncer(''); delete document.body.dataset.age; ecran('titre'); });
  $('libre').addEventListener('click', function () { son.pop(); ouvrir('libre'); });
  $('finLibre').addEventListener('click', function () { ouvrir('libre'); });
  $('finCarte').addEventListener('click', montrerCarte);
  $('maison').addEventListener('click', function () { son.pop(); montrerCarte(); });
  $('suivant').addEventListener('click', function () { son.pop(); ouvrir(index + 1); });
  $('refaire').addEventListener('click', function () { son.pop(); if ($('refaire').dataset.garde) { $('bravo').hidden = true; document.body.dataset.ecran = 'jeu'; if (jeu.gagne) { jeu.gagne = false; fete = null; } majBoutons(); } else ouvrir(index); });
  $('tester').addEventListener('click', function () { if (jeu && jeu.tester) jeu.tester(); });
  $('effacer').addEventListener('click', function () { if (jeu && jeu.effacer) jeu.effacer(); });
  $('indice').addEventListener('click', function () { if (jeu && jeu.indice) jeu.indice(); });
  $('redire').addEventListener('click', function () { parler(annonce); });
  function majSon() { $('son').setAttribute('aria-pressed', memo.son ? 'false' : 'true'); $('son').setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (memo.son) son.pop(); else taire(); });
  majSon();

  window.addEventListener('resize', tailler);
  window.addEventListener('orientationchange', tailler);
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); else { dernier = 0; lentes.length = 0; boucle(); } });
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { portraits(); });
  lancerDemo(); tailler(); portraits(); ecran('titre');
  boucle();
  // pour les essais automatiques (Playwright) : l'état du chantier, rien de plus
  window.__ponts = { aller: function (a, i) { age = a; ouvrir(i); }, etat: function () { return { age: age, index: index, ecran: document.body.dataset.ecran, phase: jeu && jeu.phase, essai: !!(jeu && jeu.essai), gagne: !!(jeu && jeu.gagne), erreurs: jeu && jeu.erreurs, etabli: BARGE_Y + 47, vue: { s: V.s, ox: V.ox, oy: V.oy } }; }, jeu: function () { return jeu; } };
})();
