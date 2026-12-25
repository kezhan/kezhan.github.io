// L’atelier des engrenages : le déroulé du jeu (écrans, ateliers, sons, voix, gestes, récompenses).
// La mécanique est dans sim.js, les défis dans defis.js, les dessins dans dessin.js, les scènes dans etabli.js et scenes.js.
// Rien ne sort du navigateur : la progression et le réglage du son restent dans localStorage.
(function () {
  'use strict';
  var D = window.Defis, G = window.Dessin, Scenes = window.Scenes;
  function $(s, r) { return (r || document).querySelector(s); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var FETE = ['#ffd24d', '#ff6b5e', '#2fb9a5', '#6fa8ff', '#ff9ad5', '#8f7be6'];

  var plateau = $('#plateau'), tiroir = $('#tiroir'), bd = $('#bandeau'), fil = $('#fil'), cmd = $('#commandes'), obj = $('#objectif');
  var memo = { muet: false, fait: { '4': {}, '7': {}, '9': {} }, final: {} }, SERIES = ['4', '7', '9'];
  SERIES.forEach(function (a) { D.ATELIERS[a].forEach(function (at) { memo.fait[a][at.cle] = 0; }); });
  // La première version du jeu rangeait, sous la même clé, une liste de 10 défis par âge (1 = réussi). On la reprend :
  // chaque ancien défi réussi compte pour un défi de l'établi qui enseigne la même chose.
  var ANCIENS = { '4': { roues: [0, 1, 2, 3, 4, 5], bascule: [6, 7], machines: [8, 9] },
    '7': { sens: [0, 1, 2], vitesse: [3, 4], leviers: [5], poulies: [6], plan: [7], machines: [8, 9] } };
  var CLE = 'engrenages-atelier';
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.muet = lu.muet === true;
      if (lu.final && typeof lu.final === 'object') SERIES.forEach(function (a) { if (lu.final[a] === true) memo.final[a] = true; });
      SERIES.forEach(function (a) {
        var f = (lu.fait || {})[a];
        D.ATELIERS[a].forEach(function (at) {
          var n = 0;
          if (Array.isArray(f)) ((ANCIENS[a] || {})[at.cle] || []).forEach(function (k) { if (f[k] === 1 || f[k] === true) n++; });
          else if (f && typeof f === 'object') n = Math.floor(+f[at.cle]) || 0;
          memo.fait[a][at.cle] = Math.max(0, Math.min(at.defis.length, n));
        });
      });
    }
  } catch (x) { /* navigation privée ou sauvegarde abîmée : on joue sans mémoire */ }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (x) { /* tant pis */ } }
  function fait(a, at) { return memo.fait[a][at.cle] || 0; }
  function fini(a, at) { return fait(a, at) >= at.defis.length; }

  /* ------------------------------------------------------------------ le niveau suit l’enfant (joueurs/joueurs.js) */
  // un niveau par établi ; sans joueur choisi, chaque porte garde sa série et tout reste ouvert
  var JR = window.Joueurs, ouvertes = {};
  var NIVEAUX = { '4': [3, 3.9, 4.7, 5.5], '7': [6, 6.5, 7, 7.5, 8, 8.5], '9': [8.8, 9.6, 10.4, 11.3, 12.2, 13.2] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return D.ATELIERS[a].every(function (at) { return fini(a, at); }); }
  function commencee(a) { return D.ATELIERS[a].some(function (at) { return fait(a, at) > 0; }); }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && commencee('9')) ? '9' : p; }
  function dAvance() {
    if (!joueur()) return 0;
    var porte = age === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) ouvertes[porte] = JR.avance(porte === '4' ? NIVEAUX['4'] : NIVEAUX['7'].concat(NIVEAUX['9']));
    return Math.max(0, Math.min(NIVEAUX[age].length - 1, (ouvertes[porte] || 0) - (age === '9' ? NIVEAUX['7'].length : 0)));
  }
  function propose() { var l = D.ATELIERS[age], a = dAvance(), k; for (k = 0; k < l.length; k++) if (!fini(age, l[(a + k) % l.length])) return (a + k) % l.length; return -1; }
  function majSeries() {
    var i = SERIES.indexOf(age);
    $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || commencee('9') || cran() >= 8.8);
  }

  var age = '4', atelier = null, num = 0, e = null, geste = null, fantome = null;
  var minuteries = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); }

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
  var AIR = [523, 587, 659, 523, 523, 587, 659, 523, 659, 698, 784, 784, 659, 698, 784, 784];   // la boîte à musique
  function son(q, n) {
    if (memo.muet) return;
    if (q === 'tic') note(560, 0, 0.07, 'triangle', 0.12, 760);
    else if (q === 'pose') { note(300, 0, 0.09, 'sine', 0.16, 520); note(900, 0.05, 0.06, 'triangle', 0.07); }
    else if (q === 'pop') note(520, 0, 0.1, 'sine', 0.12, 260);
    else if (q === 'cric') { note(180, 0, 0.04, 'square', 0.05); note(1300, 0.01, 0.03, 'triangle', 0.06); }
    else if (q === 'non') { note(260, 0, 0.14, 'sine', 0.12, 200); note(200, 0.13, 0.2, 'sine', 0.1, 160); }
    else if (q === 'bloc') { [0, 0.11, 0.22].forEach(function (t) { note(110, t, 0.07, 'square', 0.08); note(900, t + 0.01, 0.04, 'triangle', 0.05); }); }
    else if (q === 'aide') { note(880, 0, 0.1, 'sine', 0.07); note(1320, 0.09, 0.14, 'sine', 0.06); }
    else if (q === 'part') note(160, 0, 0.5, 'triangle', 0.09, 420);
    else if (q === 'ding') { note(1568, 0, 0.9, 'sine', 0.16); note(3136, 0, 0.5, 'sine', 0.05); note(2093, 0.02, 0.6, 'triangle', 0.04); }
    else if (q === 'toc') { note(190, 0, 0.1, 'triangle', 0.16, 110); }
    else if (q === 'boing') note(300, 0, 0.26, 'triangle', 0.12, 140);
    else if (q === 'roule') note(90, 0, n || 0.6, 'triangle', 0.05, 60);
    else if (q === 'note') { note(AIR[n % AIR.length] * 2, 0, 0.5, 'sine', 0.1); note(AIR[n % AIR.length] * 4, 0, 0.2, 'triangle', 0.025); }
    else if (q === 'oui') { note(660, 0, 0.12, 'sine', 0.1, 990); note(1320, 0.1, 0.18, 'sine', 0.07); }
    else if (q === 'bravo') [523, 659, 784, 1047, 1319].forEach(function (f, k) { note(f, k * 0.09, 0.32, 'triangle', 0.13); note(f * 2, k * 0.09 + 0.02, 0.2, 'sine', 0.04); });
    else if (q === 'fin') [523, 659, 784, 659, 784, 1047, 1319, 1568].forEach(function (f, k) { note(f, k * 0.14, 0.4, 'triangle', 0.13); note(f / 2, k * 0.14, 0.4, 'sine', 0.06); });
  }
  var voix = null;
  function choisirVoix() {
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    var ici = v.filter(function (x) { return x.localService; });      // une voix de l'appareil, pas un service en ligne
    voix = ici.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || ici[0] || null;
  }
  // ce que l'écran vient de dire (choix d'un établi, roue d'or, fin) : le bouton haut-parleur le redit
  var parole = '';
  function annonce(t) { parole = t; if (age === '4') dire(t); }
  var VERT = ' Touche le bouton vert pour continuer.';
  function dire(t) {
    if (memo.muet || !window.speechSynthesis || !voix) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(t.replace(/[\u00a0\u202f]/g, ' ').replace(/’/g, "'").replace(/×/g, 'fois').replace(/÷/g, 'divisé par'));
      u.voice = voix; u.lang = voix.lang; u.rate = 0.95; u.pitch = 1.1;
      speechSynthesis.speak(u);
    } catch (x) { /* pas de voix : la consigne reste écrite et montrée */ }
  }

  /* ------------------------------------------------------------------ étincelles et confettis (canvas) */
  var toile = $('#etincelles'), tc = toile.getContext('2d'), grains = [], tourne = false, avant = 0, dpr = 1;
  function taille() { dpr = Math.min(2, window.devicePixelRatio || 1); toile.width = Math.round(innerWidth * dpr); toile.height = Math.round(innerHeight * dpr); }
  function eclats(x, y, n, c, genre) {
    if (CALME) return;
    for (var k = 0; k < n; k++) {
      var a = Math.random() * Math.PI * 2, v = genre === 'note' ? 30 + Math.random() * 30 : 90 + Math.random() * 230;
      grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: genre === 'note' ? -70 - Math.random() * 50 : Math.sin(a) * v - 60, vie: 0, max: genre === 'note' ? 1.5 : 0.8 + Math.random() * 0.8,
        r: genre === 'note' ? 7 : 3 + Math.random() * 4, c: c || FETE[Math.floor(Math.random() * 6)], g: genre || 'feu', rot: Math.random() * 6, vr: (Math.random() - 0.5) * 12 });
    }
    if (!tourne) { tourne = true; avant = 0; requestAnimationFrame(pasGrains); }
  }
  function pasGrains(t) {
    var dt = avant ? Math.min(0.05, (t - avant) / 1000) : 0.016; avant = t;
    tc.setTransform(1, 0, 0, 1, 0, 0); tc.clearRect(0, 0, toile.width, toile.height);
    grains = grains.filter(function (g) {
      g.vie += dt; if (g.vie > g.max) return false;
      if (g.g === 'note') g.vx += Math.sin(g.vie * 6 + g.rot) * 60 * dt; else { g.vy += 420 * dt; g.vx *= 0.985; }
      g.x += g.vx * dt; g.y += g.vy * dt; g.rot += g.vr * dt;
      tc.setTransform(dpr, 0, 0, dpr, g.x * dpr, g.y * dpr);
      tc.globalAlpha = Math.min(1, (1 - g.vie / g.max) * 2); tc.fillStyle = g.c;
      if (g.g === 'note') {                                   // une petite note de musique
        tc.beginPath(); tc.ellipse(-3, 6, 5, 4, -0.4, 0, 7); tc.fill(); tc.fillRect(1, -9, 2.4, 15); tc.fillRect(1, -9, 8, 3.5);
      } else { tc.rotate(g.rot); tc.fillRect(-g.r, -g.r * 0.6, g.r * 2, g.r * 1.2); }
      return true;
    });
    tc.globalAlpha = 1;
    if (grains.length) requestAnimationFrame(pasGrains); else { tourne = false; tc.setTransform(1, 0, 0, 1, 0, 0); tc.clearRect(0, 0, toile.width, toile.height); }
  }

  /* ------------------------------------------------------------------ messages et aides */
  var tMsg = 0, tAide = 0, tAideFin = 0;
  function consigneDeBase() { return e && e.defi ? e.defi.dire : ''; }
  function message(t, ton) {
    var c = $('#consigne');
    clearTimeout(tMsg);
    c.textContent = G.typo(t); c.className = ton || '';
    if (ton === 'dit' && age === '4') dire(t);            // à 4 ans, les conseils sont dits à voix haute
    if (ton) tMsg = setTimeout(function () { if (e) message(consigneDeBase()); }, 7000);
  }
  function cacheAide() {
    clearTimeout(tAideFin);
    var a = $('#aides', plateau); if (a) a.innerHTML = '';
    $$('.clin').forEach(function (b) { b.classList.remove('clin'); });
  }
  function montreAide() {
    if (!e || e.fini || geste || !bd.hidden || !e.sc.aide) return;
    cacheAide(); e.sc.aide(); son('aide');
    tAideFin = setTimeout(cacheAide, 5200);
  }
  function programmeAide(vite) {
    clearTimeout(tAide);
    if (!e || e.fini || e.libre) return;
    tAide = setTimeout(function () { montreAide(); programmeAide(); }, vite || (age === '4' ? 14000 : 28000));
  }

  /* ------------------------------------------------------------------ le tiroir, les commandes */
  function dessineTiroir() {
    tiroir.innerHTML = e.tiroir.map(function (t, n) {
      return '<button type="button" class="piece' + (t.ou != null && !t.infini ? ' partie' : '') + (e.choix === n ? ' choisie' : '') + '" data-n="' + n + '"' + (t.z ? ' data-z="' + t.z + '"' : '') + ' aria-label="' + t.nom + '"' +
        (t.ou != null && !t.infini ? ' disabled' : '') + '><svg viewBox="' + t.vb + '">' + t.html + '</svg>' + (t.txt ? '<span>' + t.txt + '</span>' : '') + '</button>';
    }).join('');
    tiroir.hidden = !e.tiroir.length;
  }
  function choisit(n) {
    if (!e) return;
    e.choix = n;
    $$('.piece', tiroir).forEach(function (b) { b.classList.toggle('choisie', +b.getAttribute('data-n') === n); });
    plateau.classList.toggle('attend', n != null);
  }
  function vue(x, y, w, h, kmax) {
    plateau.setAttribute('viewBox', [x, y, w, h].map(G.f).join(' '));
    plateau.style.maxWidth = Math.round(w * (kmax || 2)) + 'px'; plateau.style.maxHeight = Math.round(h * (kmax || 2)) + 'px';
  }
  function versEcran(x, y) { var m = plateau.getScreenCTM(), p = plateau.createSVGPoint(); p.x = x; p.y = y; p = p.matrixTransform(m); return [p.x, p.y]; }
  function versPlateau(cx, cy) {
    var m = plateau.getScreenCTM(); if (!m) return { x: 0, y: 0 };
    var p = plateau.createSVGPoint(); p.x = cx; p.y = cy; p = p.matrixTransform(m.inverse()); return { x: p.x, y: p.y };
  }

  // la trousse que reçoivent les scènes
  var K = {
    plateau: plateau, $: $, $$: $$, calme: CALME, son: son, dire: dire, message: message, plusTard: plusTard, eclats: eclats, vue: vue, versEcran: versEcran, choisit: choisit,
    age: function () { return age === '4' ? '4' : '7'; },
    choix: function () { return e ? e.choix : null; },
    fini: function () { return !e || e.fini; },
    pieces: function (l) { e.tiroir = l; dessineTiroir(); },
    majTiroir: dessineTiroir,
    commandes: function (h) { cmd.innerHTML = h; },
    objectif: function (h) { obj.innerHTML = h; },
    erreur: function () { if (e) e.erreurs++; },
    erreurs: function () { return e ? e.erreurs : 0; },
    coup: function () { cacheAide(); programmeAide(); },
    aideBientot: function () { programmeAide(1200); },
    anneau: function (x, y, r, plus) { var a = $('#aides', plateau); if (a) a.innerHTML = '<circle class="anneau" cx="' + G.f(x) + '" cy="' + G.f(y) + '" r="' + r + '"/>' + (plus || ''); },
    clin: function (n) { var b = $('.piece[data-n="' + n + '"]', tiroir); if (b) b.classList.add('clin'); },
    clinCmd: function (v) { var b = $('[data-cmd="' + v + '"]', cmd); if (b) b.classList.add('clin'); },
    reussi: function (attente) { if (!e || e.fini) return; e.fini = true; clearTimeout(tAide); cacheAide(); choisit(null); message(consigneDeBase()); plusTard(fete, attente == null ? 500 : attente); },
    // une question posée dans le bandeau : q = { texte, choix: [{ t, v }], reponse, explique } ; suite() une fois la bonne réponse donnée
    question: function (q, suite) {
      son('aide');
      bandeau('<p><b>' + G.typo('À ton avis ?') + '</b> ' + G.typo(q.texte) + '</p>' + q.choix.map(function (c) { return '<button type="button" class="rep" data-v="' + c.v + '">' + G.typo(c.t) + '</button>'; }).join(''));
      e.question = { q: q, suite: suite };
    }
  };

  /* ------------------------------------------------------------------ gestes : au doigt, à la souris, au clavier */
  // Qui joue au clavier ne doit pas perdre sa place : quand l'établi est redessiné, l'élément qui avait le focus disparaît.
  var auClavier = false;
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Tab' || ev.key === 'Enter' || ev.key === ' ') auClavier = true; }, true);
  document.addEventListener('pointerdown', function () { auClavier = false; }, true);
  function reprendFocus() {
    if (!auClavier || !e || (document.activeElement && document.activeElement !== document.body)) return;
    var c = (bd.hidden ? null : $('button:not(:disabled)', bd)) || $('.piece:not(:disabled)', tiroir) || $('[tabindex]', plateau) || $('button:not(:disabled)', cmd);
    if (c) c.focus();
  }
  function cible(el) { return el && el.closest ? el.closest('[data-saisie],[data-piece],[data-cible],[data-touche]') : null; }
  function tape(c, pt) {
    var sc = e.sc;
    if (!c) { if (sc.tapeFond) sc.tapeFond(pt); return; }
    if (c.hasAttribute('data-piece')) { if (sc.tapePiece) sc.tapePiece(+c.getAttribute('data-piece')); }
    else if (c.hasAttribute('data-cible')) {
      if (e.choix != null) { var n = e.choix; choisit(null); sc.pose(n, sc.cibleDe ? sc.cibleDe(c.getAttribute('data-cible')) : +c.getAttribute('data-cible'), 'tiroir'); }
      else $$('.piece:not(.partie)', tiroir).forEach(function (b) { b.classList.add('clin'); setTimeout(function () { b.classList.remove('clin'); }, 1400); });
    } else if (c.hasAttribute('data-touche')) { if (sc.touche) sc.touche(c.getAttribute('data-touche'), c); }
  }
  plateau.addEventListener('pointerdown', function (ev) {
    if (!e || geste || e.fini || (ev.button && ev.button !== 0)) return;
    var c = cible(ev.target), pt = versPlateau(ev.clientX, ev.clientY);
    ev.preventDefault();
    geste = { src: 'plateau', c: c, x: ev.clientX, y: ev.clientY, id: ev.pointerId };
    if (c && c.hasAttribute('data-saisie')) {
      if (e.sc.saisit && e.sc.saisit(c.getAttribute('data-saisie'), pt) !== false) { geste.src = 'saisie'; cacheAide(); } else geste = null;
    } else if (c && c.hasAttribute('data-piece')) { geste.src = 'piece'; geste.n = +c.getAttribute('data-piece'); geste.peut = true; }
  });
  tiroir.addEventListener('pointerdown', function (ev) {
    if (!e || geste || e.fini) return;
    var b = ev.target.closest && ev.target.closest('.piece'); if (!b || b.classList.contains('partie')) return;
    ev.preventDefault();
    geste = { src: 'tiroir', n: +b.getAttribute('data-n'), x: ev.clientX, y: ev.clientY, id: ev.pointerId, peut: true };
  });
  tiroir.addEventListener('click', function (ev) {          // au clavier : Entrée choisit la pièce
    if (!e || e.fini || ev.detail !== 0) return;
    var b = ev.target.closest('.piece'); if (!b || b.classList.contains('partie')) return;
    var n = +b.getAttribute('data-n'); choisit(e.choix === n ? null : n);
  });
  plateau.addEventListener('keydown', function (ev) {       // au clavier : Entrée ou Espace sur un axe, une roue, une caisse…
    if (!e || e.fini || (ev.key !== 'Enter' && ev.key !== ' ')) return;
    var c = cible(ev.target); if (!c) return;
    ev.preventDefault();
    if (c.hasAttribute('data-saisie')) { if (e.sc.clavier) e.sc.clavier(c.getAttribute('data-saisie')); } else tape(c, null);
    setTimeout(reprendFocus, 0);
  });
  window.addEventListener('pointermove', function (ev) {
    if (!geste || ev.pointerId !== geste.id || !e) return;
    var pt = versPlateau(ev.clientX, ev.clientY);
    if (geste.src === 'saisie') { e.sc.glisse(pt); return; }
    if (!geste.peut) return;
    if (!geste.traine) {
      if (Math.abs(ev.clientX - geste.x) + Math.abs(ev.clientY - geste.y) < 12) return;
      var m = plateau.getScreenCTM(), f = e.sc.fantome ? e.sc.fantome(geste.n, geste.src) : null;
      if (!f) { var t = e.tiroir[geste.n]; f = { html: t.html, vb: t.vb, r: t.r }; }
      geste.traine = true; geste.cote = Math.max(44, 2 * f.r * (m ? m.a : 1)); cacheAide(); choisit(null);
      fantome = document.createElement('div'); fantome.id = 'fantome'; fantome.style.width = fantome.style.height = geste.cote + 'px';
      fantome.innerHTML = '<svg viewBox="' + f.vb + '">' + f.html + '</svg>';
      document.body.appendChild(fantome);
      geste.el = geste.src === 'piece' ? geste.c : $('.piece[data-n="' + geste.n + '"]', tiroir);
      if (geste.el) geste.el.classList.add('ailleurs');
      plateau.classList.add('attend');
    }
    // au doigt, la pièce flotte un peu au-dessus pour rester visible
    var dy = ev.pointerType === 'touch' ? -Math.min(46, geste.cote * 0.45) : 0;
    geste.dy = dy;
    fantome.style.transform = 'translate(' + (ev.clientX - geste.cote / 2) + 'px,' + (ev.clientY + dy - geste.cote / 2) + 'px)';
    geste.vise = e.sc.cibleSous(versPlateau(ev.clientX, ev.clientY + dy), geste.n, geste.src);
    e.sc.vise(geste.vise, geste.n, geste.src);
  });
  function finGeste(ev, annule) {
    if (!geste || ev.pointerId !== geste.id) return;
    var g = geste; geste = null;
    if (!e) { if (fantome) { fantome.remove(); fantome = null; } return; }
    var pt = versPlateau(ev.clientX, ev.clientY);
    if (g.src === 'saisie') { e.sc.lache(pt); programmeAide(); return; }
    if (!g.traine) {
      if (annule) return;
      if (g.src === 'tiroir') choisit(e.choix === g.n ? null : g.n);
      else if (Math.abs(ev.clientX - g.x) + Math.abs(ev.clientY - g.y) < 14) tape(g.c, pt);
      return;
    }
    if (fantome) { fantome.remove(); fantome = null; }
    plateau.classList.remove('attend'); if (g.el) g.el.classList.remove('ailleurs');
    e.sc.vise(null);
    if (annule) return;
    var c = e.sc.cibleSous(versPlateau(ev.clientX, ev.clientY + (g.dy || 0)), g.n, g.src);
    if (c != null) e.sc.pose(g.n, c, g.src);
    else if (g.src === 'piece') e.sc.retire(g.n, true);
  }
  window.addEventListener('pointerup', function (ev) { finGeste(ev, false); });
  window.addEventListener('pointercancel', function (ev) { finGeste(ev, true); });
  cmd.addEventListener('click', function (ev) {
    var b = ev.target.closest('[data-cmd]'); if (!b || !e || e.fini || b.disabled) return;
    audio(); cacheAide(); e.sc.commande(b.getAttribute('data-cmd'), b); programmeAide();
  });

  /* ------------------------------------------------------------------ réussite et fête */
  // le bandeau recouvre le tiroir et les commandes : pendant une demi-seconde, il n'écoute pas, pour qu'un doigt qui tapotait
  // « Tirer la corde » ou une pièce ne réponde pas à la question (ou ne passe pas au défi suivant) sans l'avoir voulu
  var tBandeau = 0;
  function bandeau(html) { tBandeau = Date.now(); bd.innerHTML = html; bd.hidden = false; var b = $('button', bd); if (b && (auClavier || (document.activeElement && document.activeElement !== document.body))) b.focus(); }
  function fete() {
    if (!e) return;
    var dernier = num === atelier.defis.length - 1, n = Math.max(1, 3 - e.erreurs), r = plateau.getBoundingClientRect(), k, et = '';
    son('bravo');
    for (k = 0; k < 3; k++) plusTard(function () { eclats(r.left + r.width * (0.2 + Math.random() * 0.6), r.top + r.height * (0.2 + Math.random() * 0.5), 26); }, k * 160);
    if (memo.fait[age][atelier.cle] < num + 1) {
      if (joueur()) JR.resultat(e.erreurs === 0);           // jamais pour un défi déjà réussi
      memo.fait[age][atelier.cle] = num + 1; garde();
    }
    majFil(num);
    for (k = 0; k < 3; k++) et += '<i' + (k < n ? '' : ' class="vide"') + '>' + G.ETOILE + '</i>';
    bandeau('<span class="etoiles" role="img" aria-label="' + n + (n > 1 ? ' étoiles' : ' étoile') + ' sur 3">' + et + '</span><p>' + G.typo(e.defi.bravo) + '</p><button type="button" class="gros" id="suite">' + (dernier ? 'Terminer' : 'Défi suivant') + G.SUITE + '</button>');
    if (age === '4') dire(e.defi.bravo + (num < 2 || dernier ? VERT : ''));
  }
  bd.addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !e || Date.now() - tBandeau < 500) return;
    if (b.id === 'suite') { if (num === atelier.defis.length - 1) atelierFini(); else charge(num + 1); return; }
    if (b.classList.contains('rep') && e.question) {
      var q = e.question.q, juste = String(q.reponse) === b.getAttribute('data-v');
      if (!juste) { e.erreurs++; son('non'); b.disabled = true; b.classList.add('faux'); $('p', bd).innerHTML = '<b>Pas tout à fait.</b> ' + G.typo(q.explique + ' Alors ?'); return; }
      var suite = e.question.suite; e.question = null; son('oui'); bd.hidden = true; suite();
    }
  });

  /* ------------------------------------------------------------------ déroulé */
  function ecran(nom) {
    document.body.setAttribute('data-ecran', nom);
    $('#accueil').hidden = nom !== 'accueil'; $('#ateliers').hidden = nom !== 'ateliers';
    $('#jeu').hidden = nom !== 'jeu' && nom !== 'gagne'; $('#gagne').hidden = nom !== 'gagne'; $('#final').hidden = nom !== 'final';
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'ateliers' ? 'Revenir à l’accueil' : 'Revenir aux établis');
  }
  function majFil(pop) {
    var n = atelier ? atelier.defis.length : 0, f = atelier ? fait(age, atelier) : 0, s = '';
    for (var k = 0; k < n; k++) s += '<button type="button" class="pas' + (k < f ? ' on' : '') + (k === num ? ' ici' : '') + (k === pop ? ' pop' : '') + '" data-n="' + k + '"' + (k > f ? ' disabled' : '') +
      ' aria-label="Défi ' + (k + 1) + (k < f ? ', réussi' : '') + '"' + (k === num ? ' aria-current="step"' : '') + '><svg viewBox="-40 -40 80 80" aria-hidden="true"><path d="' + G.dents(10) + '"/><circle r="9"/></svg></button>';
    fil.innerHTML = s;
  }
  fil.addEventListener('click', function (ev) { var b = ev.target.closest('.pas'); if (b && !b.disabled && e && !e.libre) charge(+b.getAttribute('data-n')); });

  var dernierT = 0, boucleOn = false;
  function boucle(t) {
    if (!e) { boucleOn = false; return; }
    var dt = dernierT ? Math.min(0.05, (t - dernierT) / 1000) : 0.016; dernierT = t;
    if (e.sc && e.sc.maj) e.sc.maj(dt, t / 1000);
    requestAnimationFrame(boucle);
  }
  function lance() { if (!boucleOn) { boucleOn = true; dernierT = 0; requestAnimationFrame(boucle); } }

  function prepare(defi) {
    toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); cacheAide();
    if (fantome) { fantome.remove(); fantome = null; } geste = null;
    e = { defi: defi, fini: false, erreurs: 0, tiroir: [], choix: null, question: null, sc: null };
    plateau.innerHTML = ''; plateau.setAttribute('class', ''); plateau.removeAttribute('style');
    cmd.innerHTML = ''; obj.innerHTML = ''; tiroir.innerHTML = ''; tiroir.hidden = true; bd.hidden = true;
  }
  // garder : le même défi présenté pareil (bouton « recommencer ») ; sinon une nouvelle présentation est tirée au sort
  function charge(n, garder) {
    var c = garder && e && e.c && num === n ? e.c : D.tirer(atelier.defis[n]);
    num = n;
    var defi = D.presente(atelier.defis[n], c);
    prepare(defi); e.c = c;
    plateau.setAttribute('data-miroir', c.miroir ? '1' : '0'); plateau.setAttribute('data-sens', c.sens);     // pour les scripts d'essai
    document.body.setAttribute('data-mode', 'defis'); document.body.setAttribute('data-type', defi.type);
    $('#num').textContent = age === '4' ? String(n + 1) : (n + 1) + '/' + atelier.defis.length;
    $('#titre').textContent = G.typo(defi.titre); message(defi.dire);
    ecran('jeu'); majFil(-1);
    e.sc = Scenes[defi.type](K, defi);
    if (age === '4') dire(defi.dire);
    programmeAide(defi.montre && age === '4' && !e.sc.aideParle ? 2600 : 0);      // une aide qui parle ne coupe pas la consigne dite à voix haute
    lance();
  }
  var TEXTE_LIBRE = 'Glisse des roues sur l’établi et colle-les les unes aux autres. Invente ta machine !';   // message() pose les espaces insécables
  function atelierLibre() {
    atelier = null; num = 0;
    prepare({ type: 'libre', titre: 'Établi libre', dire: TEXTE_LIBRE });
    e.libre = true;
    document.body.setAttribute('data-mode', 'libre'); document.body.setAttribute('data-type', 'libre');
    $('#num').textContent = '∞'; $('#titre').textContent = 'Établi libre'; message(TEXTE_LIBRE);
    ecran('jeu'); fil.innerHTML = '';
    e.sc = Scenes.libre(K, e.defi);
    if (age === '4') dire(TEXTE_LIBRE);
    lance();
  }

  function tousFinis() { return D.ATELIERS[age].every(function (at) { return fini(age, at); }); }
  function prochain() { var l = D.ATELIERS[age], i = l.indexOf(atelier), k; for (k = 1; k <= l.length; k++) if (!fini(age, l[(i + k) % l.length])) return l[(i + k) % l.length]; return null; }
  function roueOr() { return '<g class="tourne-or">' + G.roue(10, { or: true }) + '</g><path d="M0 -13l3.8 8.2 9 1-6.7 6 1.9 8.8L0 6.6-8 11l1.9-8.8-6.7-6 9-1z" fill="#fff4dc" stroke="' + G.ENCRE + '" stroke-width="2.4" stroke-linejoin="round"/>'; }
  function atelierFini() {
    toutArreter(); e.fini = true;
    var p = prochain();
    $('#roue-or').innerHTML = '<g transform="scale(1.35)">' + roueOr() + '</g>';
    $('#gagne-titre').textContent = atelier.nom;
    $('#gagne-texte').innerHTML = 'Tu gagnes une <b>roue d’or</b>\u202f!';
    $('#gagne-suite').textContent = p ? 'Établi suivant' : 'Voir l’atelier';
    $('#gagne-suite').onclick = function () { if (p) ouvre(p); else final(); };
    ecran('gagne'); son('fin'); $('#gagne-suite').focus();
    for (var k = 0; k < 5; k++) plusTard(function () { eclats(innerWidth * (0.2 + Math.random() * 0.6), innerHeight * (0.15 + Math.random() * 0.3), 34); }, 200 + k * 380);
    annonce('Bravo ! Établi terminé. Tu gagnes une roue d’or ! ' + (p ? 'Touche le bouton vert pour aller à l’établi suivant.' : 'Touche le bouton vert.'));
  }
  function ouvre(at) { atelier = at; var f = fait(age, at); charge(f >= at.defis.length ? 0 : f); }
  var tFeux = [];
  function final() {
    toutArreter(); e = null;
    ecran('final'); son('fin');
    $('#mot-fin').textContent = G.typo(age === '4' ? 'Les roues tournent, la bascule balance et la bille roule : bravo, tu as tout réparé !' : age === '9' ? 'Fractions, multiples, brins de corde et rampes : tu calcules comme les ingénieures et les ingénieurs.' :
      'Sens de rotation, vitesse, leviers, poulies et plan incliné : tu connais les secrets des machines.');
    var adresse = '', j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2);
    // un paquet de Cartes des sciences par âge et par jour : la raison empêche d'en regagner en boucle
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === '4' ? '4' : '7', 'engrenages-' + age + '-' + jour) || ''; } catch (x) { adresse = ''; }
    var lien = $('#paquet'); lien.hidden = !adresse; if (adresse) lien.href = adresse;
    memo.final[age] = true; garde();
    tFeux.forEach(clearTimeout); tFeux = [];
    for (var k = 0; k < 12; k++) tFeux.push(setTimeout(function () {
      if (document.body.getAttribute('data-ecran') !== 'final') return;
      eclats(innerWidth * (0.1 + Math.random() * 0.8), innerHeight * (0.08 + Math.random() * 0.4), 40);
    }, 300 + k * 520));
    annonce('Bravo ! ' + $('#mot-fin').textContent + (adresse ? ' Tu as gagné un paquet de cartes : touche le cadeau !' : '') + ' Pour rejouer, touche le bouton vert.');
    $('#rejouer').focus();
  }

  function listeAteliers() {
    toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); tFeux.forEach(clearTimeout);
    e = null; atelier = null;
    majSeries(); document.body.setAttribute('data-serie', age);
    var ici = propose(), l = D.ATELIERS[age], gagnees = l.filter(function (at) { return fini(age, at); }).length, s = '', x = 0;
    $('#cartes').setAttribute('data-n', l.length); $('#cartes').style.setProperty('--n', l.length);
    $('#cartes').innerHTML = l.map(function (at, i) {
      var f = fait(age, at), n = at.defis.length, pts = '';
      for (var k = 0; k < n; k++) pts += '<i' + (k < f ? ' class="on"' : '') + '></i>';
      return '<button type="button" class="atelier' + (f >= n ? ' fini' : '') + (i === ici ? ' ici' : '') + '" data-i="' + i + '" aria-label="' + G.typo(at.nom + ' : ' + f + (f > 1 ? ' défis réussis sur ' : ' défi réussi sur ') + n) + '">' +
        '<svg viewBox="0 0 100 100" aria-hidden="true">' + G.icone(at.icone) + '</svg><b>' + at.nom + '</b>' + (age !== '4' ? '<span class="quoi">' + G.typo(at.quoi) + '</span>' : '') +
        '<span class="points" aria-hidden="true">' + pts + '</span>' + (f >= n ? '<svg class="medaille" viewBox="-40 -40 80 80" aria-hidden="true">' + roueOr() + '</svg>' : '') + '</button>';
    }).join('');
    // le trésor : une rangée de roues d'or qui s'engrènent
    l.forEach(function (at, i) {
      var ok = fini(age, at);
      s += '<g transform="translate(' + (x + 35) + ' 36)"><g class="' + (ok && gagnees > 1 ? (i % 2 ? 'file inv' : 'file') : '') + '"><g transform="rotate(' + (i % 2 ? 18 : 0) + ')">' + G.roue(10, ok ? { or: true } : { gris: true }) + '</g></g></g>';
      x += 60;
    });
    var tr = $('#tresor');
    tr.innerHTML = '<svg viewBox="0 0 ' + (x + 10) + ' 72" aria-hidden="true">' + s + '</svg>';
    tr.setAttribute('aria-label', gagnees + (gagnees > 1 ? ' roues d’or gagnées sur ' : ' roue d’or gagnée sur ') + l.length);
    ecran('ateliers');
    var noms = l.map(function (at) { return at.nom.toLowerCase(); }), der = noms.pop();
    annonce('Choisis un établi : ' + noms.join(', ') + ' ou ' + der + '.');
  }
  $('#cartes').addEventListener('click', function (ev) { var b = ev.target.closest('.atelier'); if (b) { audio(); ouvre(D.ATELIERS[age][+b.getAttribute('data-i')]); } });
  function accueil() { toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); tFeux.forEach(clearTimeout); e = null; ecran('accueil'); }

  /* ------------------------------------------------------------------ mise en place */
  function dessinsAccueil() {
    var g = G.g;
    $('[data-dessin="petit"]').innerHTML = g(64, 58, 0.62, '<g class="file">' + G.roue(20) + '</g>' + G.moyeu(20, { moteur: 1 })) +
      g(64 + 120 * 0.62, 58, 0.62, '<g class="file inv"><g transform="rotate(9)">' + G.roue(20, { machine: 'manege' }) + '</g></g>');
    $('[data-dessin="grand"]').innerHTML = g(40, 62, 0.6, '<g class="file vite"><g>' + G.roue(10) + '</g></g>' + G.moyeu(10, { label: 1 })) +
      g(40 + 120 * 0.6, 62, 0.6, '<g class="file inv lente"><g transform="rotate(6)">' + G.roue(30) + '</g></g>' + G.moyeu(30, { label: 1 })) +
      g(40 + 240 * 0.6, 62, 0.6, '<g class="file vite"><g transform="rotate(0)">' + G.roue(10, { machine: 'fleur' }) + '</g></g>');
    $('.roues-titre').innerHTML = g(60, 40, 0.42, '<g class="file">' + G.roue(20) + '</g>' + G.moyeu(20)) + g(60 + 90 * 0.42, 40, 0.42, '<g class="file inv vite"><g transform="rotate(18)">' + G.roue(10) + '</g></g>' + G.moyeu(10)) +
      g(240, 40, 0.42, '<g class="file inv">' + G.roue(20) + '</g>' + G.moyeu(20)) + g(240 - 90 * 0.42, 40, 0.42, '<g class="file vite"><g transform="rotate(18)">' + G.roue(10) + '</g></g>' + G.moyeu(10));
  }
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }

  taille(); window.addEventListener('resize', function () { taille(); if (e && e.sc && e.sc.taille) e.sc.taille(); });
  $('#decor').innerHTML = G.decor(); dessinsAccueil(); majSon();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre

  $$('.age').forEach(function (b) { b.addEventListener('click', function () { audio(); age = choisirPorte(b.getAttribute('data-age')); listeAteliers(); }); });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(age) + x[1]]; if (!s) return; audio(); son('tic'); age = s; listeAteliers(); }); });
  $('#libre').addEventListener('click', function () { audio(); atelierLibre(); });
  $('#vers-libre').addEventListener('click', atelierLibre);
  $('#rejouer').addEventListener('click', listeAteliers);
  $('#changer').addEventListener('click', accueil);
  $('#fin-changer').addEventListener('click', accueil);
  $('#gagne-ateliers').addEventListener('click', listeAteliers);
  $('#maison').addEventListener('click', function () { if (document.body.getAttribute('data-ecran') === 'ateliers') accueil(); else listeAteliers(); });
  $('#son').addEventListener('click', function () {
    memo.muet = !memo.muet; garde(); majSon();
    if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); son('tic'); }
  });
  $('#redire').addEventListener('click', function () { 
    if (!e) return;
    audio();
    var c = $('#consigne'), p = $('p', bd);
    // un bravo ou une question est affiché : on le relit ; un conseil : on le redit, puis la consigne
    if (!bd.hidden && p) { dire(p.textContent + ($('.rep', bd) ? ' ' + $$('.rep', bd).map(function (b) { return b.textContent; }).join(', ou ') + ' ?' : VERT)); return; }
    if (c.className === 'dit') { dire(c.textContent + ' ' + consigneDeBase()); return; }
    dire(consigneDeBase()); message(consigneDeBase());
  });
  $$('.ecoute').forEach(function (b) { b.addEventListener('click', function () { audio(); dire(parole); }); });
  $('#coup-de-pouce').addEventListener('click', function () { audio(); montreAide(); });
  $('#refaire').addEventListener('click', function () { if (!e) return; if (e.libre) atelierLibre(); else charge(num, true); });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && e) choisit(null); });
})();
