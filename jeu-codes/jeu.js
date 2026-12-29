// L'agence des codes secrets : le moteur du jeu. Les enquêtes sont dans donnees.js.
// Rien ne sort du navigateur : seuls l'avancement et le réglage du son sont gardés, sur l'appareil.
(function () {
  'use strict';
  var D = window.CODES_DONNEES, G = D.glyphes, ABC = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';
  var corps = document.body, calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  function $(s, r) { return (r || document).querySelector(s); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }

  // l'âge exact du joueur, quand il y en a un : son cran choisit la fiche de départ, les petites enquêtes de trois ans et les grandes
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }

  // ---------- mémoire locale ----------
  // serie : le numéro de la série en cours pour chaque âge (0 = la première ; ensuite les enquêtes changent)
  var CLE = 'jeu-codes', memo = { muet: false, fait: { '4': [], '7': [], '9': [] }, serie: { '4': 0, '7': 0, '9': 0 } };   // '9' : les grandes enquêtes
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.muet = !!lu.muet;
      ['4', '7', '9'].forEach(function (a) {
        if (lu.fait && Array.isArray(lu.fait[a])) memo.fait[a] = lu.fait[a].slice(0, D.enquetes[a].length).map(function (x) { return x ? 1 : 0; });
        if (lu.serie && lu.serie[a] > 0) memo.serie[a] = Math.floor(lu.serie[a]) || 0;
      });
    }
  } catch (e) { /* pas de mémoire, ou mémoire abîmée : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }

  var etat = { age: null, livre: null, avance: 0, i: 0, e: 0, touche: null, fin: [], adresse: '', fautes: 0, pause: false, encore: null, enquetes: null };
  var minuteries = [], chefBulle = $('#chefBulle'), zone = $('#feuille');
  function apres(ms, f) { var id = setTimeout(f, calme ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }
  function nettoyer(voixContinue) { minuteries.forEach(clearTimeout); minuteries = []; etat.touche = null; etat.pause = false; zone.classList.remove('pause'); etat.fin.forEach(function (f) { f(); }); etat.fin = []; if (window.speechSynthesis && voixContinue !== true) speechSynthesis.cancel(); }

  // ---------- sons (Web Audio) ----------
  var ctx = null;
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
    return ctx;
  }
  function ton(f, quand, duree, type, vol, vers) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var t = c.currentTime + (quand || 0), o = c.createOscillator(), g = c.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  function souffle(quand, duree, vol, coupe) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var n = Math.floor(c.sampleRate * duree), b = c.createBuffer(1, n, c.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    var s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime + (quand || 0);
    s.buffer = b; f.type = 'lowpass'; f.frequency.value = coupe || 600; g.gain.value = vol || 0.3;
    s.connect(f); f.connect(g); g.connect(c.destination); s.start(t);
  }
  var GAMME = [262, 294, 330, 392, 440, 523, 587, 659, 784, 880];
  var son = {
    tap: function () { ton(520, 0, 0.07, 'triangle', 0.1); },
    note: function (i, quand) { ton(GAMME[i % GAMME.length], quand || 0, 0.28, 'triangle', 0.13); },
    bon: function () { ton(660, 0, 0.12, 'triangle', 0.13); ton(880, 0.09, 0.2, 'triangle', 0.13); },
    lettre: function (i) { ton(GAMME[(i * 2) % GAMME.length] * 2, 0, 0.14, 'sine', 0.11); },
    faux: function () { ton(220, 0, 0.22, 'sine', 0.13, 165); },
    cran: function () { ton(1400, 0, 0.03, 'square', 0.04); },
    clic: function () { souffle(0, 0.05, 0.3, 2400); ton(900, 0, 0.05, 'square', 0.05); },
    ouvre: function () { souffle(0, 0.5, 0.25, 500); ton(196, 0.1, 0.5, 'sawtooth', 0.05, 98); [523, 659, 784, 1047].forEach(function (f, i) { ton(f, 0.5 + i * 0.1, 0.35, 'triangle', 0.13); }); },
    tampon: function () { souffle(0.4, 0.22, 0.7, 260); ton(90, 0.4, 0.25, 'sine', 0.3, 50); [659, 784, 988, 1319].forEach(function (f, i) { ton(f, 0.62 + i * 0.09, 0.4, 'triangle', 0.12); }); },
    fanfare: function () { [523, 523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { ton(f, i * 0.16, i === 7 ? 0.9 : 0.2, 'triangle', 0.14); ton(f / 2, i * 0.16, 0.2, 'sine', 0.08); }); },
    bip: function (duree) { ton(620, 0, duree, 'sine', 0.16); }
  };

  // ---------- voix (celle de l'appareil, si elle existe) ----------
  var voix = null;
  function choisirVoix() {
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return x.localService; })[0] || v[0] || null;
  }
  // suite : la phrase attend la fin de la précédente au lieu de la couper
  function parler(t, suite) {
    if (memo.muet || !window.speechSynthesis || !t) return;
    try { if (suite !== true) speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }

  // ---------- dessins ----------
  function glyphe(nom, o) {
    o = o || {}; var g = G[nom], t = o.t || 1, s = o.s || 1;
    return '<svg class="g" viewBox="0 0 100 100" aria-hidden="true"' + (o.mono ? '' : ' style="color:' + g.c + '"') + '><g transform="translate(50 50) scale(' + (s * t) + ' ' + t + ') translate(-50 -50)">' + g.d + '</g></svg>';
  }
  function chat() {
    return '<svg viewBox="0 0 120 120" aria-hidden="true">' +
      '<path class="queue" d="M92 108c16 0 20-16 12-26" fill="none" stroke="#f39a45" stroke-width="8" stroke-linecap="round"/>' +
      '<path d="M22 118c2-22 18-28 38-22 20-6 36 0 38 22z" fill="#d9b77c"/><path d="M60 96 46 118h28z" fill="#fff7e3"/><path d="M60 100l-6 6 6 12 6-12z" fill="#d8443a"/>' +
      '<path d="M26 42 20 18l22 12zM94 42l6-24-22 12z" fill="#f39a45"/><path d="M27 34l-2-9 9 5zM93 34l2-9-9 5z" fill="#f7c6a0"/>' +
      '<ellipse cx="60" cy="66" rx="37" ry="31" fill="#f39a45"/><path d="M44 40l4 10M60 37v11M76 40l-4 10" stroke="#d97b28" stroke-width="4" stroke-linecap="round"/>' +
      '<ellipse cx="60" cy="80" rx="19" ry="13" fill="#fff3df"/><path d="M55 74h10l-5 6z" fill="#e7639c"/><path d="M60 80v4m0 0c-3 4-8 4-10 1m10-1c3 4 8 4 10 1" fill="none" stroke="#22304a" stroke-width="2.2" stroke-linecap="round"/>' +
      '<path d="M40 80 22 76M40 84l-18 3M80 80l18-4M80 84l18 3" stroke="#22304a" stroke-width="1.6" stroke-linecap="round"/>' +
      '<g class="oeil"><ellipse cx="45" cy="63" rx="5.5" ry="6.5" fill="#22304a"/><circle cx="47" cy="61" r="2" fill="#fff"/></g>' +
      '<g class="oeil"><ellipse cx="75" cy="63" rx="5.5" ry="6.5" fill="#22304a"/><circle cx="77" cy="61" r="2" fill="#fff"/></g>' +
      '<circle cx="75" cy="63" r="12" fill="rgba(180,225,255,.35)" stroke="#f4b72b" stroke-width="3.5"/><path d="M84 71l12 12" stroke="#7a4b2c" stroke-width="5" stroke-linecap="round"/>' +
      '<ellipse cx="60" cy="38" rx="45" ry="8.5" fill="#4b2f22"/><path d="M31 37c-2-24 12-28 29-23 17-5 31-1 29 23z" fill="#6b4632"/><path d="M31 31c18 5 40 5 58 0l.4 6c-18 5-41 5-59 0z" fill="#d8443a"/>' +
      '</svg>';
  }
  function decor() {
    var s = '<svg viewBox="0 0 1200 700" preserveAspectRatio="xMidYMid slice"><defs>' +
      '<linearGradient id="dMur" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#1b4458"/><stop offset="1" stop-color="#102a38"/></linearGradient>' +
      '<linearGradient id="dCiel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#0b1038"/><stop offset="1" stop-color="#35357a"/></linearGradient>' +
      '<radialGradient id="dCone" cx="50%" cy="0%" r="100%"><stop offset="0" stop-color="#ffe9a8" stop-opacity=".5"/><stop offset="1" stop-color="#ffe9a8" stop-opacity="0"/></radialGradient>' +
      '<pattern id="dPapier" width="60" height="60" patternUnits="userSpaceOnUse"><path d="M30 6l6 24-6 24-6-24z" fill="#fff" opacity=".035"/></pattern></defs>' +
      '<rect width="1200" height="700" fill="url(#dMur)"/><rect width="1200" height="700" fill="url(#dPapier)"/>' +
      '<rect x="0" y="560" width="1200" height="14" fill="#0b1c26"/>' +
      '<g transform="translate(860 70)"><rect x="-14" y="-14" width="288" height="298" rx="10" fill="#0b1c26"/><rect width="260" height="270" fill="url(#dCiel)"/>' +
      '<circle cx="196" cy="58" r="30" fill="#fff3c4"/><circle cx="184" cy="50" r="30" fill="#0f1642" opacity=".9"/>';
    var imm = [[0, 150, 46], [46, 110, 40], [86, 170, 52], [138, 130, 44], [182, 185, 38], [220, 145, 40]], i, x, y;
    imm.forEach(function (b) {
      s += '<rect x="' + b[0] + '" y="' + b[1] + '" width="' + b[2] + '" height="' + (270 - b[1]) + '" fill="#0a0f2a"/>';
      for (y = b[1] + 12; y < 250; y += 24) for (x = b[0] + 8; x < b[0] + b[2] - 10; x += 16) if ((x * 7 + y * 3) % 5 < 2) s += '<rect class="fen" x="' + x + '" y="' + y + '" width="8" height="11" fill="#ffd96b"/>';
    });
    for (i = 0; i < 9; i++) s += '<rect x="-6" y="' + (i * 31) + '" width="272" height="7" fill="#0b1c26" opacity=".75"/>';
    s += '<path d="M130 0v270" stroke="#0b1c26" stroke-width="8"/></g>';
    // armoire à dossiers, à gauche
    s += '<g transform="translate(70 300)"><rect width="190" height="262" rx="8" fill="#0d2431"/>';
    for (i = 0; i < 3; i++) s += '<rect x="12" y="' + (12 + i * 82) + '" width="166" height="72" rx="6" fill="#16394a"/><rect x="70" y="' + (38 + i * 82) + '" width="50" height="10" rx="5" fill="#f4b72b" opacity=".7"/>';
    s += '</g>';
    // la lampe et son cône de lumière
    s += '<g class="cone"><path d="M300 0v64" stroke="#0b1c26" stroke-width="6"/><path d="M300 110 60 700h480z" fill="url(#dCone)"/><path d="M252 110c4-36 92-36 96 0z" fill="#d8443a"/><ellipse cx="300" cy="111" rx="48" ry="7" fill="#ffe9a8"/></g>';
    // le bureau
    s += '<rect y="574" width="1200" height="126" fill="#6b3f24"/><rect y="574" width="1200" height="10" fill="#8a5632"/>' +
      '<path d="M0 620h1200M0 664h1200" stroke="#5a341d" stroke-width="2" opacity=".6"/></svg>';
    return s;
  }
  // pions du coffre à indices : la forme dit tout (coche pleine, flèches dans un anneau, croix)
  var PION = {
    bien: '<svg class="pion" viewBox="0 0 40 40" aria-hidden="true"><circle cx="20" cy="20" r="18" fill="#23a999"/><path d="M11 21l6 6 12-13" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    mal: '<svg class="pion" viewBox="0 0 40 40" aria-hidden="true"><circle cx="20" cy="20" r="16" fill="#fff" stroke="#f08a24" stroke-width="4" stroke-dasharray="5 4"/><path d="M10 20h20M15 14l-6 6 6 6M25 14l6 6-6 6" fill="none" stroke="#c96a10" stroke-width="3.2" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    rien: '<svg class="pion" viewBox="0 0 40 40" aria-hidden="true"><rect x="3" y="3" width="34" height="34" rx="8" fill="#7c869a"/><path d="M13 13l14 14M27 13 13 27" stroke="#fff" stroke-width="5" stroke-linecap="round"/></svg>'
  };
  var ICONE = {
    suite: function () { return glyphe('rond') + glyphe('carre') + glyphe('rond'); },
    intrus: function () { return glyphe('etoile') + glyphe('etoile') + glyphe('lune'); },
    coffre: function () { return '<svg viewBox="0 0 48 48" style="width:6rem;height:6rem"><rect x="5" y="6" width="38" height="36" rx="6" fill="#2a3f52"/><rect x="10" y="11" width="28" height="26" rx="4" fill="#8fa3b5"/><circle cx="24" cy="24" r="7" fill="#dfe7ee" stroke="#33475a" stroke-width="2.5"/><path d="M24 15v18M15 24h18" stroke="#33475a" stroke-width="2.5"/></svg>'; },
    symboles: function () { return glyphe('etoile', { mono: true }) + '<span>= A</span>'; },
    nombres: function () { return '<span>1 2 3 ?</span>'; },
    miroir: function () { return '<span style="transform:scaleX(-1);display:inline-block">R</span><span style="opacity:.4">|</span><span>R</span>'; },
    deduction: function () { return PION.bien + PION.mal + PION.rien; },
    cesar: function () { return '<svg viewBox="0 0 48 48" style="width:6rem;height:6rem"><circle cx="24" cy="24" r="21" fill="#f4e3b7" stroke="#b99a55" stroke-width="2"/><circle cx="24" cy="24" r="13" fill="#22304a"/><circle cx="24" cy="24" r="4" fill="#f4b72b"/><text x="24" y="8.5" font-size="8" font-weight="800" text-anchor="middle" dominant-baseline="central" fill="#22304a">B</text><text x="24" y="16" font-size="7" font-weight="800" text-anchor="middle" dominant-baseline="central" fill="#fff">A</text></svg>'; },
    polybe: function () { return '<span>2 · 3</span>'; },
    binaire: function () { return '<span class="lampions">' + lampions(18) + '</span>'; },
    grille: function () { return '<svg viewBox="0 0 48 48" style="width:6rem;height:6rem"><path d="M8 8h32v32H8zM8 18.7h32M8 29.3h32M18.7 8v32M29.3 8v32" fill="#f4e3b7" stroke="#22304a" stroke-width="2.5"/><path d="M13.3 12v22m-4-4 4 5 4-5" fill="none" stroke="#d8443a" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/></svg>'; },
    vigenere: function () { return ICONE.cesar() + '<span>MOT</span>'; },
    morse: function () { return '<span style="letter-spacing:.1em">• — •</span>'; },
    ecrire: function () { return '<svg viewBox="0 0 48 48" style="width:6rem;height:6rem"><path d="M8 40l3-11L32 8l8 8-21 21z" fill="#f4b72b" stroke="#22304a" stroke-width="2.5" stroke-linejoin="round"/><path d="M8 40l3-11 8 8z" fill="#fff7e3" stroke="#22304a" stroke-width="2.5" stroke-linejoin="round"/><path d="M28 12l8 8" stroke="#22304a" stroke-width="2.5"/></svg>'; }
  };

  // ---------- confettis ----------
  var toile = $('#confettis'), pinceau = toile.getContext('2d'), bouts = [], tourne = false;
  function confettis(n, x, y) {
    if (calme) return;
    var L = toile.width = innerWidth, H = toile.height = innerHeight, c = ['#d8443a', '#f4b72b', '#23a999', '#fff7e3', '#e7639c', '#3b7bd6'], i;
    for (i = 0; i < n; i++) {
      var a = Math.random() * Math.PI * 2, v = 4 + Math.random() * 11;
      bouts.push({ x: x == null ? Math.random() * L : x * L, y: y == null ? -20 : y * H, vx: x == null ? (Math.random() - 0.5) * 4 : Math.cos(a) * v, vy: x == null ? 2 + Math.random() * 4 : Math.sin(a) * v - 5,
        r: Math.random() * 6, vr: (Math.random() - 0.5) * 0.4, t: 7 + Math.random() * 9, c: c[i % c.length], vie: 150 + Math.random() * 60 });
    }
    if (!tourne) { tourne = true; requestAnimationFrame(peindre); }
  }
  function peindre() {
    pinceau.clearRect(0, 0, toile.width, toile.height);
    bouts = bouts.filter(function (b) { return b.vie > 0 && b.y < toile.height + 30; });
    bouts.forEach(function (b) {
      b.x += b.vx; b.y += b.vy; b.vy += 0.22; b.vx *= 0.985; b.r += b.vr; b.vie--;
      pinceau.save(); pinceau.translate(b.x, b.y); pinceau.rotate(b.r); pinceau.globalAlpha = Math.min(1, b.vie / 30); pinceau.fillStyle = b.c;
      pinceau.fillRect(-b.t / 2, -b.t / 4, b.t, b.t / 2 * Math.abs(Math.cos(b.r * 2)) + 2); pinceau.restore();
    });
    if (bouts.length) requestAnimationFrame(peindre); else { tourne = false; pinceau.clearRect(0, 0, toile.width, toile.height); }
  }

  // ---------- écrans ----------
  function ecran(nom) {
    nettoyer(); corps.dataset.ecran = nom;
    ['accueil', 'tableau', 'enquete', 'fin'].forEach(function (id) { $('#' + id).hidden = id !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'tableau' ? 'Revenir au choix de l’âge' : 'Revenir au tableau des enquêtes');
  }
  // à 4 ans on ne lit pas : chaque écran se dit à voix haute, et « réécouter » le redit
  function annoncer(t, tousAges) { etat.dit = t; if (tousAges || etat.age === '4') parler(t); }
  var ACCUEIL = 'L’agence des codes secrets ! Le commissaire Moustache cherche un nouvel agent. Tu as quatre ans ? Touche le badge avec les dessins. Tu as sept ans ? Touche le badge avec la roue.';
  function liste() { return etat.enquetes; }
  function nouvelleSerie(a) { memo.fait[a] = []; memo.serie[a] = (memo.serie[a] || 0) + 1; }
  function faits() { return memo.fait[etat.livre] || (memo.fait[etat.livre] = []); }
  function place(i) { return liste()[i].memo; }     // la case de la sauvegarde pour l'enquête i
  function prochaine() { var f = faits(), i, p = -1; for (i = 0; i < liste().length; i++) if (!f[place(i)] && (p < 0 || p < etat.avance && i >= etat.avance)) p = i; return p; }
  function fil(ici) {
    var o = $('#fil'), f = faits(); o.innerHTML = '';
    liste().forEach(function (q, i) { var li = el('li', (f[q.memo] ? 'ok' : '') + (i === ici ? ' ici' : '')); li.setAttribute('aria-label', 'Enquête ' + (i + 1) + (f[q.memo] ? ' : résolue' : '')); o.appendChild(li); });
  }
  function choisirAge(a) {
    etat.age = a; corps.dataset.age = a; choisirLivre(grandes() ? '9' : a);
  }
  function grandes() { return etat.age === '7' && !!joueur() && (cran() >= 8.8 || memo.serie['9'] > 0 || memo.fait['9'].some(Boolean)); }
  // dans une autre langue, on décode des mots de cette langue : joueurs/textes/<langue>/jeu-codes.js les donne
  function traduits(s) {
    var L = window.Langues; if (!L || !L.active) return s;
    s.forEach(function (q) { q.etapes.forEach(function (e) {
      if (!e.clair) return; e.clair = L.t(e.clair); if (e.mot) e.mot = L.t(e.mot);
      if (e.legende) { var l = e.clair.replace(/ /g, ''); e.legende = ABC.split('').filter(function (c) { return (l + 'EARIOTNSLCUDPM').split('').filter(function (x, i, t) { return t.indexOf(x) === i; }).slice(0, 14).indexOf(c) >= 0 || l.indexOf(c) >= 0; }).join(''); }
    }); });
    return s;
  }
  function serie() { var s = traduits(D.serie(etat.livre, memo.serie[etat.livre])); return etat.age === '4' && joueur() && cran() < 4 ? s.map(D.petit) : s; }
  function choisirLivre(l) {
    etat.livre = l; etat.enquetes = serie();
    if (prochaine() < 0) { nouvelleSerie(l); etat.enquetes = serie(); }   // tout était résolu : une nouvelle série, avec d'autres enquêtes
    garder(); tableau();
  }
  function tableau() {
    etat.avance = joueur() ? JR.avance(D.ages[etat.age].slice(0, grandes() ? 20 : 10)) - (etat.livre === '9' ? 10 : 0) : 0;
    ecran('tableau'); fil(-1); $('#autrePage').hidden = !grandes(); $('#autrePage').textContent = etat.livre === '9' ? 'Premières enquêtes' : 'Grandes enquêtes';
    var o = $('#fiches'), f = faits(), p = prochaine(); o.innerHTML = '';
    liste().forEach(function (q, i) {
      var li = el('li'), b = el('button', 'fiche' + (f[q.memo] ? ' ok' : '') + (i === p ? ' prochaine' : ''));
      b.style.setProperty('--r', [(-2.5), 1.8, -1.2, 2.6, -1.9, 2.2, -2.8, 1.1, -1.6, 2.4][i] + 'deg'); b.style.setProperty('--i', i);
      b.innerHTML = '<span class="punaise"></span><span class="num">N° ' + (i + 1) + '</span><span class="ico">' + ICONE[q.etapes[q.etapes.length - 1].type]() + '</span><b>' + q.titre + '</b>';
      b.setAttribute('aria-label', 'Enquête ' + (i + 1) + ' : ' + q.titre + (f[q.memo] ? ' (résolue)' : ''));
      b.addEventListener('click', function () { son.tap(); ouvrir(i); });
      li.appendChild(b); o.appendChild(li);
    });
    ficelle(); apres(700, ficelle);
    annoncer('Voici le tableau des enquêtes. Touche la fiche numéro ' + (p + 1) + ', celle qui a un cadre doré !');
  }
  function ficelle() {
    var svg = $('#ficelle'), cadre = svg.getBoundingClientRect(), d = '', pts = [];
    if (corps.dataset.ecran !== 'tableau' || !cadre.width) return;
    [].forEach.call(document.querySelectorAll('.fiche .punaise'), function (p) { var r = p.getBoundingClientRect(); pts.push([r.left + r.width / 2 - cadre.left, r.top + r.height / 2 - cadre.top]); });
    pts.forEach(function (p, i) {
      if (!i) { d = 'M' + p[0] + ' ' + p[1]; return; }
      var q = pts[i - 1], mx = (p[0] + q[0]) / 2, my = (p[1] + q[1]) / 2 + Math.min(26, Math.abs(p[0] - q[0]) * 0.12);
      d += ' Q' + mx + ' ' + my + ' ' + p[0] + ' ' + p[1];
    });
    svg.setAttribute('viewBox', '0 0 ' + cadre.width + ' ' + cadre.height); svg.innerHTML = '<path d="' + d + '"/>';
  }

  // ---------- déroulé d'une enquête ----------
  var DITS = {
    suite: 'Regarde bien la suite. Qu’est-ce qui va à la place du point d’interrogation ? Touche-le en bas !',
    intrus: 'Trouve l’intrus : celui qui n’est pas comme les autres. Touche-le !',
    coffre: 'Pour ouvrir le coffre, touche les mêmes dessins que sur le papier jaune, dans l’ordre.'
  };
  var ENCORE = {
    suite: 'Encore une suite, pour t’entraîner. Regarde bien avant de toucher !',
    intrus: 'Encore un intrus, pour t’entraîner. Regarde bien avant de toucher !',
    coffre: 'Encore un coffre, pour t’entraîner. Regarde bien le papier jaune !'
  };
  // à 4 ans : la première aide dit comment chercher, la deuxième montre
  function genreIntrus(def) { var c = def.cartes[def.reponse]; return def.cartes.some(function (x) { return x.g !== c.g; }) ? 'dessin' : def.cartes.some(function (x) { return x.t; }) ? 'taille' : 'sens'; }
  var AIDES = {
    suite: function (def, n) {
      if (n < 2) return 'Non, pas celui-là. Regarde : le même petit groupe revient toujours. Qu’est-ce qui manque ?';
      return 'Écoute le petit groupe qui revient : ' + def.ligne.slice(0, def.p).map(function (g) { return G[g || def.reponse].n; }).join(', ') + '. Et ça recommence !';
    },
    intrus: function (def, n) {
      if (n >= 2) return 'Ceux qui sautent sont tous pareils. L’intrus, c’est celui qui brille !';
      return 'Regarde, ces deux-là sont pareils. ' + { dessin: 'Cherche un dessin qui est tout seul.', taille: 'Cherche s’il y en a un plus grand ou plus petit.', sens: 'Cherche s’il y en a un tourné de l’autre côté.' }[genreIntrus(def)];
    },
    coffre: function (def, n, g) {
      return n < 2 ? 'On recopie dans l’ordre. Regarde le dessin qui clignote sur le papier jaune, et trouve le même !' : 'Maintenant, c’est ' + G[g].n + '. Touche le bouton qui brille !';
    }
  };
  function oui(def) {
    if (def.type === 'suite') return 'Oui ! C’est ' + G[def.reponse].n + '.';
    if (def.type === 'coffre') return 'Clic ! Le coffre est ouvert.';
    return 'Oui ! L’intrus, c’est ' + { dessin: G[def.cartes[def.reponse].g].n, taille: 'le plus petit', sens: 'celui qui est tourné de l’autre côté' }[genreIntrus(def)] + '.';
  }
  function consigne(t, parle, suite) { $('#consigne').textContent = t; etat.dit = etat.base = t; if (parle) parler(t, suite); }
  function aide(t) { $('#consigne').textContent = t; etat.dit = etat.base + ' ' + t; if (etat.age === '4') parler(t); else ajuster(); }
  function humeur(h) { chefBulle.classList.remove('content', 'doute'); void chefBulle.offsetWidth; chefBulle.classList.add(h); }
  function ouvrir(i) {
    etat.i = i; etat.e = 0; etat.encore = null; ecran('enquete'); fil(i);
    var d = $('#dossier'); d.style.animation = 'none'; void d.offsetWidth; d.style.animation = '';
    etape();
  }
  function etape(suite) {
    nettoyer(suite);
    var q = liste()[etat.i], def = etat.encore || q.etapes[etat.e], pas = $('#pas'), j;
    etat.def = def; etat.tour = (etat.tour || 0) + 1; etat.fautes = 0;
    $('#resolu').hidden = true; $('#dossier').classList.remove('choc');
    $('#numero').textContent = 'ENQUÊTE N° ' + (etat.i + 1); $('#titre').textContent = q.titre;
    pas.innerHTML = ''; if (q.etapes.length > 1) for (j = 0; j < q.etapes.length; j++) pas.appendChild(el('i', j < etat.e ? 'f' : ''));
    zone.innerHTML = ''; zone.className = 't-' + def.type;
    consigne(etat.encore ? ENCORE[def.type] : def.dit || DITS[def.type], etat.age === '4', suite);
    MODULES[def.type](def, zone, { ok: reussi, erreur: rate, def: def });
    ajuster();
  }
  // si tout ne tient pas sur la feuille (petit écran, long message), on resserre les cases et le clavier
  function ajuster() {
    zone.classList.remove('serre', 'serre2');
    function deborde() {
      return [zone, $('.travail', zone), $('.outil', zone), $('.secret', zone)].some(function (b) { return b && (b.scrollHeight > b.clientHeight + 1 || b.scrollWidth > b.clientWidth + 1); });
    }
    if (deborde()) zone.classList.add('serre');
    if (deborde()) zone.classList.add('serre2');
  }
  // Après une erreur, les boutons se reposent un instant : le temps de regarder l'aide, et taper partout au hasard
  // ne fait pas gagner de temps.
  function rate(texte) {
    son.faux(); humeur('doute'); etat.fautes++;
    etat.pause = true; zone.classList.add('pause');
    apres(etat.age === '4' ? 1100 : 450, function () { etat.pause = false; zone.classList.remove('pause'); });
    if (texte) aide(texte);
  }
  function reussi() {
    var q = liste()[etat.i], def = etat.def;
    humeur('content');
    // un message a une vingtaine de lettres et un coffre à indices se cherche : une petite erreur n'y compte pas
    if (joueur() && !etat.encore && def.type !== 'ecrire') JR.resultat(etat.fautes <= (def.clair ? 2 : /^(coffre|deduction)$/.test(def.type) ? 1 : 0));
    // À 4 ans, une étape trouvée seulement grâce à l'aide (ou en essayant tout) se rejoue une fois, avec d'autres dessins.
    if (etat.age === '4' && !etat.encore && etat.fautes >= (def.type === 'coffre' ? 3 : 2)) {
      etat.encore = D.varier(def, Math.floor(Math.random() * 1e9) + 1); confettis(14, 0.5, 0.45); parler(oui(def)); apres(500, function () { etape(true); }); return;
    }
    etat.encore = null;
    if (etat.e < q.etapes.length - 1) { confettis(26, 0.5, 0.45); etat.e++; if (etat.age === '4') parler(oui(def)); apres(500, function () { etape(true); }); return; }
    nettoyer();
    var f = faits(), neuf = !f[q.memo]; f[q.memo] = 1; garder();
    $('#chute').textContent = def.chute || ''; $('#chute').hidden = !def.chute;
    $('#resolu').hidden = false; $('#dossier').classList.add('choc');
    son.tampon(); apres(430, function () { confettis(70, 0.5, 0.5); fil(etat.i); if (neuf) { var li = $('#fil').children[etat.i]; if (li) li.classList.add('pop'); } });
    etat.dit = etat.age === '4' ? oui(def) + ' Enquête résolue, bravo ! Touche la flèche ' + (prochaine() < 0 ? 'pour voir ta carte d’agent.' : 'pour continuer.') : def.chute || '';
    apres(900, function () { parler(etat.dit); });
    $('#suite').setAttribute('aria-label', prochaine() < 0 ? 'Voir ma récompense' : 'Enquête suivante');
    apres(900, function () { $('#suite').focus({ preventScroll: true }); });
  }
  function suivant() { var p = prochaine(); son.tap(); if (p < 0) fin(); else ouvrir(p); }

  // ---------- la fin d'une série ----------
  function fin() {
    ecran('fin'); fil(-1);
    var a = etat.age, j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2), m = $('#medailles'), i, lien = $('#paquet');
    $('#grade').textContent = a === '4' ? 'Agent junior' : etat.livre === '9' ? 'Maître espion' : 'Agent spécial';
    $('#bravo').textContent = a === '4' ? 'Dix enquêtes, dix réussites : aucun coffre ne te résiste !' : etat.livre === '9' ? 'Carré, grille, lampes, mot-clé : tu perces les codes des vrais espions !' : 'Symboles, miroir, roue, morse : aucun code ne te résiste !';
    m.innerHTML = ''; for (i = 0; i < liste().length; i++) { var md = el('i'); md.style.setProperty('--i', i); m.appendChild(md); }
    // un paquet de cartes par âge et par jour : rejouer la série le même jour n'en redonne pas
    etat.adresse = '';
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') etat.adresse = window.Paquet.donner(a, 'jeu-codes-' + etat.livre + '-' + jour) || ''; } catch (e) { etat.adresse = ''; }
    lien.hidden = !etat.adresse; if (etat.adresse) lien.href = etat.adresse;
    son.fanfare(); confettis(120); apres(900, function () { confettis(90); }); apres(1900, function () { souffle(0, 0.2, 0.6, 260); confettis(60, 0.75, 0.6); });
    etat.dit = (a === '4' ? 'Bravo ! Dix enquêtes résolues : te voilà agent junior ! ' : etat.livre === '9' ? 'Bravo ! Te voilà maître espion. ' : 'Bravo ! Te voilà agent spécial. ') + (etat.adresse ? 'Touche le cadeau pour ouvrir ton paquet de cartes.' : 'Pour rejouer, touche le premier bouton.');
    apres(1200, function () { parler(etat.dit); });
  }

  // =====================================================================================
  //  4 ans
  // =====================================================================================
  var MODULES = {};

  MODULES.suite = function (def, z, api) {
    var rang = el('div', 'rang'), plateau = el('div', 'plateau'), trou = null, fini = false, noms = Object.keys(G), fautes = 0;
    def.ligne.forEach(function (g, i) {
      var c = el('span', 'jeton' + (g ? '' : ' trou'), g ? glyphe(g) : '<i>?</i>'); c.style.setProperty('--i', i); c.dataset.m = Math.floor(i / def.p) % 2;
      if (!g) trou = c; else son.note(noms.indexOf(g), 0.15 + i * 0.11);
      rang.appendChild(c);
    });
    rang.setAttribute('role', 'img');
    rang.setAttribute('aria-label', 'La suite : ' + def.ligne.map(function (g) { return g ? G[g].n : 'point d’interrogation'; }).join(', '));
    function vague(avecSon) {
      [].forEach.call(rang.children, function (c, i) {
        apres(i * 150, function () { c.classList.remove('saut'); void c.offsetWidth; c.classList.add('saut'); });
        var g = def.ligne[i] || (fini ? def.reponse : null); if (avecSon && g) son.note(noms.indexOf(g), i * 0.15);
      });
    }
    def.choix.forEach(function (g) {
      var b = el('button', 'jeton', glyphe(g)); b.setAttribute('aria-label', G[g].n);
      b.addEventListener('click', function () {
        if (fini || etat.pause) return;
        if (g === def.reponse) {
          fini = true; trou.innerHTML = glyphe(g); trou.classList.remove('trou'); trou.classList.add('pose'); son.bon();
          apres(350, function () { vague(true); }); apres(350 + def.ligne.length * 150 + 500, api.ok);
        } else {
          fautes++; b.classList.add('non'); api.erreur(AIDES.suite(def, fautes)); rang.classList.add('motif');   // l'aide : le motif qui se répète s'entoure
          apres(450, function () { b.classList.remove('non'); b.classList.add('eteint'); b.disabled = true; vague(true); });
        }
      });
      plateau.appendChild(b);
    });
    z.appendChild(rang); z.appendChild(plateau);
  };

  MODULES.intrus = function (def, z, api) {
    var table = el('div', 'table'), fini = false, fautes = 0, cartes = [];
    def.cartes.forEach(function (c, i) {
      var b = el('button', 'carteI', glyphe(c.g, c)); b.style.setProperty('--i', i);
      b.setAttribute('aria-label', G[c.g].n + (c.t ? ', plus petit' : '') + (c.s ? ', retourné' : ''));
      b.addEventListener('click', function () {
        if (fini || etat.pause) return;
        if (i === def.reponse) {
          fini = true; son.bon(); b.classList.remove('halo'); b.classList.add('trouve');
          cartes.forEach(function (x, k) { x.classList.remove('pareil'); if (k !== i) x.classList.add('eteint'); });
          apres(1500, api.ok);
        } else {
          fautes++; b.classList.add('non'); api.erreur(AIDES.intrus(def, fautes));
          apres(450, function () {
            b.classList.remove('non');
            // l'aide : la carte touchée saute avec une jumelle ; à la deuxième erreur, tous les pareils, et l'intrus s'allume
            var jumelle = [0, 1, 2].filter(function (k) { return k !== i && k !== def.reponse; })[0];
            cartes.forEach(function (x, k) { x.classList.remove('pareil'); void x.offsetWidth; if (fautes >= 2 ? k !== def.reponse : k === i || k === jumelle) x.classList.add('pareil'); });
            if (fautes >= 2) cartes[def.reponse].classList.add('halo');
          });
        }
      });
      cartes.push(b); table.appendChild(b);
    });
    z.appendChild(table);
  };

  MODULES.coffre = function (def, z, api) {
    var salle = el('div', 'salle'), note = el('div', 'note'), coffre = el('div', 'coffre'), touches = el('div', 'touches' + (def.touches.length > 4 ? ' trois' : '')), pos = 0, fautes = 0, fini = false;
    var dedans = el('div', 'dedans'), porte = el('div', 'porte'), ecranC = el('div', 'ecran'), volant = el('div', 'volant'), boutons = {};
    def.code.forEach(function (g) { note.appendChild(el('span', '', glyphe(g))); ecranC.appendChild(el('span')); });
    note.setAttribute('role', 'img'); note.setAttribute('aria-label', 'Le code : ' + def.code.map(function (g) { return G[g].n; }).join(', '));
    ['etoile', 'coeur', 'etoile'].forEach(function (g, i) { var s = el('span', '', glyphe(g)); s.style.setProperty('--i', i); s.style.setProperty('--t', [-12, 4, 14][i] + 'deg'); dedans.appendChild(s); });
    porte.appendChild(ecranC); porte.appendChild(volant); coffre.appendChild(dedans); coffre.appendChild(porte);
    function viser() {
      [].forEach.call(ecranC.children, function (s, i) { s.classList.toggle('ici', i === pos); });
      [].forEach.call(note.children, function (s, i) { s.classList.toggle('fait', i < pos); s.classList.toggle('vise', i === pos && fautes > 0); });
      Object.keys(boutons).forEach(function (g) { boutons[g].classList.toggle('halo', fautes >= 2 && g === def.code[pos]); });
    }
    def.touches.forEach(function (g) {
      var b = el('button', 'touche', glyphe(g)); b.setAttribute('aria-label', G[g].n); boutons[g] = b;
      b.addEventListener('click', function () {
        if (fini || etat.pause) return;
        if (g === def.code[pos]) {
          var s = ecranC.children[pos]; s.innerHTML = glyphe(g); s.classList.add('plein', 'pose'); son.clic(); son.note(pos + 2, 0.03);
          volant.style.transform = 'rotate(' + (pos + 1) * 60 + 'deg)'; pos++; fautes = 0;
          if (pos === def.code.length) { fini = true; viser(); apres(450, function () { coffre.classList.add('ouvert'); son.ouvre(); }); apres(2500, api.ok); return; }
        } else { fautes++; b.classList.add('non'); api.erreur(AIDES.coffre(def, fautes, def.code[pos])); apres(450, function () { b.classList.remove('non'); }); }
        viser();
      });
      touches.appendChild(b);
    });
    salle.appendChild(note); salle.appendChild(coffre); salle.appendChild(touches); z.appendChild(salle); viser();
  };

  // =====================================================================================
  //  7 ans : décoder un message (symboles, miroir, roue, morse)
  // =====================================================================================
  function decale(c, k) { return ABC[(ABC.indexOf(c) + k + 26) % 26]; }
  function points(c) { return D.morse[c].split('').map(function (x) { return '<i class="' + (x === '.' ? 'pt' : 'tr') + '"></i>'; }).join(''); }
  function lampions(n) { return [16, 8, 4, 2, 1].map(function (v) { return '<i class="' + (n & v ? 'on' : 'off') + '"></i>'; }).join(''); }
  function rangP(c) { var i = D.carre.indexOf(c); return [Math.floor(i / 5) + 1, i % 5 + 1]; }
  function coder(type, c, cle) {
    if (type === 'vigenere') return decale(c, cle);
    if (type === 'polybe') return rangP(c).join('');
    if (type === 'binaire') return lampions(ABC.indexOf(c) + 1);
    if (type === 'symboles') return glyphe(D.symboles[c], { mono: true });
    if (type === 'cesar') return decale(c, cle);
    if (type === 'morse') return points(c);
    return c;
  }
  function nomCode(type, c, cle) {
    if (type === 'vigenere') return decale(c, cle);
    if (type === 'polybe') return 'ligne ' + rangP(c)[0] + ', colonne ' + rangP(c)[1];
    if (type === 'binaire') return [16, 8, 4, 2, 1].map(function (v) { return ABC.indexOf(c) + 1 & v ? 'allumée' : 'éteinte'; }).join(', ');
    if (type === 'symboles') return G[D.symboles[c]].n;
    if (type === 'cesar') return decale(c, cle);
    if (type === 'morse') return D.morse[c].split('').map(function (x) { return x === '.' ? 'point' : 'trait'; }).join(' ');
    return c;
  }
  // message codé, en lecture seule (pour l'atelier d'écriture)
  function messageCode(type, texte, cle) {
    var mots = texte.split(' ').filter(Boolean), h;
    if (type === 'miroir') return '<div class="reflet">' + mots.map(function (m) { return '<span class="mot">' + m.split('').map(function (c) { return '<span class="l">' + c + '</span>'; }).join('') + '</span>'; }).join('') + '</div>';
    h = mots.map(function (m) { return '<div class="mot">' + m.split('').map(function (c) { return '<div class="case' + (type === 'morse' ? ' large' : '') + '"><div class="code' + (type === 'morse' ? ' morse' : '') + '">' + coder(type, c, cle) + '</div></div>'; }).join('') + '</div>'; }).join('');
    return '<div class="message">' + h + '</div>';
  }
  function clavier(surTouche, plus) {
    var k = el('div', 'clavier'), rangs = 'AZERTYUIOP QSDFGHJKLM WXCVBN', boutons = {};
    if (window.Langues && Langues.active) rangs = Langues.t(rangs);
    rangs.split(' ').forEach(function (r, n) {
      var d = el('div');
      r.split('').forEach(function (c) { var b = el('button', '', c); boutons[c] = b; b.addEventListener('click', function () { surTouche(c); }); d.appendChild(b); });
      if (n === 2 && plus) plus.forEach(function (p) {
        if (/vert/.test(p.cls)) { k.appendChild(d); d = el('div'); }   // le bouton vert a sa propre rangée
        var b = el('button', p.cls, p.txt); b.setAttribute('aria-label', p.nom); boutons[p.id] = b; b.addEventListener('click', function () { surTouche(p.id); }); d.appendChild(b);
      });
      k.appendChild(d);
    });
    k.boutons = boutons; return k;
  }

  function roue(cle, surCale) {
    var R = { rot: 0 }, pas = 360 / 26, i, a, h = '<svg class="roue" viewBox="-110 -110 220 220" role="img" aria-label="La roue à décalage"><circle class="ext" r="107"/>';
    for (i = 0; i < 26; i++) { a = (i * pas - 90 + pas / 2) * Math.PI / 180; h += '<line x1="' + 78 * Math.cos(a) + '" y1="' + 78 * Math.sin(a) + '" x2="' + 107 * Math.cos(a) + '" y2="' + 107 * Math.sin(a) + '" stroke="#b99a55" stroke-width="1"/>'; }
    h += '<circle class="pastO" r="12"/>';
    for (i = 0; i < 26; i++) { a = (i * pas - 90) * Math.PI / 180; h += '<text class="lo" x="' + (92.5 * Math.cos(a)).toFixed(1) + '" y="' + (92.5 * Math.sin(a)).toFixed(1) + '">' + ABC[i] + '</text>'; }
    h += '<circle class="int" r="78"/><g class="crans">';
    for (i = 0; i < 26; i++) { h += '<line x1="0" y1="-50" x2="0" y2="-78" transform="rotate(' + (i * pas + pas / 2) + ')"/>'; }
    h += '</g><circle class="pastI" r="11"/>';
    for (i = 0; i < 26; i++) h += '<text class="li">' + ABC[i] + '</text>';
    h += '<circle class="moyeu" r="27"/><path class="fl" d="M-17 -6a18 18 0 0 1 32-4M17 6a18 18 0 0 1-32 4M15-19v9h-9M-15 19v-9h9"/></svg>';
    var boite = el('div', '', h), svg = boite.firstChild, li = svg.querySelectorAll('.li'), lo = svg.querySelectorAll('.lo'), crans = $('.crans', svg), pO = $('.pastO', svg), pI = $('.pastI', svg);
    R.el = svg; R.vise = -1; R.montreI = false; R.regler = function (c) { cle = c; };
    function dessiner() {
      var j, ang;
      for (j = 0; j < 26; j++) { ang = ((j + R.rot) * pas - 90) * Math.PI / 180; li[j].setAttribute('x', (66 * Math.cos(ang)).toFixed(2)); li[j].setAttribute('y', (66 * Math.sin(ang)).toFixed(2)); }
      crans.setAttribute('transform', 'rotate(' + R.rot * pas + ')');
      var cran = ((Math.round(R.rot) % 26) + 26) % 26, cale = Math.abs(R.rot - Math.round(R.rot)) < 0.01 && cran === cle;
      svg.classList.toggle('calee', cale);
      [].forEach.call(lo, function (t, k) { t.classList.toggle('vise', k === R.vise); });
      if (R.vise >= 0) { ang = (R.vise * pas - 90) * Math.PI / 180; pO.setAttribute('cx', 92.5 * Math.cos(ang)); pO.setAttribute('cy', 92.5 * Math.sin(ang)); } pO.style.display = R.vise >= 0 ? '' : 'none';
      // la pastille dorée montre la lettre du milieu qui est en face (seulement en aide)
      var vis = R.vise >= 0 && R.montreI && Math.abs(R.rot - Math.round(R.rot)) < 0.01, jj = ((R.vise - cran) % 26 + 26) % 26;
      [].forEach.call(li, function (t, k) { t.classList.toggle('vise', vis && k === jj); });
      if (vis) { ang = (R.vise * pas - 90) * Math.PI / 180; pI.setAttribute('cx', 66 * Math.cos(ang)); pI.setAttribute('cy', 66 * Math.sin(ang)); } pI.style.display = vis ? '' : 'none';
      return cran;
    }
    R.cran = function () { return ((Math.round(R.rot) % 26) + 26) % 26; };
    R.poser = function (r, muet) {
      var avant = Math.round(R.rot); R.rot = r; var c = dessiner();
      if (Math.round(r) !== avant && !muet) son.cran();
      return c;
    };
    R.caler = function () { var c; R.rot = Math.round(R.rot); c = dessiner(); if (c === cle) { ton(784, 0, 0.12, 'triangle', 0.12); ton(1047, 0.1, 0.22, 'triangle', 0.12); } if (surCale) surCale(c === cle); };
    R.tourner = function (d) { R.poser(Math.round(R.rot) + d); R.caler(); };
    R.aller = function (but) {   // l'aide : la roue se place toute seule
      var d = ((but - R.cran()) % 26 + 26) % 26, sens = d > 13 ? -1 : 1, n = d > 13 ? 26 - d : d, k;
      for (k = 1; k <= n; k++) (function (k) { apres(k * 110, function () { R.poser(Math.round(R.rot) + sens); if (k === n) R.caler(); }); })(k);
    };
    R.dessiner = dessiner;
    var prise = null;
    function angle(ev) { var r = svg.getBoundingClientRect(); return Math.atan2(ev.clientY - r.top - r.height / 2, ev.clientX - r.left - r.width / 2) * 180 / Math.PI; }
    svg.addEventListener('pointerdown', function (ev) { prise = { a: angle(ev), r: R.rot }; try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } ev.preventDefault(); audio(); });
    svg.addEventListener('pointermove', function (ev) {
      if (!prise) return; var d = angle(ev) - prise.a; if (d > 180) d -= 360; if (d < -180) d += 360;
      // au-delà d'un demi-tour l'angle saute : on repart de la position courante
      R.poser(prise.r + d / pas); prise = { a: angle(ev), r: R.rot };
    });
    function lacher() { if (!prise) return; prise = null; R.caler(); }
    svg.addEventListener('pointerup', lacher); svg.addEventListener('pointercancel', lacher);
    dessiner();
    return R;
  }

  function decodeur(def, z, api) {
    var type = def.type, clair = def.clair, cle = def.cle || 0, deux = el('div', 'deux'), outil = el('aside', 'outil'), travail = el('div', 'travail'), msg = el('div', 'message'),
      cases = [], pos = 0, R = null, lampe = null, joue = 0, reflet = null, poche = null, legende = {}, tableM = {}, cleC = null,
      grille = type === 'grille', roues = type === 'cesar' || type === 'vigenere', cachee = !!def.connu, large = type === 'morse' || type === 'binaire', motCle = null, nl = 0, cellules = [];
    function cleDe(i) { return type === 'vigenere' ? ABC.indexOf(def.mot[i % def.mot.length]) : cle; }

    // --- le message
    if (type === 'miroir') { reflet = el('div', 'reflet'); reflet.setAttribute('role', 'img'); reflet.setAttribute('aria-label', 'Le message écrit en miroir'); }
    clair.split(' ').forEach(function (m) {
      var dm = el('div', 'mot'), rm = reflet ? el('span', 'mot') : null;
      m.split('').forEach(function (c) {
        var k = el('div', 'case' + (large ? ' large' : '')), l = el('div', 'lettre'), o = { c: c, k: k, l: l, err: 0, cle: cleDe(nl++) };
        if (type !== 'miroir' && !grille) { var cd = el('div', 'code' + (large ? ' morse' : ''), coder(type, c, o.cle)); cd.setAttribute('role', 'img'); cd.setAttribute('aria-label', nomCode(type, c, o.cle)); k.appendChild(cd); o.cd = cd; }
        else if (reflet) { o.r = el('span', 'l', c); rm.appendChild(o.r); }
        k.appendChild(l); dm.appendChild(k); cases.push(o);
      });
      msg.appendChild(dm); if (reflet) reflet.appendChild(rm);
    });

    // --- l'outil
    if (type === 'symboles') {
      var g = el('div', 'cles' + ((def.legende || ABC).length > 16 ? ' pleine' : ''));
      outil.appendChild(el('h3', '', 'La clé'));
      (def.legende || ABC).split('').forEach(function (c) { var e = el('div', 'cleS', glyphe(D.symboles[c], { mono: true }) + '<i>=</i>' + c); e.setAttribute('role', 'img'); e.setAttribute('aria-label', G[D.symboles[c]].n + ' égale ' + c); legende[c] = e; g.appendChild(e); });
      outil.appendChild(g);
    } else if (type === 'polybe') {
      var pb = el('div', 'polybe'), li, co;
      for (li = 0; li <= 5; li++) for (co = 0; co <= 5; co++) {
        var cp = li && co ? D.carre[(li - 1) * 5 + co - 1] : '', ep = el('div', cp ? 'm' : 'bord', cp || (li ? li : co ? co : ''));
        if (cp) legende[cp] = ep; pb.appendChild(ep);
      }
      outil.appendChild(el('h3', '', 'Le carré')); outil.appendChild(pb); outil.appendChild(el('p', '', '1er chiffre : la ligne. 2e chiffre : la colonne.'));
    } else if (type === 'binaire') {
      var tb = el('div', 'tableM');
      outil.appendChild(el('div', 'valeurs', [16, 8, 4, 2, 1].map(function (v) { return '<span><i class="on"></i>' + v + '</span>'; }).join('')));
      ABC.split('').forEach(function (c, i) { var e = el('div', 'm num', '<b>' + c + '</b>' + (i + 1)); tableM[c] = e; tb.appendChild(e); }); outil.appendChild(tb);
    } else if (grille) {
      var gr = el('div', 'grilleL'), texte = clair.replace(/ /g, ''), nc = texte.length / def.lignes, gi, gj;
      gr.style.gridTemplateColumns = 'repeat(' + nc + ', 1fr)';
      for (gi = 0; gi < def.lignes; gi++) for (gj = 0; gj < nc; gj++) { var eg = el('span', '', texte[gj * def.lignes + gi]); cellules[gj * def.lignes + gi] = eg; gr.appendChild(eg); }
      outil.appendChild(el('h3', '', 'La grille')); outil.appendChild(gr);
    } else if (roues) {
      R = roue(cachee ? -1 : cleDe(0), function () { viser(); });
      var reg = el('div', 'reglage'), gche = el('button', '', '◀'), drt = el('button', '', '▶');
      gche.setAttribute('aria-label', 'Tourner la roue d’un cran à gauche'); drt.setAttribute('aria-label', 'Tourner la roue d’un cran à droite');
      gche.addEventListener('click', function () { R.tourner(-1); }); drt.addEventListener('click', function () { R.tourner(1); });
      cleC = el('div', 'cleC', '<small>clé</small><u class="a">A</u>→<u class="b">' + (cachee ? '?' : decale('A', cleDe(0))) + '</u>');
      cleC.setAttribute('role', 'img'); cleC.setAttribute('aria-label', cachee ? 'La clé est à trouver' : 'La clé : le A du milieu va sous le ' + decale('A', cleDe(0)));
      if (def.mot) { motCle = el('div', 'motCle', '<small>mot-clé</small>' + def.mot.split('').map(function (c) { return '<b>' + c + '</b>'; }).join('')); outil.appendChild(motCle); }
      reg.appendChild(gche); reg.appendChild(cleC); reg.appendChild(drt); outil.appendChild(R.el); outil.appendChild(reg);
    } else if (type === 'morse') {
      var sig = el('div', 'signal'), rej = el('button', 'rejouer', 'Signal'), tm = el('div', 'tableM');
      lampe = el('div', 'lampe'); rej.setAttribute('aria-label', 'Rejouer le signal de la lettre');
      rej.addEventListener('click', function () { signal(true); });
      sig.appendChild(lampe); sig.appendChild(rej); outil.appendChild(sig);
      ABC.split('').forEach(function (c) { var e = el('div', 'm', '<b>' + c + '</b>' + points(c)); tableM[c] = e; tm.appendChild(e); });
      outil.appendChild(tm);
    } else {
      outil.appendChild(el('h3', '', 'Le miroir de poche'));
      poche = el('div', 'poche', '<i>?</i>'); outil.appendChild(poche);
      outil.appendChild(el('div', 'exemple', '<span>R</span><i></i><span>R</span>'));
      outil.appendChild(el('p', '', 'Dans un miroir, tout est retourné.'));
    }

    function signal(force) {   // la lampe épelle la lettre en cours : court, long…
      var o = cases[pos], n = ++joue, t = 0, pions; if (!o || !lampe || (calme && !force)) return;
      pions = o.cd.querySelectorAll('i');
      D.morse[o.c].split('').forEach(function (x, i) {
        var d = x === '.' ? 170 : 520;
        setTimeout(function () { if (n !== joue) return; lampe.classList.add('allumee'); pions[i].classList.add('vif'); son.bip(d / 1000); }, t);
        setTimeout(function () { lampe.classList.remove('allumee'); pions[i].classList.remove('vif'); }, t + d);
        t += d + 190;
      });
    }
    function viser() {
      var o = cases[pos];
      cases.forEach(function (x, i) { x.k.classList.toggle('ici', i === pos); if (x.r) x.r.classList.toggle('ici', i === pos); });
      Object.keys(legende).forEach(function (c) { legende[c].classList.toggle('vise', !!o && o.err >= 2 && c === o.c); });
      Object.keys(tableM).forEach(function (c) { tableM[c].classList.toggle('vise', !!o && o.err >= 2 && c === o.c); });
      cellules.forEach(function (e, i) { e.classList.toggle('fait', i < pos); e.classList.toggle('vise', !!o && o.err >= 2 && i === pos); });
      if (R) {
        if (o && !cachee) R.regler(o.cle);
        R.vise = o ? ABC.indexOf(decale(o.c, o.cle)) : -1; R.montreI = !!o && o.err >= 2; R.dessiner(); cleC.classList.toggle('vise', !!o && o.err >= 1 && R.cran() !== o.cle);
        if (motCle && o) { [].forEach.call(motCle.querySelectorAll('b'), function (b, i) { b.classList.toggle('ici', i === pos % def.mot.length); }); $('u.b', cleC).textContent = decale('A', o.cle); cleC.setAttribute('aria-label', 'La clé : le A du milieu va sous le ' + decale('A', o.cle)); }
        if (cachee) $('u.b', cleC).textContent = R.cran() ? decale('A', R.cran()) : '?';
      }
      if (poche) { if (o && o.err >= 2) { poche.innerHTML = '<b>' + o.c + '</b>'; poche.classList.add('montre'); } else { poche.innerHTML = '<i>?</i>'; poche.classList.remove('montre'); } }
    }
    function remplir(o, aide) { o.l.innerHTML = '<b>' + o.c + '</b>'; o.k.classList.add(aide ? 'aidee' : 'fait'); o.k.classList.add('fait'); if (o.r) o.r.classList.add('fait'); }
    function avancer() { pos++; if (pos >= cases.length) { viser(); joue++; apres(500, api.ok); return; } viser(); if (lampe) apres(350, function () { signal(false); }); }
    function conseil(o) {
      if (cachee && R.cran() !== cle) return 'Le premier mot est ' + def.connu + ' : son A est caché derrière le ' + decale('A', cle) + '. Place donc le A du milieu sous le ' + decale('A', cle) + '.';
      if (R && R.cran() !== o.cle && !cachee) return 'Tourne d’abord la roue : le A du milieu doit se placer sous le ' + decale('A', o.cle) + '.';
      if (o.err >= 2) return 'Un coup de pouce : la bonne lettre s’allume.';
      return { symboles: 'Regarde bien le dessin de la case, puis cherche le même dans la clé : sa lettre est écrite à côté.',
        cesar: 'Cherche la lettre codée sur le grand cercle. La vraie lettre est juste en dessous, sur le cercle du milieu.',
        vigenere: 'Cherche la lettre codée sur le grand cercle. La vraie lettre est juste en dessous, sur le cercle du milieu.',
        polybe: 'Le premier chiffre donne la ligne, le deuxième donne la colonne. La lettre est là où elles se croisent.',
        binaire: 'Compte seulement les lampes allumées : la première vaut 16, puis 8, 4, 2 et 1. Ajoute, puis cherche le numéro.',
        grille: 'Commence en haut à gauche et descends. En bas de la colonne, passe à la suivante.',
        morse: 'Regarde les points et les traits, dans l’ordre, puis cherche les mêmes dans le tableau.',
        miroir: 'Commence par la droite. La lettre à lire est marquée dans le message : imagine-la retournée.' }[type];
    }
    function taper(c) {
      var o = cases[pos]; if (!o || etat.pause || c.length !== 1 || ABC.indexOf(c) < 0) return;
      var b = kb.boutons[c];
      if (c === o.c) { remplir(o, false); son.lettre(pos); avancer(); return; }
      o.err++; api.erreur(conseil(o)); o.l.classList.remove('non'); void o.l.offsetWidth; o.l.classList.add('non');
      if (b) { b.classList.add('rate'); apres(700, function () { b.classList.remove('rate'); }); }
      if (R && o.err >= 2 && R.cran() !== o.cle) R.aller(o.cle);
      if (o.err >= 4) { apres(500, function () { if (cases[pos] === o) { remplir(o, true); avancer(); } }); }   // coup de pouce : la lettre se pose seule
      viser();
    }
    var kb = clavier(taper);
    etat.touche = function (t) { if (t.length === 1) taper(t.toUpperCase()); else if (R && t === 'ArrowLeft') R.tourner(-1); else if (R && t === 'ArrowRight') R.tourner(1); };
    etat.fin.push(function () { joue++; });
    if (reflet) travail.appendChild(reflet);
    travail.appendChild(msg); travail.appendChild(kb); deux.appendChild(outil); deux.appendChild(travail); z.appendChild(deux);
    viser(); if (lampe) apres(900, function () { signal(false); });
  }
  MODULES.polybe = MODULES.binaire = MODULES.grille = MODULES.vigenere = MODULES.symboles = MODULES.cesar = MODULES.morse = MODULES.miroir = decodeur;

  // =====================================================================================
  //  7 ans : la suite de nombres
  // =====================================================================================
  MODULES.nombres = function (def, z, api) {
    var deux = el('div', 'deux'), outil = el('aside', 'outil carnet'), travail = el('div', 'travail'), ligne = el('div', 'suiteN' + (def.termes.length > 4 ? ' long' : '')), pave = el('div', 'pave'), val = '', fautes = 0, fini = false, bonds = [], trou;
    outil.appendChild(el('h3', '', 'Le carnet')); outil.appendChild(el('div', 'gros', '+ ?'));
    outil.appendChild(el('p', '', 'De combien saute-t-on d’un nombre au suivant ?'));
    def.termes.concat([null]).forEach(function (n, i) {
      if (i) {
        var b = el('div', 'bond', '<svg viewBox="0 0 134 46" aria-hidden="true"><path d="M12 44C30 4 104 4 122 44"/><path class="tete" d="M112 38l10 6 2-12"/></svg><span>?</span>');
        bonds.push(b); ligne.appendChild(b);
      }
      var c = el('div', 'nb' + (n === null ? ' trou' : ''), n === null ? '?' : n); c.style.setProperty('--i', i); if (n === null) trou = c; else son.note(i, 0.15 + i * 0.12);
      ligne.appendChild(c);
    });
    ligne.setAttribute('role', 'img'); ligne.setAttribute('aria-label', 'La suite : ' + def.termes.join(', ') + ', et un nombre à trouver');
    function montrer() { trou.textContent = val || '?'; }
    function aider() {   // l'aide : les bonds s'écrivent, d'abord les premiers, puis tous, puis le dernier
      var n = fautes === 1 ? 2 : fautes === 2 ? bonds.length - 1 : bonds.length;
      bonds.forEach(function (b, i) { if (i < n && !b.classList.contains('vu')) { b.classList.add('vu'); b.lastChild.textContent = def.sauts[i]; } });
    }
    function taper(t) {
      if (fini || etat.pause) return;
      if (/^[0-9]$/.test(t)) { if (val.length < 3) { val += t; son.tap(); } }
      else if (t === 'Backspace') val = val.slice(0, -1);
      else if (t === 'Enter') {
        if (!val) return;
        if (Number(val) === def.reponse) { fini = true; trou.classList.remove('trou'); trou.classList.add('bon', 'pose'); son.bon(); bonds.forEach(function (b, i) { b.classList.add('vu'); b.lastChild.textContent = def.sauts[i]; }); apres(1400, api.ok); return; }
        fautes++; api.erreur(fautes === 1 ? 'Regarde les bonds qui viennent de s’écrire : de combien saute-t-on ?' : fautes === 2 ? 'Il ne manque que le dernier bond. Devine-le, puis ajoute-le à ' + def.termes[def.termes.length - 1] + '.' : 'Le dernier bond est ' + def.sauts[def.sauts.length - 1] + '. Ajoute-le à ' + def.termes[def.termes.length - 1] + '.'); trou.classList.remove('non'); void trou.offsetWidth; trou.classList.add('non'); val = ''; aider();
      }
      montrer();
    }
    '1234567890'.split('').forEach(function (c, i) { var b = el('button', '', c); b.addEventListener('click', function () { taper(c); }); pave.appendChild(b); if (i === 4) { var x = el('button', 'gris', '⌫'); x.setAttribute('aria-label', 'Effacer'); x.addEventListener('click', function () { taper('Backspace'); }); pave.appendChild(x); } });
    var ok = el('button', 'vert', 'OK'); ok.setAttribute('aria-label', 'Valider ma réponse'); ok.addEventListener('click', function () { taper('Enter'); }); pave.appendChild(ok);
    etat.touche = taper;
    travail.appendChild(ligne); travail.appendChild(pave); deux.appendChild(outil); deux.appendChild(travail); z.appendChild(deux);
  };

  // =====================================================================================
  //  7 ans : le coffre à indices (trouver le code par déduction)
  // =====================================================================================
  MODULES.deduction = function (def, z, api) {
    var n = def.code.length, images = !!G[def.symboles[0]], deux = el('div', 'deux'), outil = el('aside', 'outil'), travail = el('div', 'travail'), essais = el('div', 'essais'),
      mien = el('div', 'monEssai'), touches = el('div', 'touchesM'), choix = [], verrou = [], cases = [], boutons = {}, fautes = 0, fini = false, miens = [], essayer;
    function sym(s) { return images ? glyphe(s) : s; }
    function nom(s) { return images ? G[s].n : s; }
    function retour(e) { var b = 0, m = 0; e.forEach(function (x, i) { if (def.code[i] === x) b++; else if (def.code.indexOf(x) >= 0) m++; }); return { bien: b, mal: m }; }
    function rangee(e, r, cls, i) {
      var d = el('div', 'essai ' + cls), h = '', k, t = [];
      e.forEach(function (s) { h += '<span class="sym">' + sym(s) + '</span>'; });
      h += '<span class="retour">';
      for (k = 0; k < r.bien; k++) h += PION.bien; for (k = 0; k < r.mal; k++) h += PION.mal;
      if (!r.bien && !r.mal) h += PION.rien;
      h += '</span>'; d.innerHTML = h; d.style.setProperty('--i', i || 0);
      if (r.bien) t.push(r.bien + ' bien placé' + (r.bien > 1 ? 's' : '')); if (r.mal) t.push(r.mal + ' mal placé' + (r.mal > 1 ? 's' : ''));
      d.setAttribute('role', 'img'); d.setAttribute('aria-label', 'Essai ' + e.map(nom).join(' ') + ' : ' + (t.join(', ') || 'rien de bon'));
      return d;
    }
    outil.appendChild(el('h3', '', 'Les indices'));
    outil.appendChild(el('div', 'legendeM', '<div>' + PION.bien + '<span>un bon ' + (images ? 'dessin' : 'chiffre') + ', à la bonne place</span></div><div>' + PION.mal + '<span>un bon ' + (images ? 'dessin' : 'chiffre') + ', mais à déplacer</span></div><div>' + PION.rien + '<span>rien de bon dans cet essai</span></div>'));
    if (n > 3) essais.classList.add('double', 'quatre');
    def.indices.forEach(function (c, i) { essais.appendChild(rangee(c.essai, c, '', i)); });
    function dessiner() {
      var libre = -1;
      cases.forEach(function (c, i) {
        c.innerHTML = choix[i] ? sym(choix[i]) : ''; c.classList.toggle('plein', !!choix[i]); c.classList.toggle('verrou', !!verrou[i]);
        if (!choix[i] && libre < 0) libre = i; c.classList.remove('ici');
        c.setAttribute('aria-label', 'Case ' + (i + 1) + (choix[i] ? ' : ' + nom(choix[i]) + (verrou[i] ? ' (trouvé)' : ', toucher pour retirer') : ' : vide'));
      });
      if (libre >= 0) cases[libre].classList.add('ici');
      def.symboles.forEach(function (s) { boutons[s].disabled = choix.indexOf(s) >= 0; });
      essayer.disabled = libre >= 0;
    }
    function poser(s) { var i; if (fini || choix.indexOf(s) >= 0) return; for (i = 0; i < n; i++) if (!choix[i]) { choix[i] = s; son.tap(); break; } dessiner(); }
    function tenter() {
      if (fini || etat.pause || choix.filter(Boolean).length < n) return;
      var r = retour(choix), i;
      if (r.bien === n) { fini = true; son.ouvre(); cases.forEach(function (c) { c.classList.add('verrou', 'pose'); }); essayer.disabled = true; apres(1500, api.ok); return; }
      // l'aide : l'essai rejoint les indices, avec ses propres pions ; tous les trois essais, une case se dévoile
      fautes++; api.erreur(fautes % 3 === 0 ? 'Un coup de pouce : une bonne case reste posée. Cherche les autres !' : 'Ton essai devient un indice de plus. Cherche d’abord ce qui est impossible, puis ce qui est déjà à sa place.');
      var d = rangee(choix.slice(), r, 'moi', 0); essais.classList.add('double'); essais.appendChild(d); miens.push(d); if (miens.length > (n > 3 ? 2 : 3)) essais.removeChild(miens.shift());
      if (fautes % 3 === 0) for (i = 0; i < n; i++) if (!verrou[i]) { verrou[i] = true; break; }
      for (i = 0; i < n; i++) choix[i] = verrou[i] ? def.code[i] : null;
      dessiner();
    }
    for (var i = 0; i < n; i++) (function (i) {
      var c = el('button', 'sym'); c.addEventListener('click', function () { if (!fini && !verrou[i] && choix[i]) { choix[i] = null; dessiner(); } });
      cases.push(c); mien.appendChild(c); choix.push(null); verrou.push(false);
    })(i);
    essayer = el('button', 'essayer', 'Essayer'); essayer.addEventListener('click', tenter); mien.appendChild(essayer);
    def.symboles.forEach(function (s) { var b = el('button', images ? 'img' : '', sym(s)); b.setAttribute('aria-label', nom(s)); b.addEventListener('click', function () { poser(s); }); boutons[s] = b; touches.appendChild(b); });
    etat.touche = function (t) {
      if (t === 'Enter') tenter();
      else if (t === 'Backspace') { for (var k = n - 1; k >= 0; k--) if (choix[k] && !verrou[k]) { choix[k] = null; break; } dessiner(); }
      else if (!images && def.symboles.indexOf(t) >= 0) poser(t);
    };
    travail.appendChild(essais); travail.appendChild(mien); travail.appendChild(touches); deux.appendChild(outil); deux.appendChild(travail); z.appendChild(deux); dessiner();
  };

  // =====================================================================================
  //  7 ans : écrire son propre message, puis le faire deviner
  // =====================================================================================
  MODULES.ecrire = function (def, z, api) {
    var NOMS = { symboles: 'Dessins', miroir: 'Miroir', cesar: 'Roue', morse: 'Morse' }, type = 'symboles', cle = 3, texte = '';
    function propre() { return texte.replace(/ +$/, ''); }
    function cleHtml() { return '<small>clé</small><u class="a">A</u>→<u class="b">' + decale('A', cle) + '</u>'; }

    function atelier() {
      nettoyer(); z.innerHTML = ''; consigne(def.dit, false);
      var deux = el('div', 'deux'), outil = el('aside', 'outil codes'), travail = el('div', 'travail'), secret = el('div', 'secret'), apercu = el('div'), saisie = el('div', 'saisie'), reg = el('div', 'reglage'), cleC = el('div', 'cleC'), choixB = {};
      saisie.setAttribute('translate', 'no');   // ce que l’enfant écrit reste comme il l’écrit
      outil.appendChild(el('h3', '', 'Choisis ton code'));
      Object.keys(NOMS).forEach(function (t) {
        var b = el('button', 'codeChoix', '<span class="ico">' + ICONE[t]() + '</span>' + NOMS[t]); choixB[t] = b;
        b.addEventListener('click', function () { type = t; son.tap(); maj(); }); outil.appendChild(b);
      });
      var g = el('button', '', '◀'), dr = el('button', '', '▶');
      g.setAttribute('aria-label', 'Clé précédente'); dr.setAttribute('aria-label', 'Clé suivante');
      g.addEventListener('click', function () { cle = cle <= 1 ? 25 : cle - 1; son.cran(); maj(); }); dr.addEventListener('click', function () { cle = cle >= 25 ? 1 : cle + 1; son.cran(); maj(); });
      reg.appendChild(g); reg.appendChild(cleC); reg.appendChild(dr); outil.appendChild(reg);
      secret.appendChild(apercu); secret.appendChild(saisie);
      function maj() {
        Object.keys(choixB).forEach(function (t) { choixB[t].setAttribute('aria-pressed', t === type ? 'true' : 'false'); });
        reg.style.visibility = type === 'cesar' ? 'visible' : 'hidden'; cleC.innerHTML = cleHtml();
        apercu.innerHTML = propre() ? messageCode(type, propre(), cle) : '<span class="vide">Ton message codé apparaîtra ici.</span>';
        saisie.textContent = texte; kb.boutons.pret.disabled = propre().replace(/ /g, '').length < 2; ajuster();
      }
      function taper(t) {
        if (t === 'Backspace') texte = texte.slice(0, -1);
        else if (t === ' ') { if (texte && texte.slice(-1) !== ' ' && texte.length < def.max + 3) texte += ' '; }
        else if (t === 'pret' || t === 'Enter') { if (propre().replace(/ /g, '').length >= 2) { son.bon(); montrer(); } return; }
        else if (t.length === 1 && ABC.indexOf(t.toUpperCase()) >= 0 && texte.replace(/ /g, '').length < def.max) { texte += t.toUpperCase(); son.tap(); }
        maj();
      }
      var kb = clavier(taper, [{ id: ' ', txt: 'espace', cls: 'large', nom: 'Espace' }, { id: 'Backspace', txt: '⌫', cls: '', nom: 'Effacer' }, { id: 'pret', txt: 'C’est prêt !', cls: 'vert', nom: 'C’est prêt' }]);
      etat.touche = taper;
      travail.appendChild(secret); travail.appendChild(kb); deux.appendChild(outil); deux.appendChild(travail); z.appendChild(deux); maj();
    }

    function montrer() {
      nettoyer(); z.innerHTML = ''; texte = propre();
      consigne('Voilà ton message secret ! Montre-le à quelqu’un. Saura-t-il le lire ?', false);
      var m = el('div', 'montre'), s = el('div', 'secret', messageCode(type, texte, cle)), b = el('div', 'boutons'), deviner = el('button', 'gros-bouton vert', 'Faire deviner ici'), changer = el('button', 'gros-bouton clair', 'Changer mon message'), finir = el('button', 'gros-bouton', 'Mission accomplie');
      m.appendChild(el('h3', '', 'Message secret · code ' + NOMS[type].toLowerCase()));
      if (type === 'cesar') { var c = el('div', 'cleC', cleHtml()); s.appendChild(c); }
      deviner.addEventListener('click', function () {
        nettoyer(); z.innerHTML = ''; son.tap();
        consigne('Passe l’écran à quelqu’un : à son tour de décoder ton message !', false);
        decodeur({ type: type, clair: texte, cle: cle }, z, { ok: api.ok, erreur: api.erreur }); ajuster();
      });
      changer.addEventListener('click', function () { son.tap(); atelier(); });
      finir.addEventListener('click', function () { api.ok(); });
      b.appendChild(deviner); b.appendChild(changer); b.appendChild(finir); m.appendChild(s); m.appendChild(b); z.appendChild(m); ajuster();
    }
    atelier();
  };

  // ---------- mise en route ----------
  $('#decor').innerHTML = decor();
  ['#chefAccueil', '#chefBulle', '#chefFin'].forEach(function (s) { $(s).innerHTML = chat(); });
  $('[data-icone="formes"]').innerHTML = '<svg viewBox="0 0 100 100"><g transform="translate(4 6) scale(.46)">' + G.rond.d.replace('<circle', '<circle fill="' + G.rond.c + '"') + '</g><g transform="translate(50 6) scale(.46)">' + G.carre.d.replace('<rect', '<rect fill="' + G.carre.c + '"') + '</g><g transform="translate(4 50) scale(.46)" fill="' + G.etoile.c + '">' + G.etoile.d + '</g><text x="73" y="76" font-size="44" font-weight="800" text-anchor="middle" dominant-baseline="central" fill="#fff">?</text></svg>';
  $('[data-icone="roue"]').innerHTML = ICONE.cesar().replace('style="width:6rem;height:6rem"', '');
  [].forEach.call(document.querySelectorAll('.badge'), function (b) { b.addEventListener('click', function () { audio(); son.bon(); choisirAge(b.dataset.age); }); });
  $('#maison').addEventListener('click', function () { son.tap(); if (corps.dataset.ecran === 'tableau') accueil(); else tableau(); });
  $('#suite').addEventListener('click', suivant);
  function accueil() { ecran('accueil'); annoncer(ACCUEIL, true); }
  ['#redire', '#reecouter'].forEach(function (s) { $(s).addEventListener('click', function () { audio(); parler(etat.dit); }); });
  if (!window.speechSynthesis) corps.classList.add('sansVoix');
  $('#rejouer').addEventListener('click', function () { nouvelleSerie(etat.livre); etat.enquetes = serie(); garder(); son.tap(); tableau(); });
  $('#autrePage').addEventListener('click', function () { son.tap(); choisirLivre(etat.livre === '9' ? '7' : '9'); });
  $('#changer').addEventListener('click', function () { son.tap(); accueil(); });
  var bSon = $('#son');
  function majSon() { bSon.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); bSon.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  bSon.addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); son.bon(); } });
  majSon();
  document.addEventListener('keydown', function (ev) {
    if (ev.ctrlKey || ev.metaKey || ev.altKey || !etat.touche || corps.dataset.ecran !== 'enquete' || !$('#resolu').hidden) return;
    var t = ev.key, sur = document.activeElement;
    if ((t === 'Enter' || t === ' ') && sur && sur.tagName === 'BUTTON') return;   // laisser le bouton faire son travail
    if (t.length === 1 || t === 'Backspace' || t === 'Enter' || t === 'ArrowLeft' || t === 'ArrowRight') { etat.touche(t); if (t === 'Backspace' || t === ' ') ev.preventDefault(); }
  });
  window.addEventListener('resize', function () { ficelle(); if (corps.dataset.ecran === 'enquete') ajuster(); });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  if (cran() >= 8.8) $('.badge[data-age="7"] .quoi').textContent = 'Carré des espions, lampes, mot-clé et grands coffres';
  ecran('accueil'); etat.dit = ACCUEIL;   // le navigateur ne laisse pas parler avant le premier toucher : « réécouter » le dit
  // pour les essais automatiques (outils/jouer.js) : où en est la partie, rien de plus
  window.__codes = { etat: function () { return { ecran: corps.dataset.ecran, age: etat.age, i: etat.i, e: etat.e, tour: etat.tour, fautes: etat.fautes, encore: !!etat.encore, livre: etat.livre, avance: etat.avance, serie: etat.livre ? memo.serie[etat.livre] : 0, def: etat.def, resolu: !$('#resolu').hidden }; } };
})();
