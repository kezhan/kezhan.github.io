// L'atelier des artistes : le moteur du jeu. Les missions sont dans donnees.js, les dessins dans dessins.js, la toile dans toile.js.
// Rien ne sort du navigateur : l'avancement, le réglage du son et la galerie sont gardés sur l'appareil (localStorage).
(function () {
  'use strict';
  var D = window.ARTISTES_DONNEES, X = window.ARTISTES_DESSINS, T = window.ARTISTES_TOILE;
  var corps = document.body, calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  function $(s, r) { return (r || document).querySelector(s); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }
  function bouton(cls, html, nom, f) { var b = el('button', cls, html); if (nom) b.setAttribute('aria-label', nom); if (f) b.addEventListener('click', f); return b; }
  function coul(c) { return T.couleurs[c][0]; }

  // ---------- mémoire locale ----------
  var CLE = 'jeu-artistes', MAX_GALERIE = 18, memo = { muet: false, fait: { '4': [], '7': [], '9': [] }, serie: { '4': 0, '7': 0, '9': 0 }, galerie: [] };
  function oeuvreValide(o) {
    if (!o || typeof o !== 'object' || typeof o.t !== 'string') return false;
    if (o.k === 'g') return !!T.grilles[o.g] && Array.isArray(o.cc);
    return Array.isArray(o.o) && o.o.every(function (g) { return g && T.outils[g.t] && Array.isArray(g.p) && g.p.length >= 2 && (g.t === 'gomme' || T.couleurs[g.c]); });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.muet = !!lu.muet;
      ['4', '7', '9'].forEach(function (a) {
        if (lu.fait && Array.isArray(lu.fait[a])) memo.fait[a] = lu.fait[a].slice(0, D.nombre).map(function (x) { return x ? 1 : 0; });
        if (lu.serie && lu.serie[a] > 0) memo.serie[a] = Math.floor(lu.serie[a]) || 0;
      });
      if (Array.isArray(lu.galerie)) memo.galerie = lu.galerie.filter(oeuvreValide).slice(0, MAX_GALERIE);
    }
  } catch (e) { /* pas de mémoire, ou mémoire abîmée : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); return true; } catch (e) { return false; } }

  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.serie[a] > 0 || memo.fait[a].filter(Boolean).length === D.nombre; }
  function serieDe(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && memo.fait['9'].length) ? '9' : p; }

  var etat = { age: null, i: 0, e: 0, fin: [], adresse: '', fautes: 0, ratees: 0, pause: false, missions: null, libre: null, oeuvre: null, tour: 0 };
  var minuteries = [], minaBulle = $('#minaBulle'), zone = $('#feuille');
  function apres(ms, f) { var id = setTimeout(f, calme ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }
  function nettoyer() { minuteries.forEach(clearTimeout); minuteries = []; etat.pause = false; zone.classList.remove('pause'); etat.fin.forEach(function (f) { f(); }); etat.fin = []; if (window.speechSynthesis) speechSynthesis.cancel(); }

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
    note: function (i, quand) { ton(GAMME[((i % 10) + 10) % 10], quand || 0, 0.26, 'triangle', 0.12); },
    bon: function () { ton(660, 0, 0.12, 'triangle', 0.13); ton(880, 0.09, 0.2, 'triangle', 0.13); },
    faux: function () { ton(220, 0, 0.22, 'sine', 0.13, 165); },
    pose: function () { souffle(0, 0.06, 0.35, 900); ton(300, 0, 0.09, 'sine', 0.14, 180); },
    prend: function () { ton(700, 0, 0.05, 'triangle', 0.07); },
    pinceau: function () { souffle(0, 0.16, 0.12, 1800); },
    goutte: function (i) { ton(GAMME[i % 10] * 2, 0, 0.09, 'sine', 0.09); },
    papier: function () { souffle(0, 0.1, 0.3, 3200); souffle(0.06, 0.08, 0.22, 2400); },
    tampon: function () { souffle(0, 0.07, 0.5, 500); ton(140, 0, 0.1, 'sine', 0.2, 90); },
    efface: function () { souffle(0, 0.2, 0.18, 2600); },
    cadre: function () { souffle(0, 0.08, 0.5, 400); [523, 659, 784, 1047].forEach(function (f, i) { ton(f, 0.1 + i * 0.09, 0.35, 'triangle', 0.12); }); },
    ruban: function () { souffle(0.3, 0.22, 0.5, 300); [659, 784, 988, 1319].forEach(function (f, i) { ton(f, 0.42 + i * 0.09, 0.4, 'triangle', 0.12); }); },
    fanfare: function () { [523, 523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { ton(f, i * 0.16, i === 7 ? 0.9 : 0.2, 'triangle', 0.14); ton(f / 2, i * 0.16, 0.2, 'sine', 0.08); }); }
  };

  // ---------- voix (celle de l'appareil, si elle existe) ----------
  var voix = null;
  function choisirVoix() {
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return x.localService; })[0] || v[0] || null;
  }
  function parler(t) {
    if (memo.muet || !window.speechSynthesis || !t) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }

  // ---------- petits dessins des fiches ----------
  function tache(c, cls) { return X.svg('<path d="M50 8c20-4 40 10 40 30 0 14 8 22 2 36-8 16-34 20-52 14C22 82 6 76 8 54 10 30 28 12 50 8z" fill="' + coul(c) + '"/><ellipse cx="36" cy="34" rx="10" ry="6" fill="#fff" opacity=".35"/>', '0 0 100 100', cls || 'tache'); }
  function tamponSvg(k, cls) { var t = D.tampons[k]; return X.svg('<path d="' + X.formes[t[0]].d + '" fill="' + coul(t[1]) + '"/>', '-54 -54 108 108', cls || 'tp'); }
  function pot(c) { return X.svg('<path d="M14 30h72l-8 62H22z" fill="#d9dde6"/><path d="M14 30h72l-2 14H16z" fill="' + c + '"/><ellipse cx="50" cy="30" rx="36" ry="9" fill="' + c + '"/><path d="M62 38c0 12 6 14 6 24 0 6-10 6-10 0 0-8 2-10 0-20z" fill="' + c + '"/><path d="M12 30a38 11 0 0 1 76 0" fill="none" stroke="#9aa0ad" stroke-width="3"/>', '0 0 100 100', 'potS'); }
  var ICONE = {
    points: function () { return X.picto.points; }, papier: function () { return X.picto.papier; },
    chaud: function () { return X.picto.soleil + X.picto.flocon; },
    loupe: function () { return X.svg('<circle cx="17" cy="17" r="11" fill="#cfeaf7" stroke="currentColor" stroke-width="4"/><path d="M25 25l10 10" stroke="currentColor" stroke-width="5" stroke-linecap="round"/><circle cx="17" cy="17" r="4" fill="#e23d3d"/>', '0 0 40 40'); },
    nuances: function () { return X.svg('<rect x="2" y="10" width="11" height="20" rx="2" fill="#bcd9f5"/><rect x="14.5" y="10" width="11" height="20" rx="2" fill="#5a9be0"/><rect x="27" y="10" width="11" height="20" rx="2" fill="#1d4f9a"/>', '0 0 40 40'); },
    papillon: function () { return X.svg('<path d="M19 20C12 4 2 6 3 15c1 7 8 8 16 7zM21 20C28 4 38 6 37 15c-1 7-8 8-16 7zM19 22c-8 0-12 6-9 11 3 4 8 0 9-9zM21 22c8 0 12 6 9 11-3 4-8 0-9-9z" fill="#f27aa8"/><path d="M20 12v20" stroke="#2b2540" stroke-width="3.5" stroke-linecap="round"/>', '0 0 40 40'); },
    frise: function () { return tamponSvg(0) + tamponSvg(1) + tamponSvg(0); },
    modeler: function () { return X.svg('<circle cx="20" cy="11" r="8" fill="#f0b48a"/><ellipse cx="20" cy="26" rx="10" ry="11" fill="#e23d3d"/><rect x="2" y="20" width="9" height="5" rx="2.5" fill="#f0b48a"/><rect x="29" y="20" width="9" height="5" rx="2.5" fill="#f0b48a"/>', '0 0 40 40'); },
    grille: function () { return X.svg('<rect x="3" y="5" width="34" height="30" fill="#fff"/><rect x="3" y="5" width="12" height="18" fill="#e23d3d"/><rect x="27" y="23" width="10" height="12" fill="#2a4fb8"/><rect x="15" y="5" width="12" height="8" fill="#ffd92e"/><path d="M3 5h34v30H3zM15 5v30M27 5v30M3 23h34M15 13h22" fill="none" stroke="#17141c" stroke-width="2.5"/>', '0 0 40 40'); },
    genres: function () { return X.picto.portrait + X.picto.paysage; },
    perspective: function () { return X.svg('<rect width="40" height="16" fill="#bfe6f5"/><rect y="16" width="40" height="24" fill="#86cf7a"/><path d="M19 16h2l11 24H8z" fill="#e8c77a"/><circle cx="31" cy="22" r="6" fill="#2f8a48"/><circle cx="24" cy="15" r="2.5" fill="#2f8a48"/>', '0 0 40 40'); },
    lumiere: function () { return X.svg(X.boule(-0.8, -0.6, { cx: 20, cy: 20, r: 14, ombre: false }) + '<circle cx="6" cy="6" r="4" fill="#ffd92e"/>', '0 0 40 40'); },
    visage: function () { return X.svg('<ellipse cx="20" cy="20" rx="13" ry="17" fill="#f3cba4"/><path d="M7 20h26" stroke="#e23d3d" stroke-width="1.5" stroke-dasharray="3 2"/><circle cx="14" cy="20" r="2.2" fill="#2b2540"/><circle cx="26" cy="20" r="2.2" fill="#2b2540"/><path d="M15 29c3 2 7 2 10 0" fill="none" stroke="#b0443a" stroke-width="2" stroke-linecap="round"/>', '0 0 40 40'); },
    styles: function () { return X.svg('<path d="M20 4C9 4 3 12 3 20s6 16 15 16c4 0 3-4 2-6-1-3 1-5 4-5h5c5 0 8-3 8-8 0-8-7-13-17-13z" fill="#e8c77a"/><circle cx="12" cy="15" r="3.4" fill="#e23d3d"/><circle cx="21" cy="11" r="3.4" fill="#ffd92e"/><circle cx="30" cy="16" r="3.4" fill="#2a4fb8"/><circle cx="11" cy="25" r="3.4" fill="#3aa655"/>', '0 0 40 40'); }
  };

  // ---------- confettis ----------
  var toileC = $('#confettis'), pinceauC = toileC.getContext('2d'), bouts = [], tourne = false;
  function confettis(n, x, y) {
    if (calme) return;
    var L = toileC.width = innerWidth, H = toileC.height = innerHeight, c = ['#e23d3d', '#ffd92e', '#3aa655', '#1aa0e0', '#f27aa8', '#8a4fc7'], i;
    for (i = 0; i < n; i++) {
      var a = Math.random() * Math.PI * 2, v = 4 + Math.random() * 11;
      bouts.push({ x: x == null ? Math.random() * L : x * L, y: y == null ? -20 : y * H, vx: x == null ? (Math.random() - 0.5) * 4 : Math.cos(a) * v, vy: x == null ? 2 + Math.random() * 4 : Math.sin(a) * v - 5,
        r: Math.random() * 6, vr: (Math.random() - 0.5) * 0.4, t: 7 + Math.random() * 9, c: c[i % c.length], vie: 150 + Math.random() * 60 });
    }
    if (!tourne) { tourne = true; requestAnimationFrame(peindreC); }
  }
  function peindreC() {
    pinceauC.clearRect(0, 0, toileC.width, toileC.height);
    bouts = bouts.filter(function (b) { return b.vie > 0 && b.y < toileC.height + 30; });
    bouts.forEach(function (b) {
      b.x += b.vx; b.y += b.vy; b.vy += 0.22; b.vx *= 0.985; b.r += b.vr; b.vie--;
      pinceauC.save(); pinceauC.translate(b.x, b.y); pinceauC.rotate(b.r); pinceauC.globalAlpha = Math.min(1, b.vie / 30); pinceauC.fillStyle = b.c;
      pinceauC.beginPath(); pinceauC.arc(0, 0, b.t / 2.4, 0, 7); pinceauC.fill(); pinceauC.restore();
    });
    if (bouts.length) requestAnimationFrame(peindreC); else { tourne = false; pinceauC.clearRect(0, 0, toileC.width, toileC.height); }
  }

  // ---------- écrans ----------
  var ECRANS = ['accueil', 'atelier', 'mission', 'galerie', 'fin'];
  function ecran(nom) {
    nettoyer(); corps.dataset.ecran = nom;
    ECRANS.forEach(function (id) { $('#' + id).hidden = id !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'atelier' ? 'Revenir à l’entrée' : 'Revenir à l’atelier');
    if (nom !== 'mission') zone.innerHTML = '';
    $('#reecouter').hidden = nom !== 'atelier' && nom !== 'fin' || etat.age !== '4' || !window.speechSynthesis;   // pendant une mission, le bouton est dans la bulle
  }
  function liste() { return etat.missions; }
  function nouvelleSerie(a) { memo.fait[a] = []; memo.serie[a] = (memo.serie[a] || 0) + 1; }
  function faits() { return memo.fait[etat.age] || (memo.fait[etat.age] = []); }
  function prochaine() { var f = faits(), i; for (i = 0; i < liste().length; i++) if (!f[i]) return i; return -1; }
  function fil(ici) {
    var o = $('#fil'), f = faits(); o.innerHTML = '';
    liste().forEach(function (q, i) { var li = el('li', (f[i] ? 'ok' : '') + (i === ici ? ' ici' : '')); li.style.setProperty('--c', ['#e23d3d', '#f58a1f', '#ffd92e', '#3aa655', '#1aa0e0', '#2a4fb8', '#8a4fc7', '#f27aa8'][i % 8]); li.setAttribute('aria-label', 'Mission ' + (i + 1) + (f[i] ? ' : réussie' : '')); o.appendChild(li); });
  }
  function choisirAge(a) {
    etat.age = a; corps.dataset.age = a === '9' ? '7' : a; corps.dataset.serie = a; etat.missions = D.serie(a, memo.serie[a]);
    if (prochaine() < 0) { nouvelleSerie(a); etat.missions = D.serie(a, memo.serie[a]); }   // tout était réussi : une nouvelle série
    garder(); atelier();
  }
  function atelier() {
    ecran('atelier'); fil(-1); etat.libre = null;
    $('#plusFacile').hidden = etat.age === '4'; $('#plusDifficile').hidden = etat.age === '9' || etat.age === '7' && !(finie('7') || memo.fait['9'].length || cran() >= 8.8);
    var o = $('#fiches'), f = faits(), p = prochaine(); o.innerHTML = '';
    liste().forEach(function (q, i) {
      var li = el('li'), b = el('button', 'fiche' + (f[i] ? ' ok' : '') + (i === p ? ' prochaine' : ''));
      b.style.setProperty('--r', [-2, 1.5, -1, 2.2, -1.6, 1.8, -2.4, 1][i] + 'deg'); b.style.setProperty('--i', i);
      b.innerHTML = '<span class="num">' + (i + 1) + '</span><span class="ico">' + (ICONE[q.icone] ? ICONE[q.icone]() : D.G.ICONES[q.icone]) + '</span><b>' + q.titre + '</b>';
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + q.titre + (f[i] ? ' (réussie)' : ''));
      b.addEventListener('click', function () { son.tap(); ouvrir(i); });
      li.appendChild(b); o.appendChild(li);
    });
    [['libre', 'Atelier libre', X.picto.chevalet, function () { son.tap(); ouvrirLibre(null); }], ['gal', 'Ma galerie', X.picto.galerie, function () { son.tap(); galerie(); }]].forEach(function (x, k) {
      var li = el('li'), b = el('button', 'fiche extra ' + x[0], '<span class="ico">' + x[2] + '</span><b>' + x[1] + '</b>' + (x[0] === 'gal' && memo.galerie.length ? '<span class="num">' + memo.galerie.length + '</span>' : ''));
      b.style.setProperty('--r', (k ? 1.4 : -1.4) + 'deg'); b.style.setProperty('--i', 8 + k);
      b.setAttribute('aria-label', x[1] + (x[0] === 'gal' ? ' : ' + memo.galerie.length + ' tableau' + (memo.galerie.length > 1 ? 'x' : '') : ' : peindre ce que je veux'));
      b.addEventListener('click', x[3]); li.appendChild(b); o.appendChild(li);
    });
    etat.dit = 'Touche l’image qui bouge pour peindre. En bas, il y a l’atelier libre et ta galerie.'; if (etat.age === '4') parler(etat.dit);
  }

  // ---------- déroulé d'une mission ----------
  function consigne(t, parle) { t = t.replace(/ ([:;!?])/g, '\u00a0$1'); $('#consigne').textContent = t; etat.dit = t; if (parle) parler(t); }
  function humeur(h) { minaBulle.classList.remove('content', 'doute'); void minaBulle.offsetWidth; minaBulle.classList.add(h); }
  function ouvrir(i) { etat.i = i; etat.e = 0; etat.ratees = 0; etat.libre = null; etat.oeuvre = null; ecran('mission'); fil(i); etape(); }
  function ouvrirLibre(o) {
    etat.libre = { type: 'peindre', libre: true, decor: o ? o.d || '' : '', reprise: o, fonds: Object.keys(T.fonds), outils: ['pinceau', 'points', 'tache', 'traits', 'tampon', 'papier', 'gomme'], couleurs: Object.keys(T.couleurs).filter(function (c) { return c !== 'vertclair'; }), taille: 1, buts: [],
      dit: etat.age === '4' ? 'Ici, tu peins ce que tu veux ! Choisis un outil et une couleur.' : 'Atelier libre : tous les outils sont à toi. Quand ton tableau est fini, donne-lui un titre et accroche-le.', expose: 'Mon tableau' };
    ecran('mission'); fil(-1); etape();
  }
  function etape() {
    nettoyer();
    var def = etat.libre || liste()[etat.i].etapes[etat.e];
    etat.def = def; etat.tour++; etat.fautes = 0; etat.essai = null;
    $('#reussi').hidden = true; corps.classList.remove('gagne');
    zone.innerHTML = ''; zone.className = 't-' + def.type; zone.style.removeProperty('--L');
    consigne(def.dit, etat.age === '4');
    MODULES[def.type](def, zone, { ok: reussi, erreur: rate });
    ajuster();
  }
  // si tout ne tient pas dans la feuille (petit écran), on rétrécit le tableau jusqu'à ce que ça tienne
  function ajuster() {
    if (corps.dataset.ecran !== 'mission' || !zone.firstChild) return;
    var r = zone.getBoundingClientRect(), rem = parseFloat(getComputedStyle(document.documentElement).fontSize) || 8, W = r.width / rem, H = r.height / rem, k = 0;
    var debout = window.matchMedia && matchMedia('(max-aspect-ratio: 1/1)').matches, l = debout ? Math.min(W - 1, H * 0.56 / 0.75) : Math.min((H - 1.5) / 0.75, W - 48);
    var res = $('.reserve', zone); if (res) res.style.minHeight = '';
    l = Math.max(30, l); zone.style.setProperty('--L', l + 'rem');
    while (k++ < 18 && (zone.scrollHeight > zone.clientHeight + 1 || zone.scrollWidth > zone.clientWidth + 1)) { l *= 0.955; zone.style.setProperty('--L', l + 'rem'); }
    // la réserve garde sa hauteur quand elle se vide : le tableau ne saute pas pendant qu'on y pose un morceau
    if (res) res.style.minHeight = res.offsetHeight + 'px';
  }
  // Après une erreur, les boutons se reposent un instant : le temps de regarder l'aide ; taper partout ne fait rien gagner.
  function rate(aide) {
    son.faux(); humeur('doute'); etat.fautes++; etat.ratees++;
    etat.pause = true; zone.classList.add('pause');
    apres(etat.age === '4' ? 1000 : 450, function () { etat.pause = false; zone.classList.remove('pause'); });
    if (aide) consigne(aide, etat.age === '4');
  }
  function reussi() {
    humeur('content');
    if (etat.libre) { nettoyer(); apres(300, atelier); return; }
    var q = liste()[etat.i];
    if (etat.e < q.etapes.length - 1) { confettis(24, 0.5, 0.45); etat.e++; apres(450, etape); return; }
    nettoyer();
    var f = faits(), neuf = !f[etat.i]; f[etat.i] = 1;
    if (neuf) { try { if (joueur()) JR.resultat(etat.ratees <= 3); } catch (e) { /* sans joueur */ } }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    garder();
    $('#chute').textContent = q.chute; consigne('Mission réussie !', false); etat.dit = q.chute;
    $('#reussi').hidden = false; corps.classList.add('gagne');
    son.ruban(); apres(380, function () { confettis(70, 0.5, 0.5); fil(etat.i); if (neuf) { var li = $('#fil').children[etat.i]; if (li) li.classList.add('pop'); } });
    if (etat.age === '4') etat.dit += ' Touche la flèche pour continuer.';
    apres(900, function () { parler(etat.dit); });
    $('#suite').setAttribute('aria-label', prochaine() < 0 ? 'Voir ma récompense' : 'Mission suivante');
    apres(700, function () { $('#suite').focus({ preventScroll: true }); });
  }
  function suivant() { var p = prochaine(); son.tap(); if (p < 0) fin(); else ouvrir(p); }

  // ---------- la fin d'une série ----------
  function fin() {
    ecran('fin'); fil(-1);
    var a = etat.age, j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2), m = $('#medailles'), i, lien = $('#paquet');
    $('#grade').textContent = { 4: 'Peintre de l’atelier', 7: 'Artiste de l’atelier', 9: 'As du dessin' }[a];
    $('#bravo').textContent = a === '4' ? 'Des points, des tampons, des collages, un papillon : tu sais peindre de mille façons !' : a === '9' ? 'Point de fuite, proportions, mise au carreau, ombres portées, valeurs : tu dessines comme on l’apprend dans les ateliers !' : 'Pointillisme, papiers découpés, abstraction, perspective, ombre et portrait : tu regardes les tableaux avec des yeux d’artiste !';
    m.innerHTML = ''; for (i = 0; i < liste().length; i++) { var md = el('i'); md.style.setProperty('--i', i); md.style.setProperty('--c', ['#e23d3d', '#f58a1f', '#ffd92e', '#3aa655', '#1aa0e0', '#2a4fb8', '#8a4fc7', '#f27aa8'][i % 8]); m.appendChild(md); }
    // un paquet de cartes par âge et par jour : rejouer la série le même jour n'en redonne pas
    etat.adresse = '';
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') etat.adresse = window.Paquet.donner(a === '4' ? '4' : '7', 'jeu-artistes-' + a + '-' + jour) || ''; } catch (e) { etat.adresse = ''; }
    lien.hidden = !etat.adresse; if (etat.adresse) lien.href = etat.adresse;
    $('#voirGalerie').hidden = !memo.galerie.length;
    son.fanfare(); confettis(120); apres(900, function () { confettis(90); });
    etat.dit = a === '4' ? 'Bravo ! Te voilà peintre de l’atelier !' + (etat.adresse ? ' Tu gagnes un paquet de cartes !' : '') : 'Bravo ! Te voilà artiste de l’atelier.';
    apres(1200, function () { parler(etat.dit); });
  }

  // ---------- outils communs aux étapes ----------
  function pointScene(sc, ev) { var r = sc.getBoundingClientRect(); return [(ev.clientX - r.left) / r.width * 400, (ev.clientY - r.top) / r.height * 300]; }
  // au clavier : un viseur que les flèches déplacent dans le tableau ; Entrée ou Espace « touche » à cet endroit
  function viseur(sc, nom, surTouche) {
    var v = el('i', 'viseur'), x = 200, y = 150;
    sc.tabIndex = 0; sc.setAttribute('role', 'application'); sc.setAttribute('aria-label', nom + ' Au clavier : les flèches déplacent le viseur, Entrée touche le tableau.');
    function poser() { v.style.left = x / 4 + '%'; v.style.top = y / 3 + '%'; }
    sc.addEventListener('keydown', function (ev) {
      var d = { ArrowLeft: [-10, 0], ArrowRight: [10, 0], ArrowUp: [0, -10], ArrowDown: [0, 10] }[ev.key];
      if (d) { x = Math.max(5, Math.min(395, x + d[0])); y = Math.max(5, Math.min(295, y + d[1])); poser(); ev.preventDefault(); }
      else if ((ev.key === 'Enter' || ev.key === ' ') && ev.target === sc) { surTouche(x, y); ev.preventDefault(); }
    });
    sc.appendChild(v); poser();
  }
  // un toucher bref dans le tableau (doigt, souris ou stylet), sans attendre le « clic » du navigateur
  function auToucher(sc, f) {
    var d = null;
    sc.addEventListener('pointerdown', function (ev) { d = ev.button || (ev.target.closest && ev.target.closest('.piece')) ? null : [ev.clientX, ev.clientY, ev.pointerId]; });
    sc.addEventListener('pointerup', function (ev) { if (d && d[2] === ev.pointerId && Math.hypot(ev.clientX - d[0], ev.clientY - d[1]) < 12) { var p = pointScene(sc, ev); f(p[0], p[1]); } d = null; });
    sc.addEventListener('pointercancel', function () { d = null; });
  }
  function marque(sc, x, y, cls) { var m = el('i', 'marque ' + cls); m.style.left = x / 4 + '%'; m.style.top = y / 3 + '%'; sc.appendChild(m); return m; }
  function cadreToile(o, cls) { var d = el('div', 'cadre ' + (cls || '')), cv = el('canvas'); cv.width = 800; cv.height = 600; T.rendre(cv, o); d.dataset.cadre = o.c || 'or'; d.appendChild(cv); return d; }

  var MODULES = {};

  // =====================================================================================
  //  peindre : la toile, la palette, les buts de la mission
  // =====================================================================================
  MODULES.peindre = function (def, z, api) {
    var deux = el('div', 'deux peinture'), sc = el('div', 'scene chevalet'), cote = el('div', 'cote palette'), buts = el('div', 'buts'), nGestes = 0;
    var o = def.reprise ? JSON.parse(JSON.stringify(def.reprise)) : (def.garde && etat.oeuvre) || { d: def.decor || '', o: [] };
    if (!o.f && def.fonds && !T.decors[o.d]) o.f = def.fonds[0];
    var toile = T.creer(sc, { oeuvre: o, miroir: def.miroir,
      surDebut: function (t) { audio(); if (t === 'points') son.goutte(nGestes++); else if (t === 'tampon') son.tampon(); else if (t === 'papier') son.papier(); else if (t === 'gomme') son.efface(); else son.pinceau(); },
      surChange: maj, surPlein: function () { consigne('Ta toile est bien remplie ! Accroche-la, ou efface un peu.', etat.age === '4'); } });
    etat.toile = toile; etat.oeuvre = o;
    if (def.guide) toile.guide(T.decors[o.d].guides[def.guide]);
    toile.outil = def.outils[0]; toile.couleur = def.couleurs[0]; toile.taille = def.taille == null ? 1 : def.taille;
    if (def.formes) toile.forme = def.formes[0];
    sc.appendChild(buts);

    // --- la palette
    var rOutils = el('div', 'rang outils'), rCoul = el('div', 'rang couleurs'), rCtx = el('div', 'rang contexte'), rAct = el('div', 'rang actions'), bFini, bRecule;
    var fondsEnHaut = def.fonds && def.outils.length + def.fonds.length <= 6;
    function fondsDans(r) { (def.fonds || []).forEach(function (f) { var b = bouton('fond', '', 'Papier de fond ' + f, function () { son.papier(); toile.fond(f); choisir(); }); b.dataset.f = f; b.style.background = T.fonds[f]; r.appendChild(b); }); }
    function choisir() {
      [].forEach.call(cote.querySelectorAll('.outil'), function (b) { b.setAttribute('aria-pressed', b.dataset.o === toile.outil); });
      [].forEach.call(rCoul.querySelectorAll('.pot'), function (b) { b.setAttribute('aria-pressed', b.dataset.c === toile.couleur && toile.outil !== 'gomme'); });
      [].forEach.call(cote.querySelectorAll('.fond'), function (b) { b.setAttribute('aria-pressed', b.dataset.f === (o.f || 'blanc')); });
      [].forEach.call(rAct.querySelectorAll('.taille'), function (b) { b.setAttribute('aria-pressed', +b.dataset.t === toile.taille); });
      rCtx.innerHTML = '';
      var t = toile.outil, formes = t === 'tampon' ? (def.formes || Object.keys(X.formes)) : t === 'papier' ? Object.keys(X.papiers) : null;
      if (formes) formes.forEach(function (g) {
        var f = (t === 'tampon' ? X.formes : X.papiers)[g], b = bouton('forme', X.icone(f.d, coul(toile.couleur)), (t === 'tampon' ? 'Tampon ' : 'Papier ') + f.n, function () { son.tap(); if (t === 'tampon') toile.forme = g; else toile.papier = g; choisir(); });
        b.setAttribute('aria-pressed', g === (t === 'tampon' ? toile.forme : toile.papier)); rCtx.appendChild(b);
      }); else if (def.fonds && !fondsEnHaut) fondsDans(rCtx);
      rCtx.classList.toggle('vide', !rCtx.children.length);
      cote.style.setProperty('--encre', coul(toile.couleur));
    }
    function bOutil(t) { var b = bouton('outil', X.picto[t], T.outils[t], function () { son.tap(); toile.outil = t; choisir(); }); b.dataset.o = t; return b; }
    def.outils.forEach(function (t) { if (t !== 'gomme') rOutils.appendChild(bOutil(t)); });
    if (fondsEnHaut) fondsDans(rOutils);
    def.couleurs.forEach(function (c) { var b = bouton('pot', '', T.couleurs[c][1], function () { son.tap(); toile.couleur = c; if (toile.outil === 'gomme') toile.outil = def.outils[0]; choisir(); }); b.dataset.c = c; b.style.setProperty('--c', coul(c)); rCoul.appendChild(b); });
    if (def.outils.indexOf('gomme') >= 0) rCoul.appendChild(bOutil('gomme'));   // la gomme est rangée avec les couleurs
    [0, 1, 2].forEach(function (t) { var b = bouton('taille', '<i></i>', ['Petite taille', 'Taille moyenne', 'Grande taille'][t], function () { son.tap(); toile.taille = t; choisir(); }); b.dataset.t = t; rAct.appendChild(b); });
    rAct.appendChild(bouton('annuler', X.picto.annuler, 'Annuler le dernier geste', function () { if (toile.annuler()) son.efface(); }));
    var bEff = bouton('effacer', X.picto.effacer, 'Tout effacer', function () {
      if (!o.o.length) return;
      if (!bEff.classList.contains('attend')) { bEff.classList.add('attend'); bEff.setAttribute('aria-label', 'Toucher encore pour tout effacer'); parlerSi4('Touche encore pour tout effacer.'); apres(2500, function () { bEff.classList.remove('attend'); bEff.setAttribute('aria-label', 'Tout effacer'); }); return; }
      bEff.classList.remove('attend'); bEff.setAttribute('aria-label', 'Tout effacer'); toile.vider(); son.efface();
    });
    rAct.appendChild(bEff);
    if (def.recule) {
      bRecule = bouton('recule', X.picto.recule, 'Reculer pour voir le tableau de loin', function () {
        var loin = !sc.classList.contains('loin'); sc.classList.toggle('loin', loin); bRecule.setAttribute('aria-pressed', loin); son.tap();
        if (loin) apres(3200, function () { sc.classList.remove('loin'); bRecule.setAttribute('aria-pressed', 'false'); });
      });
      bRecule.setAttribute('aria-pressed', 'false'); rAct.appendChild(bRecule);
    }
    bFini = bouton('fini', X.picto.fini, 'J’ai fini', function () {
      if (etat.pause) return;
      if (!pret()) { api.erreur(def.aide || 'Peins encore un peu !'); return; }
      son.bon(); etat.oeuvre = o;
      if (def.expose) exposer(def, o, z, api); else api.ok();
    });
    rAct.appendChild(bFini);

    // --- les buts
    function avance(b) {
      var r = T.compter(o, b);
      if (b.couleurs) return Math.min.apply(null, b.couleurs.map(function (c) { return Math.min(1, (r.coul[c] || 0) / b.n); }));
      if (b.varie) return Math.min(1, Object.keys(r.coul).length / b.varie);
      return Math.min(1, r.n / b.n);
    }
    function pret() { return def.libre ? o.o.length > 0 : def.buts.every(function (b) { return avance(b) >= 1; }); }
    def.buts.forEach(function (b) { buts.appendChild(el('div', 'but', (b.picto ? X.picto[b.picto] : '') + (b.nom ? '<span>' + b.nom + '</span>' : '') + '<i><u></u></i>')); });
    var annonce = false;
    function maj() {
      def.buts.forEach(function (b, k) { var a = avance(b), d = buts.children[k]; $('u', d).style.width = a * 100 + '%'; if (a >= 1 && !d.classList.contains('ok')) { d.classList.add('ok'); son.bon(); } else if (a < 1) d.classList.remove('ok'); });
      var p = pret(); if (p && !bFini.classList.contains('pret') && !def.libre) {
        humeur('content');
        // à 4 ans, on dit à voix haute comment terminer
        if (etat.age === '4' && !annonce) { annonce = true; consigne('Bravo ! Tu peux peindre encore. Quand tu as fini, touche le bouton vert.', true); }
      }
      bFini.classList.toggle('pret', p);
    }
    cote.appendChild(rOutils); cote.appendChild(rCoul); cote.appendChild(rCtx); cote.appendChild(rAct);
    deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux);
    choisir(); maj();
    etat.fin.push(function () { etat.toile = null; });
  };

  // l'œuvre terminée : un cadre, un titre (7 ans), et on l'accroche dans la galerie
  var IDEES = ['Le jardin secret', 'Tempête de couleurs', 'Rêve de souris', 'La fête', 'Un matin tout bleu', 'Le monde à l’envers', 'Danse des formes', 'Soleil dans la poche'];
  function enLangue(t) { return window.Langues ? Langues.t(t) : t; }      // un champ de saisie n'est pas traduit tout seul
  function exposer(def, o, z, api) {
    nettoyer(); z.innerHTML = ''; z.className = 't-expo';
    var expo = el('div', 'deux expo'), cadre = cadreToile(o, 'grand'), cote = el('div', 'cote'), champ = null, idee = null, cadres = el('div', 'rang cadres'), note = el('p', 'note'), fin2 = el('div', 'rang fin2');
    o.c = o.c || 'or'; note.setAttribute('role', 'status');
    consigne(etat.age === '4' ? 'Ton tableau est fini ! Choisis un cadre, puis accroche-le dans ta galerie.' : 'Ton tableau est fini ! Donne-lui un titre, choisis un cadre, puis accroche-le dans ta galerie.', etat.age === '4');
    if (etat.age !== '4') {
      var lab = el('label', 'titreT', '<span>Le titre de ton tableau</span>'); idee = bouton('idee', 'Une idée ?', 'Proposer un titre', function () { son.tap(); champ.value = enLangue(IDEES[Math.floor(Math.random() * IDEES.length)]); });
      champ = el('input'); champ.type = 'text'; champ.maxLength = 30; champ.value = o.t || enLangue(def.expose); champ.autocomplete = 'off'; champ.spellcheck = false; champ.enterKeyHint = 'done';
      champ.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') champ.blur(); });
      lab.appendChild(champ); cote.appendChild(lab);
    } else cote.appendChild(el('p', 'titreP', o.t || def.expose));
    [['or', 'Cadre doré'], ['bois', 'Cadre en bois'], ['bleu', 'Cadre bleu'], ['rouge', 'Cadre rouge']].forEach(function (c) {
      var b = bouton('choixCadre', '', c[1], function () { son.tap(); o.c = c[0]; cadre.dataset.cadre = c[0]; [].forEach.call(cadres.querySelectorAll('.choixCadre'), function (x) { x.setAttribute('aria-pressed', x === b); }); });
      b.dataset.cadre = c[0]; b.setAttribute('aria-pressed', c[0] === o.c); cadres.appendChild(b);
    });
    if (etat.age !== '4') cadres.appendChild(idee);
    cote.appendChild(cadres);
    var accrocher = bouton('gros vert', X.picto.cadre + '<span>Accrocher dans ma galerie</span>', null, function () {
      var t = (champ ? champ.value : o.t || def.expose).replace(/\s+/g, ' ').trim().slice(0, 30) || def.expose, garde = JSON.parse(JSON.stringify(o)), ancien = -1;
      garde.t = t; garde.a = etat.age; garde.id = o.id || Date.now().toString(36) + Math.floor(Math.random() * 1e4);
      memo.galerie.forEach(function (x, k) { if (x.id === garde.id) ancien = k; });
      if (ancien < 0 && memo.galerie.length >= MAX_GALERIE) { note.textContent = 'Ta galerie est pleine (' + MAX_GALERIE + ' tableaux). Décroche un tableau pour accrocher celui-ci.'; parlerSi4(note.textContent); return; }
      var avant = memo.galerie.slice();
      if (ancien >= 0) memo.galerie.splice(ancien, 1);
      memo.galerie.unshift(garde);
      if (!garder()) { memo.galerie = avant; note.textContent = 'Impossible de garder ce tableau : la mémoire de l’appareil est fermée ou pleine.'; apres(2200, api.ok); return; }
      son.cadre(); confettis(40, 0.3, 0.5); cadre.classList.add('accroche'); accrocher.disabled = sans.disabled = true;
      note.textContent = 'Accroché ! Tu le retrouveras dans « Ma galerie ».'; apres(1500, api.ok);
    });
    var sans = bouton('gros clair', etat.libre ? 'Continuer à peindre' : 'Ne pas l’accrocher', null, function () { son.tap(); if (etat.libre) { etat.libre.reprise = o; etape(); } else api.ok(); });
    fin2.appendChild(accrocher); fin2.appendChild(sans); cote.appendChild(fin2); cote.appendChild(note);
    expo.appendChild(cadre); expo.appendChild(cote); z.appendChild(expo); ajuster();
  }
  function parlerSi4(t) { if (etat.age === '4') parler(t); }

  // =====================================================================================
  //  trier : chaud ou froid (4 ans), portrait, paysage ou nature morte (7 ans)
  // =====================================================================================
  MODULES.tri = function (def, z, api) {
    var boite = el('div', 'tri n' + def.bacs.length), bacs = el('div', 'bacs'), milieu = el('div', 'objet'), reste = el('div', 'reste'), k = 0, fautes = 0, occupe = false, bB = {};
    function dessin(ob) { return ob.tache ? tache(ob.tache) : X.tableaux[ob.tableau].svg; }
    function bacDe(ob) { return ob.bac || X.tableaux[ob.tableau].genre; }
    function nomDe(ob) { return ob.tache ? 'la couleur ' + T.couleurs[ob.tache][1] : X.tableaux[ob.tableau].n; }
    function montrer() {
      var ob = def.objets[k]; fautes = 0; occupe = false;
      milieu.innerHTML = dessin(ob); milieu.className = 'objet arrive'; milieu.setAttribute('role', 'img'); milieu.setAttribute('aria-label', 'À ranger : ' + nomDe(ob));
      Object.keys(bB).forEach(function (id) { bB[id].classList.remove('halo'); });
      [].forEach.call(reste.children, function (p, j) { p.className = j < k ? 'f' : j === k ? 'ici' : ''; });
      if (ob.tache && etat.age === '4' && k) parler('Et le ' + T.couleurs[ob.tache][1] + ' ?');
    }
    def.bacs.forEach(function (b) {
      var bt = bouton('bac', '<span class="pic">' + X.picto[b.picto] + '</span><b>' + b.n + '</b><span class="tas"></span>', 'Ranger dans : ' + b.n, function () {
        if (occupe || etat.pause) return; var ob = def.objets[k];
        if (bacDe(ob) === b.id) {
          occupe = true; son.bon(); milieu.classList.add('part'); bt.classList.add('gagne');
          apres(380, function () { $('.tas', bt).appendChild(el('i', '', dessin(ob))); bt.classList.remove('gagne'); k++; if (k === def.objets.length) { milieu.innerHTML = ''; [].forEach.call(reste.children, function (p) { p.className = 'f'; }); apres(700, api.ok); } else montrer(); });
        } else { fautes++; bt.classList.add('non'); api.erreur(def.aides[bacDe(ob)]); apres(450, function () { bt.classList.remove('non'); if (fautes >= 2) bB[bacDe(ob)].classList.add('halo'); }); }
      });
      bB[b.id] = bt; bacs.appendChild(bt);
    });
    def.objets.forEach(function () { reste.appendChild(el('i')); });
    boite.appendChild(milieu); boite.appendChild(bacs); boite.appendChild(reste); z.appendChild(boite); montrer();
  };

  // =====================================================================================
  //  toucher : retrouver un détail (4 ans), montrer l'horizon ou un plan (7 ans)
  // =====================================================================================
  MODULES.toucher = function (def, z, api) {
    var S = X.scenes[def.scene], deux = el('div', 'deux'), sc = el('div', 'scene tableau'), cote = el('div', 'cote'), fini = false, fautes = 0, cible, indice = null;
    sc.innerHTML = X.svg(S.svg + '<g class="marques"></g>', null, 'fondS');
    if (def.zone) {
      cible = S.zones[def.zone];
      cote.appendChild(el('div', 'etiquette', '<small>Touche</small><b>' + cible.n + '</b>'));
    } else {
      cible = S.details[def.detail]; var r = cible.r;
      var l = el('div', 'loupe', X.svg(S.svg, (cible.x - r) + ' ' + (cible.y - r) + ' ' + 2 * r + ' ' + 2 * r) + '<span class="manche"></span>');
      l.setAttribute('role', 'img'); l.setAttribute('aria-label', 'Dans la loupe : ' + cible.n); cote.appendChild(l);
    }
    function dedans(x, y) { return def.zone ? y >= cible.y0 && y <= cible.y1 : Math.hypot(x - cible.x, y - cible.y) <= cible.r + 12; }
    function trace() { return def.zone ? cible.marque : '<circle cx="' + cible.x + '" cy="' + cible.y + '" r="' + (cible.r + 6) + '" fill="none" stroke="#fff" stroke-width="5"/><circle cx="' + cible.x + '" cy="' + cible.y + '" r="' + (cible.r + 6) + '" fill="none" stroke="#e23d3d" stroke-width="2.5" stroke-dasharray="8 6"/>'; }
    function toucher(x, y) {
      if (fini || etat.pause) return;
      if (dedans(x, y)) {
        fini = true; son.bon(); $('.marques', sc).innerHTML = trace(); $('.marques', sc).classList.add('trouve'); sc.classList.add('trouve'); confettis(18, 0.4, 0.5);
        if (!def.zone) parlerSi4('Oui ! C’est ' + cible.n + '.');
        apres(1500, api.ok);
      } else {
        fautes++; var m = marque(sc, x, y, 'croix'); apres(900, function () { m.remove(); }); api.erreur(def.aide);
        if (fautes >= 2 && !indice) { indice = true; $('.marques', sc).innerHTML = trace(); $('.marques', sc).classList.add('indice'); }
      }
    }
    auToucher(sc, toucher);
    viseur(sc, 'Le tableau « ' + S.nom + ' ».', toucher);
    deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux);
  };

  // =====================================================================================
  //  nuances : du plus clair au plus foncé (4 ans)
  // =====================================================================================
  MODULES.nuances = function (def, z, api) {
    var boite = el('div', 'nuancier ' + def.mode), etagere = el('div', 'etagere'), rang = el('div', 'pots'), attendu = def.mode === 'fonce' ? def.n - 1 : 0, fautes = 0, fini = false, B = [];
    function teinte(k) { return 'hsl(' + def.teinte + ' ' + (def.teinte === 30 ? 90 : 72) + '% ' + (84 - k * (54 / (def.n - 1))) + '%)'; }
    if (def.mode === 'ordre') { for (var j = 0; j < def.n; j++) etagere.appendChild(el('span', 'place')); boite.appendChild(etagere); etagere.setAttribute('role', 'img'); etagere.setAttribute('aria-label', 'L’étagère, du plus clair au plus foncé'); }
    def.ordre.forEach(function (k, pos) {
      var b = bouton('potN', pot(teinte(k)), 'Pot de ' + def.nom + ' numéro ' + (pos + 1), function () {
        if (fini || etat.pause || b.classList.contains('range')) return;
        if (k === attendu) {
          son.note(def.mode === 'ordre' ? 7 - k * 2 : 5); fautes = 0; B.forEach(function (x) { x.classList.remove('halo'); });
          if (def.mode === 'ordre') { b.classList.add('range'); b.disabled = true; etagere.children[k].appendChild(b); attendu++; if (attendu < def.n) return; }
          else { b.classList.add('trouve'); B.forEach(function (x) { if (x !== b) x.classList.add('eteint'); }); }
          fini = true; son.bon(); apres(1300, api.ok);
        } else { fautes++; b.classList.add('non'); api.erreur(def.aide); apres(450, function () { b.classList.remove('non'); if (fautes >= 2) B[def.ordre.indexOf(attendu)].classList.add('halo'); }); }
      });
      b.style.setProperty('--i', pos); B.push(b); rang.appendChild(b);
    });
    boite.appendChild(rang); z.appendChild(boite);
  };

  // =====================================================================================
  //  symétrie : colorier l'aile blanche comme l'autre (4 ans)
  // =====================================================================================
  MODULES.symetrie = function (def, z, api) {
    var deux = el('div', 'deux'), sc = el('div', 'scene papillonS'), cote = el('div', 'cote'), pots = el('div', 'rang potsS'), choisi = null, fait = 0, fautes = 0, fini = false, P = X.papillon, h = '<rect width="400" height="300" fill="#dff1e2"/>' + P.axe;
    P.zones.forEach(function (zn, k) { h += '<path class="zG" data-k="' + k + '" d="' + zn.d + '" fill="' + coul(def.motif[k]) + '" stroke="#2b2540" stroke-width="2.5"/>'; });
    h += '<g transform="translate(400 0) scale(-1 1)">'; P.zones.forEach(function (zn, k) { h += '<path class="zD" data-k="' + k + '" tabindex="0" role="button" aria-label="Aile blanche : ' + zn.n + '" d="' + zn.d + '" fill="#fff" stroke="#2b2540" stroke-width="2.5"/>'; }); h += '</g>' + P.corps;
    sc.innerHTML = X.svg(h, null, 'fondS');
    function colorier(p) {
      var k = +p.dataset.k;
      if (fini || etat.pause || p.classList.contains('ok')) return;
      if (!choisi) { [].forEach.call(pots.children, function (b) { b.classList.remove('saute'); void b.offsetWidth; b.classList.add('saute'); }); consigne('Choisis d’abord un pot de peinture.', etat.age === '4'); return; }
      if (choisi === def.motif[k]) {
        p.setAttribute('fill', coul(choisi)); p.classList.add('ok'); p.removeAttribute('tabindex'); son.note(fait * 2 + 1); fait++; fautes = 0;
        [].forEach.call(sc.querySelectorAll('.zG'), function (g) { g.classList.remove('vise'); });
        if (fait === P.zones.length) { fini = true; son.bon(); sc.classList.add('vole'); apres(1700, api.ok); }
      } else { fautes++; p.classList.add('non'); api.erreur(def.aide); sc.querySelector('.zG[data-k="' + k + '"]').classList.add('vise'); apres(450, function () { p.classList.remove('non'); }); }
    }
    [].forEach.call(sc.querySelectorAll('.zD'), function (p) {
      p.addEventListener('click', function () { colorier(p); });
      p.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); colorier(p); } });
    });
    def.pots.forEach(function (c) {
      var b = bouton('potN', pot(coul(c)), 'Pot de ' + T.couleurs[c][1], function () { son.tap(); choisi = c; [].forEach.call(pots.children, function (x) { x.setAttribute('aria-pressed', x === b); }); });
      b.setAttribute('aria-pressed', 'false'); pots.appendChild(b);
    });
    cote.appendChild(pots); deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux);
  };

  // =====================================================================================
  //  frise : continuer le motif au tampon (4 ans)
  // =====================================================================================
  MODULES.frise = function (def, z, api) {
    var boite = el('div', 'friseJ'), ruban = el('div', 'rubanF'), plateau = el('div', 'plateau'), pos = def.ligne.length - def.trous, fautes = 0, fini = false, B = {};
    def.ligne.forEach(function (k, i) {
      var c = el('span', 'caseF' + (i >= pos ? ' trou' : ''), i >= pos ? '<i>?</i>' : tamponSvg(k)); c.style.setProperty('--i', i);
      if (i < pos) son.note(k, 0.15 + i * 0.11);
      ruban.appendChild(c);
    });
    ruban.setAttribute('role', 'img'); ruban.setAttribute('aria-label', 'La frise : ' + def.ligne.map(function (k, i) { return i >= def.ligne.length - def.trous ? 'point d’interrogation' : X.formes[D.tampons[k][0]].n; }).join(', '));
    function viser() { [].forEach.call(ruban.children, function (c, i) { c.classList.toggle('ici', i === pos && !fini); }); }
    def.choix.forEach(function (k) {
      var b = bouton('tamponB', '<span class="manche"></span>' + tamponSvg(k), 'Tampon ' + X.formes[D.tampons[k][0]].n, function () {
        if (fini || etat.pause) return;
        if (k === def.ligne[pos]) {
          var c = ruban.children[pos]; c.innerHTML = tamponSvg(k); c.classList.remove('trou'); c.classList.add('pose'); son.tampon(); son.note(k, 0.05); pos++; fautes = 0;
          Object.keys(B).forEach(function (x) { B[x].classList.remove('halo', 'eteint'); B[x].disabled = false; });
          if (pos === def.ligne.length) { fini = true; apres(400, function () { son.bon(); [].forEach.call(ruban.children, function (c, i) { apres(i * 110, function () { c.classList.add('saut'); }); }); }); apres(1700, api.ok); }
          viser();
        } else {
          fautes++; b.classList.add('non'); api.erreur(def.aide); ruban.classList.add('motif');
          apres(450, function () { b.classList.remove('non'); b.classList.add('eteint'); b.disabled = true; if (fautes >= 2) B[def.ligne[pos]].classList.add('halo'); });
        }
      });
      B[k] = b; plateau.appendChild(b);
    });
    boite.appendChild(ruban); boite.appendChild(plateau); z.appendChild(boite); viser();
  };

  // =====================================================================================
  //  poser : des morceaux à faire glisser dans un tableau
  //  (pâte à modeler à 4 ans ; perspective, visage et nature morte à 7 ans)
  // =====================================================================================
  var AIDE_VISAGE = {
    oeil: 'Les yeux sont à la moitié de la tête : ni plus haut, ni plus bas.', nez: 'Le bas du nez est à mi-chemin entre les yeux et le menton.',
    bouche: 'La bouche est juste sous le nez, entre le nez et le menton.', oreille: 'Les oreilles sont sur les côtés, entre la ligne des yeux et le bas du nez.', cheveux: 'Les cheveux couvrent le haut du crâne, au-dessus du front.'
  };
  function configPoser(def) {
    var c = { pieces: [], slots: [], ancre: 'c', rayon: 46 }, M, i;
    function boite(l, h, d, vb) { return '<svg viewBox="' + vb + '" aria-hidden="true">' + d + '</svg>'; }
    if (def.modele) {
      M = X.modeles[def.modele]; c.fond = X.table; c.mode = 'fantome'; c.nom = 'La table de modelage : ' + M.n + '.';
      M.morceaux.forEach(function (m, k) {
        var vb = (-m.l / 2 - 3) + ' ' + (-m.h / 2 - 3) + ' ' + (m.l + 6) + ' ' + (m.h + 6);
        c.slots.push({ genre: m.genre, x: m.x, y: m.y, rot: m.r, z: k, fant: '<g transform="translate(' + m.x + ' ' + m.y + ') rotate(' + m.r + ')">' + X.morceau(m, 'fantome') + '</g>' });
        c.pieces.push({ genre: m.genre, n: m.n, l: m.l + 6, h: m.h + 6, rot: m.r, html: boite(0, 0, X.morceau(m), vb) });
      });
      c.fin = function (sc) { $('.fondS .dessus', sc).innerHTML = X.visage(M.visage); sc.classList.add('vivant'); parlerSi4('Voilà ' + M.n + ' !'); };
    } else if (def.perspective) {
      var cote = def.cote || 1, tailles = def.perspective === 'arbre' ? [[108, 130], [52, 62], [23, 28]] : [[96, 86], [46, 41], [22, 20]], pos = [[346, 270], [274, 184], [231, 134]], noms = ['le grand', 'le moyen', 'le petit'];
      c.fond = X.chemin; c.mode = 'croix'; c.ancre = 'b'; c.rayon = 40; c.nom = 'Le chemin qui s’en va vers l’horizon.';
      for (i = 0; i < 3; i++) {
        var x = cote > 0 ? pos[i][0] : 400 - pos[i][0];
        c.slots.push({ genre: 't' + i, x: x, y: pos[i][1], z: 3 - i, fant: '<g transform="translate(' + x + ' ' + pos[i][1] + ')"><ellipse rx="15" ry="6" fill="rgba(0,0,0,.18)"/><path d="M-7-5l14 10M7-5-7 5" stroke="#fff" stroke-width="3.5" stroke-linecap="round"/></g>' });
        c.pieces.push({ genre: 't' + i, n: noms[i] + (def.perspective === 'arbre' ? ' arbre' : ' mouton'), l: tailles[i][0], h: tailles[i][1], html: def.perspective === 'arbre' ? X.arbre() : X.mouton });
      }
    } else if (def.visage) {
      var V = X.visageP, places = [['oeil', 166, 150], ['oeil', 234, 150], ['nez', 200, 182], ['bouche', 200, 224], ['oreille', 118, 176], ['oreille', 282, 176, 1], ['cheveux', 200, 82]];
      c.fond = X.tete + X.reperes; c.mode = def.visage === 'guide' ? 'fantome' : 'libre'; c.rayon = 36; c.nom = 'Une tête sans visage.';
      places.forEach(function (p, k) {
        var v = V[p[0]];
        c.slots.push({ genre: p[0], x: p[1], y: p[2], z: p[0] === 'cheveux' ? 9 : k, miroir: !!p[3], tol: p[0] === 'cheveux' ? 34 : 19,
          fant: c.mode === 'fantome' ? '<rect x="' + (p[1] - v.l / 2) + '" y="' + (p[2] - v.h / 2) + '" width="' + v.l + '" height="' + v.h + '" rx="' + Math.min(v.l, v.h) / 2.2 + '" fill="rgba(255,255,255,.4)" stroke="#fff" stroke-width="2.5" stroke-dasharray="6 5"/>' : '' });
        c.pieces.push({ genre: p[0], n: v.n, l: v.l, h: v.h, html: v.svg });
      });
      c.fin = function (sc) { sc.classList.add('avecReperes', 'vivant'); };
    } else {
      c.fond = X.tableNM; c.mode = 'table'; c.ancre = 'b'; c.nom = 'La table de la nature morte.';
      Object.keys(X.objets).forEach(function (k) { var ob = X.objets[k]; c.pieces.push({ genre: k, n: ob.n, l: ob.l, h: ob.h, html: ob.svg }); });
    }
    return c;
  }
  MODULES.poser = function (def, z, api) {
    var C = configPoser(def), deux = el('div', 'deux'), sc = el('div', 'scene poserS mode-' + C.mode), cote = el('div', 'cote reserve'), choisi = null, prise = null, fini = false, fautesG = {}, bFini = null, glisse = false;
    sc.innerHTML = X.svg(C.fond + '<g class="fants">' + C.slots.map(function (s, k) { return '<g class="fant" data-k="' + k + '">' + s.fant + '</g>'; }).join('') + '</g><g class="dessus"></g>', null, 'fondS');
    function ranger(p) { var b = p.b; b.classList.remove('vol', 'posee', 'choisi', 'miroir'); b.style.left = b.style.top = b.style.zIndex = ''; b.style.setProperty('--r', (p.rot || 0) + 'deg'); if (p.slot) { p.slot.pris = null; p.slot = null; } p.x = null; cote.insertBefore(b, bFini); if (choisi === p) choisi = null; }
    function mettre(p, x, y, slot) {
      var b = p.b; b.classList.remove('vol', 'choisi'); b.classList.add('posee'); b.style.left = x / 4 + '%'; b.style.top = y / 3 + '%'; b.style.zIndex = slot ? 10 + slot.z : Math.round(y);
      if (slot) { b.style.setProperty('--r', (slot.rot || 0) + 'deg'); b.classList.toggle('miroir', !!slot.miroir); slot.pris = p; p.slot = slot; p.fixe = true; b.disabled = true; var f = sc.querySelector('.fant[data-k="' + C.slots.indexOf(slot) + '"]'); if (f) f.classList.add('pris'); }
      p.x = x; p.y = y; sc.appendChild(b); if (choisi === p) choisi = null; son.pose();
    }
    function faute(p, aide) {
      var g = p.genre; fautesG[g] = (fautesG[g] || 0) + 1; p.b.classList.add('non'); apres(450, function () { p.b.classList.remove('non'); });
      ranger(p); api.erreur(aide || def.aide);
      if (fautesG[g] >= 2) {
        if (C.mode === 'libre') sc.classList.add('avecReperes');
        else C.slots.forEach(function (s, k) { if (s.genre === g && !s.pris) sc.querySelector('.fant[data-k="' + k + '"]').classList.add('indice'); });
      }
    }
    function chevauche() {
      var P = C.pieces.filter(function (p) { return p.x != null; }), i, j, a, b;
      for (i = 0; i < P.length; i++) for (j = i + 1; j < P.length; j++) {
        a = P[i]; b = P[j];
        if (Math.abs(a.x - b.x) < (a.l + b.l) / 2 * 0.8 && Math.min(a.y, b.y) - Math.max(a.y - a.h, b.y - b.h) > 8 && Math.abs(a.y - b.y) >= 3) return true;
      }
      return false;
    }
    function controle() {
      if (C.mode === 'table') {
        var tous = C.pieces.every(function (p) { return p.x != null; }), ok = tous && chevauche();
        bFini.classList.toggle('pret', ok); bFini.hidden = !tous;
        if (tous && !ok) consigne('Presque ! Fais passer un objet devant un autre : pose-le un peu plus bas, pour qu’il le cache en partie.', false);
        if (ok) consigne('Belle composition ! Tu peux encore déplacer les objets, puis valide.', false);
        return;
      }
      if (C.slots.every(function (s) { return s.pris; })) { fini = true; son.bon(); if (C.fin) C.fin(sc); confettis(20, 0.4, 0.5); apres(1600, api.ok); }
    }
    function lacher(p, x, y) {
      if (fini || etat.pause) { ranger(p); return; }
      var dedans = x >= 0 && x <= 400 && y >= 0 && y <= 300;
      if (C.mode === 'table') {
        if (x >= 30 && x <= 370 && y >= 202 && y <= 280) mettre(p, x, Math.min(y, 274)); else { ranger(p); if (dedans) consigne('Les objets se posent sur la table, pas en l’air !', false); }
        controle(); return;
      }
      var libres = C.slots.filter(function (s) { return !s.pris; }).map(function (s) { return { s: s, d: Math.hypot(x - s.x, y - s.y) }; }).sort(function (a, b) { return a.d - b.d; });
      if (C.mode === 'libre') {
        var miens = libres.filter(function (q) { return q.s.genre === p.genre && q.d <= q.s.tol; });
        if (miens.length) { mettre(p, miens[0].s.x, miens[0].s.y, miens[0].s); controle(); } else if (dedans) faute(p, AIDE_VISAGE[p.genre]); else ranger(p);
        return;
      }
      var pres = libres.filter(function (q) { return q.d <= C.rayon; }), bons = pres.filter(function (q) { return q.s.genre === p.genre; });
      if (bons.length) { mettre(p, bons[0].s.x, bons[0].s.y, bons[0].s); controle(); } else if (pres.length) faute(p); else ranger(p);
    }
    // l'ordre de la réserve n'est pas celui des emplacements
    C.pieces.map(function (p, k) { return [p, (k * 5 + 2) % C.pieces.length]; }).sort(function (a, b) { return a[1] - b[1]; }).forEach(function (q) {
      var p = q[0], b = bouton('piece' + (C.ancre === 'b' ? ' bas' : ''), '<i>' + p.html + '</i>', 'Prendre ' + p.n);
      p.b = b; b.style.setProperty('--l', p.l); b.style.setProperty('--h', p.h); b.style.setProperty('--r', (p.rot || 0) + 'deg');
      b.addEventListener('pointerdown', function (ev) {
        if (fini || p.fixe || ev.button || prise) return;
        prise = { p: p, x0: ev.clientX, y0: ev.clientY, bouge: false, id: ev.pointerId }; try { b.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ }
      });
      b.addEventListener('pointermove', function (ev) {
        if (!prise || prise.p !== p || ev.pointerId !== prise.id) return;
        if (!prise.bouge) { if (Math.hypot(ev.clientX - prise.x0, ev.clientY - prise.y0) < 8) return; prise.bouge = true; b.classList.remove('posee'); b.classList.add('vol'); b.style.zIndex = ''; son.prend(); if (C.mode === 'table') p.x = null; }
        b.style.left = ev.clientX + 'px'; b.style.top = ev.clientY + 'px';
      });
      function fin(ev) {
        if (!prise || prise.p !== p || ev.pointerId !== prise.id) return; var pr = prise; prise = null;
        if (!pr.bouge) return;
        glisse = true; setTimeout(function () { glisse = false; }, 60);
        var pt = pointScene(sc, ev); if (ev.type === 'pointercancel') { ranger(p); return; }
        lacher(p, pt[0], pt[1] + (C.ancre === 'b' ? p.h / 2 : 0));
      }
      b.addEventListener('pointerup', fin); b.addEventListener('pointercancel', fin);
      b.addEventListener('click', function (ev) {
        ev.stopPropagation(); if (glisse || fini || p.fixe) return;
        // un objet est déjà choisi et l'on touche un objet posé : on pose le premier ici, devant ou derrière
        if (choisi && choisi !== p && p.x != null) { var q = pointScene(sc, ev); toucher(q[0], q[1]); return; }
        son.prend(); choisi = choisi === p ? null : p; C.pieces.forEach(function (x) { x.b.classList.toggle('choisi', x === choisi); });
      });
      cote.appendChild(b);
    });
    function toucher(x, y) { if (choisi && !glisse) { var p = choisi; if (C.mode === 'table') p.x = null; lacher(p, x, y); } }
    auToucher(sc, toucher);
    viseur(sc, C.nom, toucher);
    if (C.mode === 'table') { bFini = bouton('gros vert', 'C’est composé !', null, function () { if (!bFini.classList.contains('pret')) { api.erreur(def.aide); return; } fini = true; son.bon(); sc.classList.add('trouve'); apres(900, api.ok); }); bFini.hidden = true; cote.appendChild(bFini); }
    deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux);
    etat.essai = { pieces: C.pieces, slots: C.slots, mode: C.mode, ancre: C.ancre };
  };

  // =====================================================================================
  //  ombre et lumière sur une boule (7 ans)
  // =====================================================================================
  MODULES.lumiere = function (def, z, api) {
    var deux = el('div', 'deux'), sc = el('div', 'scene lumiereS'), cote = el('div', 'cote'), fini = false, fautes = 0, DIRS = [[-1, -0.6], [0, -1], [1, -0.6]], NOMS = ['éclairée par la gauche', 'éclairée par le haut', 'éclairée par la droite'];
    function lampeXY(d) { return [200 + d[0] * 150, d[0] ? 56 : 34]; }
    function fond(dedans, lampe) { return X.svg(X.fondLumiere + '<g class="objet">' + dedans + '</g>' + (lampe ? '<g class="lampe" transform="translate(' + lampe[0] + ' ' + lampe[1] + ')">' + X.lampe + '</g>' : '') + '<g class="dessus"></g>', null, 'fondS'); }
    if (def.mode === 'explorer') {
      var lx = 200, ly = 40, vuG = false, vuD = false, prise = false, note = el('p', 'note'), suite = bouton('gros vert', 'J’ai compris', null, function () { son.bon(); api.ok(); });
      sc.innerHTML = fond('', [lx, ly]);
      var gL = $('.lampe', sc), gO = $('.objet', sc);
      gL.setAttribute('tabindex', '0'); gL.setAttribute('role', 'slider'); gL.setAttribute('aria-label', 'La lampe. Flèches gauche et droite pour la déplacer.'); gL.setAttribute('aria-valuemin', 30); gL.setAttribute('aria-valuemax', 370);
      var dessiner = function () {
        var dx = Math.max(-1, Math.min(1, (lx - 200) / 150)), dy = Math.max(-1, Math.min(-0.3, (ly - 168) / 130));
        gO.innerHTML = X.boule(dx, dy); gL.setAttribute('transform', 'translate(' + lx + ' ' + ly + ')'); gL.setAttribute('aria-valuenow', Math.round(lx));
        if (lx < 110) vuG = true; if (lx > 290) vuD = true;
        note.textContent = Math.abs(lx - 200) < 40 ? 'Lampe au-dessus : le haut de la boule est clair, l’ombre est dessous.' : lx < 200 ? 'Lampe à gauche : la boule est claire à gauche, foncée à droite. Son ombre part à droite.' : 'Lampe à droite : la boule est claire à droite, foncée à gauche. Son ombre part à gauche.';
        if (vuG && vuD && suite.hidden) { suite.hidden = false; humeur('content'); son.bon(); ajuster(); }
      };
      var bouger = function (ev) { var p = pointScene(sc, ev); lx = Math.max(30, Math.min(370, p[0])); ly = Math.max(28, Math.min(120, p[1])); dessiner(); };
      sc.addEventListener('pointerdown', function (ev) { if (ev.button) return; prise = true; try { sc.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } bouger(ev); ev.preventDefault(); });
      sc.addEventListener('pointermove', function (ev) { if (prise) bouger(ev); });
      sc.addEventListener('pointerup', function () { prise = false; }); sc.addEventListener('pointercancel', function () { prise = false; });
      gL.addEventListener('keydown', function (ev) { var d = { ArrowLeft: -20, ArrowRight: 20 }[ev.key]; if (d) { lx = Math.max(30, Math.min(370, lx + d)); dessiner(); ev.preventDefault(); } });
      suite.hidden = true; note.setAttribute('aria-live', 'polite'); cote.appendChild(note); cote.appendChild(suite); dessiner();
    } else if (def.mode === 'eclaire') {
      sc.innerHTML = fond('<circle cx="200" cy="168" r="58" fill="#8a8fa8" stroke="#fff" stroke-width="3" stroke-dasharray="8 7"/><text x="200" y="190" font-size="70" font-weight="800" text-anchor="middle" fill="#fff">?</text>', lampeXY(def.lampe));
      var rang = el('div', 'rang boules');
      DIRS.forEach(function (d, k) {
        var b = bouton('bouleB', X.svg('<rect width="160" height="160" rx="16" fill="#3a3f66"/><rect y="118" width="160" height="42" fill="#8f7a66"/>' + X.boule(d[0], d[1], { cx: 80, cy: 82, r: 46 }), '0 0 160 160'), 'Une boule ' + NOMS[k], function () {
          if (fini || etat.pause) return;
          if (d[0] === def.lampe[0]) { fini = true; son.bon(); b.classList.add('trouve'); $('.objet', sc).innerHTML = X.boule(d[0], d[1]); apres(1500, api.ok); }
          else { b.classList.add('non'); b.disabled = true; api.erreur(def.aide); apres(450, function () { b.classList.remove('non'); b.classList.add('eteint'); }); }
        });
        rang.appendChild(b);
      });
      cote.appendChild(rang);
    } else if (def.mode === 'ombre') {
      var h = X.boule(def.lampe[0], def.lampe[1], { ombre: false });
      DIRS.forEach(function (d, k) { h += '<g class="ombreB" tabindex="0" role="button" aria-label="L’ombre ' + ['à droite de la boule', 'sous la boule', 'à gauche de la boule'][k] + '" data-d="' + d[0] + '"><ellipse cx="' + (200 - d[0] * 86) + '" cy="226" rx="40" ry="28" fill="transparent"/><ellipse class="vue" cx="' + (200 - d[0] * 86) + '" cy="224" rx="38" ry="11" fill="rgba(255,255,255,.14)" stroke="#fff" stroke-width="2.5" stroke-dasharray="6 5"/></g>'; });
      sc.innerHTML = fond(h, lampeXY(def.lampe));
      [].forEach.call(sc.querySelectorAll('.ombreB'), function (g) {
        function essai() {
          if (fini || etat.pause || g.classList.contains('eteint')) return;
          if (+g.dataset.d === def.lampe[0]) { fini = true; son.bon(); $('.objet', sc).innerHTML = X.boule(def.lampe[0], def.lampe[1]); sc.classList.add('trouve'); apres(1500, api.ok); }
          else { g.classList.add('eteint'); g.removeAttribute('tabindex'); api.erreur(def.aide); }
        }
        g.addEventListener('click', essai); g.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); essai(); } });
      });
      cote.appendChild(el('div', 'etiquette', '<small>Touche</small><b>la bonne ombre</b>'));
    } else {
      sc.innerHTML = fond('<circle cx="200" cy="168" r="58" fill="#e07a2a"/>', lampeXY(def.lampe));
      var n = Math.hypot(def.lampe[0], def.lampe[1]), ux = def.lampe[0] / n, uy = def.lampe[1] / n;
      var toucher = function (x, y) {
        if (fini || etat.pause) return; var dx = (x - 200) / 58, dy = (y - 168) / 58;
        if (dx * dx + dy * dy > 1) { consigne('Pose ta touche de peinture sur le rond orange.', false); return; }
        if (dx * ux + dy * uy > 0.28) { fini = true; son.bon(); $('.objet', sc).innerHTML = X.boule(def.lampe[0], def.lampe[1]); sc.classList.add('trouve'); confettis(18, 0.4, 0.5); apres(1700, api.ok); }
        else { fautes++; var m = marque(sc, x, y, 'croix'); apres(900, function () { m.remove(); }); api.erreur(def.aide); }
      };
      auToucher(sc, toucher);
      viseur(sc, 'Un rond orange et une lampe.', toucher);
      cote.appendChild(el('div', 'etiquette', '<small>Pose</small><b>la touche de lumière</b>'));
    }
    deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux);
  };

  // =====================================================================================
  //  abstraction géométrique : composer avec des rectangles (7 ans)
  // =====================================================================================
  MODULES.mondrian = function (def, z, api) {
    var deux = el('div', 'deux'), sc = el('div', 'scene mondrianS'), cote = el('div', 'cote'), pots = el('div', 'rang potsS'), regles = el('ul', 'regles'), g = def.grille, R = T.grilles[g], V = T.voisins(g), cc = R.map(function () { return ''; }), choisi = 'rouge', u = 400 / 12, h = '';
    R.forEach(function (r, i) { h += '<rect class="caseM" data-i="' + i + '" tabindex="0" role="button" aria-label="Case ' + (i + 1) + ' : blanche" x="' + r[0] * u + '" y="' + r[1] * u + '" width="' + r[2] * u + '" height="' + r[3] * u + '" fill="#fffdf6" stroke="#17141c" stroke-width="7"/>'; });
    sc.innerHTML = X.svg(h + '<rect x="3.5" y="3.5" width="393" height="293" fill="none" stroke="#17141c" stroke-width="7"/>', null, 'fondS');
    var TXT = ['Seulement du rouge, du jaune, du bleu… et du blanc', 'Les trois couleurs sont là, et il reste au moins deux cases blanches', 'Jamais deux voisins de la même couleur'];
    TXT.forEach(function (t) { regles.appendChild(el('li', '', '<i></i><span>' + t + '</span>')); });
    function etatR() {
      var prim = ['rouge', 'jaune', 'bleu'], mauvais = V.filter(function (p) { return cc[p[0]] && cc[p[0]] === cc[p[1]]; });
      return { r: [cc.some(Boolean) && cc.every(function (c) { return !c || prim.indexOf(c) >= 0; }), prim.every(function (c) { return cc.indexOf(c) >= 0; }) && cc.filter(function (c) { return !c; }).length >= 2, cc.some(Boolean) && !mauvais.length], mauvais: mauvais };
    }
    function maj() { var e = etatR(); [].forEach.call(regles.children, function (li, k) { li.classList.toggle('ok', e.r[k]); }); fini.classList.toggle('pret', e.r.every(Boolean)); }
    function peindre(rc) {
      var i = +rc.dataset.i; if (etat.pause) return;
      cc[i] = cc[i] === choisi || choisi === 'blanc' ? '' : choisi; rc.setAttribute('fill', cc[i] ? coul(cc[i]) : '#fffdf6'); rc.setAttribute('aria-label', 'Case ' + (i + 1) + ' : ' + (cc[i] ? T.couleurs[cc[i]][1] : 'blanche'));
      [].forEach.call(sc.querySelectorAll('.caseM'), function (x) { x.classList.remove('fautif'); });
      son.note(i); maj();
    }
    [].forEach.call(sc.querySelectorAll('.caseM'), function (rc) {
      rc.addEventListener('click', function () { peindre(rc); });
      rc.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); peindre(rc); } });
    });
    ['rouge', 'jaune', 'bleu', 'vert', 'orange', 'blanc'].forEach(function (c) {
      var b = bouton('potN', pot(coul(c)), c === 'blanc' ? 'Pot de blanc, pour effacer' : 'Pot de ' + T.couleurs[c][1], function () { son.tap(); choisi = c; [].forEach.call(pots.children, function (x) { x.setAttribute('aria-pressed', x === b); }); });
      b.setAttribute('aria-pressed', c === choisi); pots.appendChild(b);
    });
    var fini = bouton('gros vert', 'J’ai fini', null, function () {
      if (etat.pause) return; var e = etatR();
      if (e.r.every(Boolean)) { son.bon(); exposer(def, { k: 'g', g: g, cc: cc.slice() }, z, api); return; }
      e.mauvais.forEach(function (p) { p.forEach(function (i) { sc.querySelector('.caseM[data-i="' + i + '"]').classList.add('fautif'); }); });
      api.erreur(!e.r[0] ? 'Le vert et l’orange ne sont pas des couleurs primaires : il faut les enlever.' : !e.r[1] ? 'Il faut du rouge, du jaune et du bleu, et garder au moins deux cases blanches.' : 'Deux cases voisines ont la même couleur : elles clignotent.');
    });
    cote.appendChild(pots); cote.appendChild(regles); cote.appendChild(fini); deux.appendChild(sc); deux.appendChild(cote); z.appendChild(deux); maj();
    etat.essai = { voisins: V, n: R.length };
  };

  // =====================================================================================
  //  la fiche « savoir » et le jeu des styles (7 ans)
  // =====================================================================================
  function toileStyle(style, sujet, graine) { var d = el('div', 'cadre grand'), cv = el('canvas'); cv.width = 800; cv.height = 600; T.styler(cv, style, sujet, graine); d.dataset.cadre = 'or'; d.appendChild(cv); return d; }
  MODULES.savoir = function (def, z, api) {
    var deux = el('div', 'deux savoir'), cote = el('div', 'cote notice'), fg = def.figure, c = fg ? el('div', 'cadre grand', X.svg(G.PLANS[fg.plan](fg.g, fg.p, { aide: 0, fini: fg.plan === 'fuite' }))) : toileStyle(def.style, def.sujet, 5);
    if (fg) c.dataset.cadre = 'or';
    c.setAttribute('role', 'img'); c.setAttribute('aria-label', fg ? 'Un dessin de Mina : ' + def.titre : 'Un exemple peint par Mina, à la manière : ' + T.styles[def.style].n);
    cote.appendChild(el('h3', '', def.titre)); cote.appendChild(el('p', '', def.texte.replace(/ ([:;!?])/g, '\u00a0$1')));
    cote.appendChild(bouton('gros vert', 'À moi de jouer !', null, function () { son.bon(); api.ok(); }));
    deux.appendChild(c); deux.appendChild(cote); z.appendChild(deux);
    etat.dit = def.texte; $('#consigne').textContent = fg ? 'Lis la fiche, puis à toi de jouer !' : 'Voici un tableau de Mina. Lis sa fiche, puis à toi de jouer !';
  };
  MODULES.style = function (def, z, api) {
    var deux = el('div', 'deux'), cote = el('div', 'cote reponses'), c = toileStyle(def.style, def.sujet, def.graine), fini = false, note = el('p', 'note');
    c.setAttribute('role', 'img'); c.setAttribute('aria-label', 'Un tableau à reconnaître');
    Object.keys(T.styles).forEach(function (s) {
      var b = bouton('reponse', '<b>' + T.styles[s].n + '</b><small>' + T.styles[s].quoi + '</small>', null, function () {
        if (fini || etat.pause) return;
        if (s === def.style) { fini = true; son.bon(); b.classList.add('trouve'); note.textContent = 'Oui ! ' + T.styles[s].quoi; apres(1700, api.ok); }
        else { b.classList.add('non'); b.disabled = true; api.erreur('Regarde de plus près : ' + T.styles[def.style].quoi.charAt(0).toLowerCase() + T.styles[def.style].quoi.slice(1)); apres(450, function () { b.classList.remove('non'); b.classList.add('eteint'); }); }
      });
      cote.appendChild(b);
    });
    note.setAttribute('role', 'status'); cote.appendChild(note); deux.appendChild(c); deux.appendChild(cote); z.appendChild(deux);
  };

  // =====================================================================================
  //  la série du dessinateur (grands.js) : régler, choisir, pointer, donner les valeurs, recopier au carreau
  // =====================================================================================
  var G = D.G, E2 = '#2b2540';
  function sceneG(cls) { var sc = el('div', 'scene planS ' + (cls || '')); sc.innerHTML = X.svg('', null, 'fondS'); sc.addEventListener('touchstart', function (ev) { ev.preventDefault(); }, { passive: false }); return sc; }
  function poserG(z, sc, cote) { var d = el('div', 'deux'); d.appendChild(sc); d.appendChild(cote); z.appendChild(d); }
  // un point à faire glisser (ou à pousser avec les flèches), puis « Vérifier »
  MODULES.regle = function (def, z, api) {
    var sc = sceneG('regleS'), cote = el('div', 'cote'), F = $('.fondS', sc), p = def.depart.slice(), aide = 0, fini = false, prise = null, dx = 0, dy = 0, X2 = def.axe !== 'y', Y2 = def.axe !== 'x';
    if (def.plan === 'corps') dx = 78; if (def.plan === 'personne') dx = def.g.mir ? 34 : -34; if (def.plan === 'poteau') dx = def.g.F[0] > def.g.x0 ? -30 : 30;
    if (def.plan === 'milieu') dy = def.g.F[1]; if (def.plan === 'ombre' || def.plan === 'soleil') dy = 5;
    function dessiner() {
      var x = p[0] + dx, y = p[1] + dy, f = function (a) { return '<path transform="translate(' + x + ' ' + y + ') rotate(' + a + ')" d="M20-6l8 6-8 6z" fill="#2a4fb8" stroke="#fff" stroke-width="1.5"/>'; };
      F.innerHTML = G.PLANS[def.plan](def.g, p, { aide: aide, fini: fini }) + (fini ? '' : '<g class="poignee"><circle cx="' + x + '" cy="' + y + '" r="16" fill="#fff" fill-opacity=".35" stroke="#fff" stroke-width="7"/><circle cx="' + x + '" cy="' + y + '" r="16" fill="none" stroke="#2a4fb8" stroke-width="4"/><circle cx="' + x + '" cy="' + y + '" r="2.6" fill="#2a4fb8"/>' + (X2 ? f(0) + f(180) : '') + (Y2 ? f(90) + f(270) : '') + '</g>');
    }
    function aller(x, y) { if (fini) return; if (X2) p[0] = Math.round(Math.max(8, Math.min(392, x))); if (Y2) p[1] = Math.round(Math.max(8, Math.min(292, y))); dessiner(); }
    sc.addEventListener('pointerdown', function (ev) { if (ev.button || fini || prise) return; var q = pointScene(sc, ev); prise = { id: ev.pointerId, q: q, p: p.slice(), bouge: false }; try { sc.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } });
    sc.addEventListener('pointermove', function (ev) { if (!prise || ev.pointerId !== prise.id) return; var q = pointScene(sc, ev); if (!prise.bouge && Math.hypot(q[0] - prise.q[0], q[1] - prise.q[1]) < 5) return; prise.bouge = true; aller(prise.p[0] + q[0] - prise.q[0], prise.p[1] + q[1] - prise.q[1]); });
    sc.addEventListener('pointerup', function (ev) { if (!prise || ev.pointerId !== prise.id) return; if (!prise.bouge) aller(prise.q[0] - dx, prise.q[1] - dy); prise = null; son.pose(); });      // un toucher sans glisser : le point y va
    sc.addEventListener('pointercancel', function () { prise = null; });
    function pousser(d) { aller(p[0] + d[0] * def.pas, p[1] + d[1] * def.pas); }
    sc.tabIndex = 0; sc.setAttribute('role', 'application'); sc.setAttribute('aria-label', 'Le dessin à régler. Les flèches du clavier déplacent le point.');
    sc.addEventListener('keydown', function (ev) { var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key]; if (d) { ev.preventDefault(); pousser(d); } });
    var rang = el('div', 'rang fleches');
    [[-1, 0, 180, 'gauche'], [0, -1, 270, 'haut'], [0, 1, 90, 'bas'], [1, 0, 0, 'droite']].forEach(function (d) { if (d[0] ? X2 : Y2) rang.appendChild(bouton('flecheB', '<svg viewBox="0 0 40 40" aria-hidden="true"><path transform="rotate(' + d[2] + ' 20 20)" d="M12 8l16 12-16 12z" fill="currentColor"/></svg>', 'Un peu vers ' + (d[0] ? 'la ' : 'le ') + d[3], function () { son.tap(); pousser(d); })); });
    cote.appendChild(rang);
    cote.appendChild(bouton('gros vert verifier', 'Vérifier', null, function () {
      if (fini || etat.pause) return;
      if (G.ecart(def, p) <= def.tol) { p = def.bons.slice().sort(function (a, b) { return Math.hypot(X2 ? a[0] - p[0] : 0, Y2 ? a[1] - p[1] : 0) - Math.hypot(X2 ? b[0] - p[0] : 0, Y2 ? b[1] - p[1] : 0); })[0].slice(); fini = true; dessiner(); son.bon(); sc.classList.add('trouve'); confettis(16, 0.4, 0.5); apres(2200, api.ok); }
      else { aide++; dessiner(); api.erreur(def.aide); }
    }));
    poserG(z, sc, cote); dessiner();
  };
  // trois dessins, un seul juste
  MODULES.choisir = function (def, z, api) {
    var r = el('div', 'rang choixG'), fini = false, d = el('div', 'deux');
    def.choix.forEach(function (v, k) {
      var b = bouton('choixB', X.svg(G.OPTIONS[def.plan](v), '0 0 160 160'), 'Dessin ' + (k + 1), function () {
        if (fini || etat.pause) return;
        if (k === def.bon) { fini = true; son.bon(); b.classList.add('trouve'); confettis(16, 0.5, 0.5); apres(1400, api.ok); }
        else { b.classList.add('non'); b.disabled = true; api.erreur(def.aide); apres(450, function () { b.classList.remove('non'); b.classList.add('eteint'); }); }
      }); r.appendChild(b);
    });
    d.appendChild(r); z.appendChild(d);
  };
  // toucher les bons endroits, l'un après l'autre
  MODULES.pointer = function (def, z, api) {
    var sc = sceneG(), cote = el('div', 'cote'), et = el('div', 'etiquette'), k = 0, fini = false;
    $('.fondS', sc).innerHTML = G.SCENES[def.plan](def.g); et.setAttribute('aria-live', 'polite');
    function demande() { et.innerHTML = '<small>Touche (' + (k + 1) + ' sur ' + def.suite.length + ')</small><b>' + def.suite[k][1] + '</b>'; }
    function toucher(x, y) {
      if (fini || etat.pause) return; var t = G.zone(def, x, y); if (t == null) return;
      if (t !== def.suite[k][0]) { if (def.suite.slice(0, k).some(function (s) { return s[0] === t; })) return; var c = marque(sc, x, y, 'croix'); apres(900, function () { c.remove(); }); api.erreur(def.aides[def.suite[k][0]]); return; }
      marque(sc, x, y, 'numero').textContent = k + 1; k++; son.note(k * 2);
      if (k === def.suite.length) { fini = true; son.bon(); sc.classList.add('trouve'); confettis(16, 0.4, 0.5); apres(1700, api.ok); } else { demande(); consigne('Bien vu !', false); }
    }
    auToucher(sc, toucher); viseur(sc, 'Un dessin à regarder de près.', toucher); cote.appendChild(et); poserG(z, sc, cote); demande();
  };
  // clair, moyen ou foncé sur chaque face
  MODULES.valeurs = function (def, z, api) {
    var sc = sceneG(), cote = el('div', 'cote'), C = ['#ffe6bd', '#d08a45', '#5f3417'], N = ['Clair', 'Moyen', 'Foncé'], v = [], fini = false, F = $('.fondS', sc), l = G.lampe(def.L), n = Math.hypot(def.L[0], def.L[1]), ux = -def.L[0] / n, uy = def.L[1] / n, h, choisi = 0, pots = el('div', 'rang valeursP');
    h = '<rect width="400" height="300" fill="#46507a"/><rect y="205" width="400" height="95" fill="#8f7a66"/>';
    [-0.35, 0, 0.35].forEach(function (a) { var c = Math.cos(a), s = Math.sin(a), rx = ux * c - uy * s, ry = ux * s + uy * c; h += '<path d="M' + (l[0] + rx * 26) + ' ' + (l[1] + ry * 26) + 'l' + rx * 34 + ' ' + ry * 34 + '" stroke="#ffe98a" stroke-width="4" stroke-linecap="round" stroke-dasharray="2 9"/>'; });
    h += '<g transform="translate(' + l[0] + ' ' + l[1] + ')">' + X.lampe + '</g>';
    def.cubes.forEach(function (q, i) { h += '<g transform="translate(' + q[0] + ' ' + q[1] + ') scale(' + q[2] + ')">' + G.FACES.map(function (f, j) { v.push(-1); return '<path class="faceV" tabindex="0" role="button" data-i="' + (i * 3 + j) + '" d="M' + f.p.map(function (t) { return t.join(' '); }).join('L') + 'Z" fill="#f4f2fa" stroke="' + E2 + '" stroke-width="3" stroke-linejoin="round"/>'; }).join('') + '</g>'; });
    F.innerHTML = h;
    var faces = [].slice.call(sc.querySelectorAll('.faceV')), bV = bouton('gros vert verifier', 'Vérifier', null, function () {
      if (fini || etat.pause) return; var faux = v.map(function (x, i) { return x !== G.valeur(def.L, i % 3); });
      if (faux.some(Boolean)) { faces.forEach(function (f, i) { f.classList.toggle('fautif', faux[i]); }); api.erreur(def.aide); return; }
      fini = true; son.bon(); sc.classList.add('trouve'); confettis(16, 0.4, 0.5); apres(1700, api.ok);
    });
    function peindre(f) { if (fini || etat.pause) return; var i = +f.dataset.i; v[i] = choisi; f.setAttribute('fill', C[choisi]); f.classList.remove('fautif'); nomme(f); son.note(4 - choisi * 2); bV.disabled = v.indexOf(-1) >= 0; }
    function nomme(f) { var i = +f.dataset.i; f.setAttribute('aria-label', 'Face ' + { dessus: 'du dessus', gauche: 'de gauche', droite: 'de droite' }[G.FACES[i % 3].n] + ' : ' + (v[i] < 0 ? 'pas encore peinte' : N[v[i]].toLowerCase())); }
    faces.forEach(function (f) { nomme(f); f.addEventListener('pointerup', function (ev) { if (!ev.button) peindre(f); }); f.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); peindre(f); } }); });
    N.forEach(function (t, k) { var b = bouton('valeurB', '<i style="background:' + C[k] + '"></i>' + t, null, function () { son.tap(); choisi = k; [].forEach.call(pots.children, function (x) { x.setAttribute('aria-pressed', x === b); }); }); b.setAttribute('aria-pressed', !k); pots.appendChild(b); });
    bV.disabled = true; cote.appendChild(pots); cote.appendChild(bV); poserG(z, sc, cote); etat.essai = { valeurs: v };
  };
  // la mise au carreau : recopier un dessin, croisement par croisement
  MODULES.carreau = function (def, z, api) {
    var sc = sceneG('carreauS'), cote = el('div', 'cote'), mod = el('div', 'modele'), F = $('.fondS', sc), k = 0, ratees = 0, fini = false, W = def.n[0], H = def.n[1], P = def.pts;
    function grille(xy, px, col, ex, ey) {
      var h = '', i, j; for (i = 0; i <= W; i++) { h += '<path d="M' + xy(i, 0).join(' ') + 'L' + xy(i, H).join(' ') + '" stroke="' + col + '" stroke-width="1.8"/>'; j = xy(i, 0); h += '<text x="' + j[0] + '" y="' + (j[1] - ey) + '" font-size="' + px + '" font-weight="800" text-anchor="middle" fill="' + E2 + '">' + 'ABCDEFGHI'[i] + '</text>'; }
      for (j = 0; j <= H; j++) { i = xy(0, j); h += '<path d="M' + i.join(' ') + 'L' + xy(W, j).join(' ') + '" stroke="' + col + '" stroke-width="1.8"/><text x="' + (i[0] - ex) + '" y="' + (i[1] + px * 0.36) + '" font-size="' + px + '" font-weight="800" text-anchor="end" fill="' + E2 + '">' + (j + 1) + '</text>'; }
      return h;
    }
    function ligne(xy, l, ferme, c) { return '<path d="M' + l.map(function (q) { return xy(q[0], q[1]).join(' '); }).join('L') + (ferme ? 'Z' : '') + '" fill="' + c + '" stroke="' + E2 + '" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"/>'; }
    function mxy(i, j) { return [46 + i * 40, 46 + j * 40]; }
    function gxy(i, j) { return G.croisement(def, i, j); }
    function dessiner() {
      var h = grille(mxy, 20, '#9aa6c8', 20, 21) + ligne(mxy, P, true, 'rgba(244,183,43,.45)');
      P.forEach(function (q, i) { var c = mxy(q[0], q[1]); h += '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="' + (i === k ? 15 : 12) + '" fill="' + (i < k ? '#3aa655' : i === k ? '#e23d3d' : '#2a4fb8') + '" stroke="#fff" stroke-width="2.5"/><text x="' + c[0] + '" y="' + (c[1] + 6) + '" font-size="17" font-weight="800" text-anchor="middle" fill="#fff">' + (i + 1) + '</text>'; });
      mod.innerHTML = X.svg(h, '0 0 ' + (66 + W * 40) + ' ' + (66 + H * 40));
      h = '<rect width="400" height="300" fill="#fffdf6"/>' + grille(gxy, 15, '#9aa6c8', 9, 9);
      if (ratees > 1 && !fini) h += '<path d="M' + gxy(P[k][0], 0).join(' ') + 'L' + gxy(P[k][0], H).join(' ') + 'M' + gxy(0, P[k][1]).join(' ') + 'L' + gxy(W, P[k][1]).join(' ') + '" stroke="#f58a1f" stroke-width="5" opacity=".75"/>';
      if (k) h += ligne(gxy, P.slice(0, k), fini, fini ? '#f4b72b' : 'none');
      P.slice(0, k).forEach(function (q) { var c = gxy(q[0], q[1]); h += '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="6" fill="#3aa655" stroke="#fff" stroke-width="2"/>'; });
      F.innerHTML = h;
    }
    function toucher(x, y) {
      if (fini || etat.pause) return; var m = null, i, j, c, d;
      for (i = 0; i <= W; i++) for (j = 0; j <= H; j++) { c = gxy(i, j); d = Math.hypot(c[0] - x, c[1] - y); if (!m || d < m.d) m = { d: d, i: i, j: j, c: c }; }
      if (m.d > 30) return;
      if (m.i === P[k][0] && m.j === P[k][1]) { k++; ratees = 0; son.note(k); if (k === P.length) { fini = true; son.bon(); sc.classList.add('trouve'); consigne('C’est ' + def.nom + ' !', false); confettis(16, 0.4, 0.5); apres(1900, api.ok); } dessiner(); return; }
      ratees++; dessiner(); var x0 = marque(sc, m.c[0], m.c[1], 'croix'); apres(900, function () { x0.remove(); }); api.erreur(def.aide);
    }
    auToucher(sc, toucher); viseur(sc, 'La grande grille.', toucher); cote.appendChild(mod); poserG(z, sc, cote); dessiner();
  };

  // ---------- la galerie ----------
  var vue = null;
  function galerie() {
    ecran('galerie'); fil(-1);
    var m = $('#mur'); m.innerHTML = ''; $('#galerieVide').hidden = memo.galerie.length > 0;
    memo.galerie.forEach(function (o, k) {
      var li = el('li'), b = bouton('tableauG', '', 'Tableau : ' + o.t, function () { son.tap(); voir(o); });
      b.style.setProperty('--r', [-1.5, 1.2, -0.8, 1.8, -1.2, 0.9][k % 6] + 'deg'); b.style.setProperty('--i', k);
      b.appendChild(cadreToile(o)); b.appendChild(el('span', 'cartel', '')); b.lastChild.textContent = o.t;
      li.appendChild(b); m.appendChild(li);
    });
  }
  function voir(o) {
    vue = o; var v = $('#visionneuse'), d = $('#vueDecrocher');
    T.rendre($('#vueToile'), o); $('#vueCadre').dataset.cadre = o.c || 'or'; $('#vueTitre').textContent = '« ' + o.t + ' »';
    $('#vueRetoucher').hidden = o.k === 'g'; d.classList.remove('attend'); d.textContent = 'Décrocher';
    v.hidden = false; $('#vueFermer').focus({ preventScroll: true });
  }
  function fermerVue() { $('#visionneuse').hidden = true; vue = null; }

  // ---------- mise en route ----------
  $('#decor').innerHTML = X.decor();
  ['#minaAccueil', '#minaBulle', '#minaFin'].forEach(function (s) { $(s).innerHTML = X.mina(); });
  $('[data-icone="4"]').innerHTML = X.svg('<rect width="100" height="100" fill="#cfeaf7"/>' + [[30, 34, '#e23d3d'], [52, 26, '#f58a1f'], [70, 40, '#ffd92e'], [40, 52, '#3aa655'], [60, 58, '#e23d3d'], [26, 60, '#ffd92e'], [74, 62, '#3aa655'], [48, 40, '#ffd92e']].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="8" fill="' + p[2] + '"/>'; }).join('') + '<rect x="45" y="64" width="10" height="30" fill="#8a5a36"/>', '0 0 100 100');
  $('[data-icone="7"]').innerHTML = ICONE.grille();
  [].forEach.call(document.querySelectorAll('.badge'), function (b) { b.addEventListener('click', function () { audio(); son.bon(); choisirAge(serieDe(b.dataset.age)); }); });
  $('#plusFacile').addEventListener('click', function () { audio(); son.tap(); choisirAge(etat.age === '9' ? '7' : '4'); }); $('#plusDifficile').addEventListener('click', function () { audio(); son.tap(); choisirAge(etat.age === '4' ? '7' : '9'); });
  $('#maison').addEventListener('click', function () { son.tap(); if (corps.dataset.ecran === 'atelier') ecran('accueil'); else atelier(); });
  $('#suite').addEventListener('click', suivant);
  ['#redire', '#reecouter'].forEach(function (s) { $(s).addEventListener('click', function () { audio(); parler(etat.dit); }); });
  $('#rejouer').addEventListener('click', function () { nouvelleSerie(etat.age); etat.missions = D.serie(etat.age, memo.serie[etat.age]); garder(); son.tap(); atelier(); });
  $('#changer').addEventListener('click', function () { son.tap(); ecran('accueil'); });
  $('#voirGalerie').addEventListener('click', function () { son.tap(); galerie(); });
  $('#vueFermer').addEventListener('click', function () { son.tap(); fermerVue(); });
  $('#visionneuse').addEventListener('click', function (ev) { if (ev.target === this) fermerVue(); });
  $('#vueRetoucher').addEventListener('click', function () { var o = vue; fermerVue(); son.tap(); ouvrirLibre(o); });
  $('#vueDecrocher').addEventListener('click', function () {
    var d = this;
    if (!d.classList.contains('attend')) { d.classList.add('attend'); d.textContent = 'Décrocher pour de bon ?'; parlerSi4('Tu veux vraiment décrocher ce tableau ? Touche encore pour le décrocher.'); return; }
    memo.galerie.splice(memo.galerie.indexOf(vue), 1); garder(); son.efface(); fermerVue(); galerie();
  });
  var bSon = $('#son');
  function majSon() { bSon.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); bSon.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  bSon.addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); son.bon(); } });
  majSon();
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Escape') return;
    if (!$('#visionneuse').hidden) fermerVue(); else if (etat.toile && ev.target.tagName !== 'INPUT') etat.toile.annuler();
  });
  var tRes = null;
  window.addEventListener('resize', function () { clearTimeout(tRes); tRes = setTimeout(ajuster, 120); });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  ecran('accueil');
  // pour les essais automatiques (outils/jouer.js) : où en est la partie, rien de plus
  window.__artistes = {
    etat: function () { return { ecran: corps.dataset.ecran, age: etat.age, i: etat.i, e: etat.e, tour: etat.tour, fautes: etat.fautes, libre: !!etat.libre, serie: etat.age ? memo.serie[etat.age] : 0, def: etat.def, reussi: !$('#reussi').hidden, galerie: memo.galerie.length, gestes: etat.toile ? etat.toile.oeuvre.o.length : -1 }; },
    essai: function () { var e = etat.essai; return e && e.pieces ? { mode: e.mode, ancre: e.ancre, pieces: e.pieces.map(function (p) { return { genre: p.genre, h: p.h, n: p.n }; }), slots: e.slots.map(function (s) { return { genre: s.genre, x: s.x, y: s.y }; }) } : e; }
  };
})();
