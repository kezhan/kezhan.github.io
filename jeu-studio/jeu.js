// Le studio de dessin animé : le jeu. Les défis et les règles sont dans donnees.js, les dessins dans dessins.js,
// le lecteur d'animation dans lecteur.js. Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix,
// et un petit contrôleur par sorte de défi (T.suite, T.choix, T.regle, T.marque, T.cine, T.studio).
// Tout se joue en touchant (ou au clavier : Tab, Entrée, Espace, les flèches sur la table lumineuse).
// Avec « moins d'animations » (prefers-reduced-motion), aucun film ne démarre tout seul : l'enfant touche Lire.
(function () {
  'use strict';
  var F = window.Studio, D = window.Dessins, Lecteur = window.Lecteur;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);                      // ?tout : toutes les activités ouvertes
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);                  // ?presse : pas d'attente (pour les essais)
  var CLE = 'studio-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, paquets: {}, muet: false, films: [] };
  function connus(t, age) {
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && F.ACT[age].some(function (a) { return a.id === id; }); vus[id] = 1; return bon; });
  }
  function filmSain(f) {
    return f && typeof f === 'object' && Array.isArray(f.images) && f.images.length > 0 && f.images.length <= F.MAX_IMAGES && f.images.every(function (im) {
      return Array.isArray(im) && im.every(function (e) { return e && (e.t === 't' ? typeof e.x === 'number' && typeof e.y === 'number' && D.TAMPONS.indexOf(e.k) >= 0 : Array.isArray(e.p) && e.p.length >= 2 && e.p.every(function (v) { return typeof v === 'number'; })); });
    });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      if (Array.isArray(lu.films)) memo.films = lu.films.filter(filmSain).slice(0, F.MAX_FILMS).map(function (f) { return { ips: [3, 6, 12].indexOf(f.ips) >= 0 ? f.ips : 6, images: f.images }; });
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); return true; } catch (e) { return false; } }

  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function habit(a) { window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || a, 'F', 'arts'); }   // the common style: letters, corners and inks follow the age
  habit(4);
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length === F.ACT[a].length; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
  var ctx = null, souffle = null, enCours = [];
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
  }
  function suivre(o) { enCours.push(o); o.onended = function () { var i = enCours.indexOf(o); if (i >= 0) enCours.splice(i, 1); }; }
  function couperSons() { enCours.slice().forEach(function (o) { try { o.stop(); } catch (e) { /* déjà fini */ } }); enCours = []; }
  function note(f, quand, dur, type, vol, vers) {
    if (memo.muet || !ctx) return;
    var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + 0.05); suivre(o);
  }
  function bruit(quand, dur, vol, filtre, f, vers, q) {             // du souffle filtré : pluie, vent, cymbale, claquement
    if (memo.muet || !ctx) return;
    if (!souffle) { souffle = ctx.createBuffer(1, ctx.sampleRate * 2, ctx.sampleRate); var d = souffle.getChannelData(0); for (var i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
    var t = ctx.currentTime + (quand || 0), s = ctx.createBufferSource(), b = ctx.createBiquadFilter(), g = ctx.createGain();
    s.buffer = souffle; s.loop = true; b.type = filtre || 'lowpass'; b.frequency.setValueAtTime(f || 800, t); b.Q.value = q || 0.8;
    if (vers) b.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + Math.min(0.03, dur / 3)); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    s.connect(b); b.connect(g); g.connect(ctx.destination); s.start(t); s.stop(t + dur + 0.05); suivre(s);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1300, 0, 0.03, 'triangle', 0.05); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); note(900, 0, 0.03, 'triangle', 0.04); },
    prend: function () { note(520, 0, 0.09, 'sine', 0.08, 700); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    roule: function () { for (var i = 0; i < 9; i++) note(500 + i * 60, i * 0.11, 0.05, 'triangle', 0.06); },
    clap: function () { bruit(0, 0.07, 0.3, 'highpass', 1800); note(1200, 0, 0.04, 'square', 0.05); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  // les bruitages du studio : fabriqués, comme chez un vrai bruiteur
  var bruits = {
    pas: function (q) { q = q || 0; note(120, q, 0.09, 'sine', 0.3, 60); bruit(q, 0.06, 0.12, 'lowpass', 500); },
    pluie: function () { bruit(0, 1.3, 0.1, 'highpass', 2600); for (var i = 0; i < 14; i++) note(1800 + Math.random() * 1600, Math.random() * 1.2, 0.02, 'sine', 0.03); },
    porte: function () { note(300, 0, 0.32, 'sawtooth', 0.03, 460); bruit(0.36, 0.22, 0.45, 'lowpass', 420); note(85, 0.36, 0.2, 'sine', 0.35, 50); },
    rire: function () { [700, 620, 680, 580, 640, 540].forEach(function (f, i) { note(f, i * 0.13, 0.1, 'triangle', 0.13, f * 0.8); }); },
    cloche: function () { cloche(880, 0, 1.3, 0.14); cloche(880, 0.55, 1.2, 0.1); },
    grenouille: function () { [0, 0.5].forEach(function (q) { for (var i = 0; i < 7; i++) note(160 + (i % 2) * 30, q + i * 0.035, 0.03, 'sawtooth', 0.09); }); },
    tambour: function () { [0, 0.22, 0.44].forEach(function (q) { bruits.boum(q); }); },
    vent: function () { bruit(0, 0.8, 0.16, 'bandpass', 300, 1100, 3); bruit(0.7, 0.9, 0.16, 'bandpass', 1100, 280, 3); },
    boing: function () { note(170, 0, 0.26, 'sine', 0.25, 560); note(340, 0, 0.2, 'triangle', 0.06, 1120); },
    toc: function () { note(950, 0, 0.04, 'square', 0.1); bruit(0, 0.05, 0.2, 'bandpass', 2200); },
    boum: function (q) { q = q || 0; note(150, q, 0.2, 'sine', 0.4, 55); bruit(q, 0.08, 0.12, 'lowpass', 700); },
    tchi: function () { bruit(0, 0.16, 0.16, 'highpass', 6000); },
    musique: function () { air('gai', 1); },
    cle: function () { cloche(1568, 0, 0.3, 0.07); }
  };
  var AIRS = {
    gai: { type: 'triangle', pas: 0.16, notes: [523.3, 659.3, 784, 659.3, 880, 784, 659.3, 784, 1046.5, 0, 784, 1046.5] },
    doux: { type: 'sine', pas: 0.3, notes: [440, 523.3, 659.3, 523.3, 587.3, 440, 523.3, 0] },
    rigolo: { type: 'square', pas: 0.13, notes: [392, 0, 523.3, 392, 622.3, 0, 587.3, 392, 0, 784, 0, 392, 523.3, 0] }
  };
  function air(id, tours) { var A = AIRS[id], x = 0.03; for (var t = 0; t < (tours || 1); t++) A.notes.forEach(function (f) { if (f) { note(f, x, A.pas * 1.6, A.type, A.type === 'square' ? 0.05 : 0.11); note(f / 2, x, A.pas, 'sine', 0.05); } x += A.pas; }); return x; }
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  // dit la phrase au bout de « retard » ms (le temps qu'un son finisse) ; puis() vient quand elle est finie, ou tout de suite sans voix.
  // Une phrase remplacée ou coupée (chut) n'appelle plus rien.
  var parole = 0;
  function chut() { parole++; if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } }
  function dire(txt, puis, retard) {
    chut();
    var n = parole, fini = false, parti = false;
    function fin() { if (fini || n !== parole) return; fini = true; if (puis) puis(); }
    if (retard && !PRESSE) { setTimeout(function () { if (n === parole) dire(txt, puis); }, retard); return; }
    if (memo.muet || !window.speechSynthesis || !txt) { fin(); return; }
    try {
      var u = new SpeechSynthesisUtterance(F.voix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      if (puis) { u.onstart = function () { parti = true; }; u.onend = u.onerror = fin; setTimeout(function () { if (!parti) fin(); }, 1500); setTimeout(fin, 3000 + 120 * txt.length); }
      speechSynthesis.speak(u);
    } catch (e) { fin(); /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 40) : CALME.matches ? Math.min(ms, 900) : ms); minuteries.push(id); return id; }
  function arreterEcrans() { jeu.ecrans.forEach(function (e) { e.L.pause(); }); jeu.ecrans = []; jeu.sujet = null; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; chut(); couperSons(); arreterEcrans(); }
  document.addEventListener('animationend', function (ev) { if (ev.target.classList && (ev.animationName === 'non' || ev.animationName === 'pop')) ev.target.classList.remove('non', 'pop'); });
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function ic(dedans, vb, cls) { return D.svg(dedans, vb, cls); }
  function signe(k) { return ic(D.SIGNE[k], '0 0 24 24', 'signe'); }
  function vue(cle) { return ic(D.image(cle)); }
  function bouton(a, i, dedans, cls, nom, plus) { return '<button type="button" class="' + (cls || '') + '" data-a="' + a + '" data-i="' + i + '"' + (nom ? ' aria-label="' + esc(nom) + '"' : '') + (plus || '') + '>' + dedans + '</button>'; }
  function btn(a, k, txt, cls, plus) { return '<button type="button" class="btn ' + (cls || '') + '" data-a="' + a + '" data-i=""' + (plus || '') + '>' + (k ? signe(k) : '') + '<span>' + txt + '</span></button>'; }
  function verifier(txt, k) { return btn('ok', k || 'coche', txt || 'Vérifier', 'or'); }

  // la taille des images d'une rangée : la plus grande qui tient, sur une ou plusieurs lignes
  function caler() {
    $$('.rang[data-n]').forEach(function (r) {
      var n = +r.getAttribute('data-n'), ratio = +(r.getAttribute('data-ratio') || 4 / 3), W = r.clientWidth, H = r.clientHeight, gap = Math.max(6, Math.min(W, H) * 0.03), mieux = 0, c, lignes, w;
      if (!W || !H) return;
      for (c = 1; c <= n; c++) { lignes = Math.ceil(n / c); w = Math.min((W - gap * (c - 1)) / c, ((H - gap * (lignes - 1)) / lignes) * ratio); if (w > mieux) mieux = w; }
      r.style.setProperty('--l', Math.max(30, Math.floor(mieux) - 1) + 'px'); r.style.setProperty('--h', Math.max(22, Math.floor((Math.floor(mieux) - 1) / ratio)) + 'px'); r.style.gap = Math.floor(gap) + 'px';
    });
  }
  var recale = 0;
  window.addEventListener('resize', function () { clearTimeout(recale); recale = setTimeout(caler, 60); });
  // la consigne change de hauteur (aide, bravo) : la scène aussi, on recale les images
  if (window.ResizeObserver) new ResizeObserver(function () { caler(); }).observe(document.getElementById('scene'));

  /* ───────── un écran de film : une toile, un lecteur, un bouton lire / pause ───────── */
  function ecran(hote, L, o) {
    o = o || {};
    var cl = F.clesDe(L), toile = document.createElement('span'), b = null, e;
    toile.className = 'toile'; hote.classList.add('film'); hote.innerHTML = ''; hote.appendChild(toile);
    if (!o.sansBouton && cl.length > 1) { b = document.createElement('button'); b.type = 'button'; b.className = 'lire'; hote.appendChild(b); }
    function etat(joue) { hote.classList.toggle('joue', joue); if (b) { b.innerHTML = signe(joue ? 'pause' : 'lire'); b.setAttribute('aria-label', joue ? 'Mettre le film en pause' : 'Lire le film'); } if (o.surEtat) o.surEtat(joue); }
    e = { hote: hote, bouton: b, cles: cl,
      L: new Lecteur({ n: cl.length, ips: L.ips || 12, boucle: o.boucle !== false, surImage: function (i) { toile.innerHTML = vue(e.cles[i]); if (o.surImage) o.surImage(i); }, surPassage: o.surPassage, surFin: o.surFin, surEtat: etat }),
      changer: function (nv, ips) { e.cles = nv; if (ips) e.L.cadence(ips); if (nv.length !== e.L.n) e.L.longueur(nv.length); else e.L.surImage(e.L.i); },
      basculer: function () { audio(); if (e.L.joue) e.L.pause(); else e.L.lire(); } };
    e.L.surImage(0); etat(false);
    if (b) b.addEventListener('click', function (ev) { ev.stopPropagation(); e.basculer(); });
    if (o.auto !== false && cl.length > 1 && !CALME.matches) e.L.lire();
    jeu.ecrans.push(e);
    return e;
  }

  /* ───────── écrans ───────── */
  var age = 4, acts = F.ACT[4];
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte');
  var jeu = { act: null, i: 0, defis: [], k: 0, d: null, S: null, fini: false, voix: '', ecrans: [], sujet: null, cine: {}, fautes: 0 };
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = !(nom === 'jeu' || age === 4 && (nom === 'carte' || nom === 'fete'));
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(a) { return memo.fait[age].indexOf(a.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  function accueil() {
    toutArreter(); jeu.d = null;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + F.ACT[a].length; });
    montrer('accueil');
  }
  function choisirAge(a) {
    age = a; acts = F.ACT[a]; document.body.dataset.age = a === 9 ? 7 : a; habit(a); document.body.dataset.serie = a;
    carte();
    if (age !== 4) dire(memo.fait[age].length ? 'Choisis un atelier.' : 'Bienvenue au studio ! Touche le premier atelier.');
  }
  function carteDit() {
    var n = memo.fait[age].length;
    return !n ? 'Bienvenue au studio ! Touche le premier atelier, celui qui est entouré de jaune.' : n === acts.length ? 'Tu as fini tous les ateliers ! Touche celui que tu veux refaire.' : 'Touche l\'atelier entouré de jaune, ou un atelier déjà fini pour le refaire.';
  }
  // Aux petits, la voix dit aussi quoi toucher : ils ne lisent pas le nom des boutons.
  function modeDit(d) {
    if (age !== 4) return '';
    if (d.type === 'suite') return ' Touche les images pour les poser dans les cases vides, puis touche le bouton jaune.';
    if (d.type === 'cine' && d.etape === 'projection') return ' C\'est le bouton jaune.';
    return d.valide || d.type === 'regle' || d.type === 'cine' ? ' Ensuite, touche le bouton jaune.' : '';
  }
  function carte(nouveau) {
    toutArreter(); jeu.d = null;
    var prochain = -1;
    acts.forEach(function (a, i) { if (prochain < 0 && !estFait(a)) prochain = i; });
    $('#ateliers').innerHTML = acts.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
      return '<button type="button" class="atelier ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') +
        ' aria-label="' + (i + 1) + '. ' + esc(a.nom) + (fait ? ' (réussi)' : etat === 'ferme' ? ' (fermé : termine d\'abord l\'atelier d\'avant)' : '') + '">' +
        '<span class="vignette">' + vue(a.dessin) + '</span><b>' + F.html(a.nom) + '</b><i class="etat">' + (fait ? signe('coche') : etat === 'ferme' ? signe('cadenas') : '<em>' + (i + 1) + '</em>') + '</i></button>';
    }).join('');
    $('#compte').textContent = memo.fait[age].length + ' / ' + acts.length;
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    montrer('carte');
    if (age === 4) dire(carteDit());
    var b = $('#ateliers .prochain') || $('#ateliers .atelier:not([disabled])'); if (b) b.focus({ preventScroll: true });
  }
  function lancer(i) {
    toutArreter();
    jeu.i = i; jeu.act = acts[i]; jeu.k = 0; jeu.cine = {}; jeu.fautes = 0;
    jeu.defis = F.defis(age, jeu.act.id, GRAINE ? +GRAINE : Math.floor(Math.random() * 1e6) + 1);
    $('#titre').textContent = jeu.act.nom;
    montrer('jeu');
    monter();
  }
  function points() { $('#pts').innerHTML = jeu.defis.length > 1 ? jeu.defis.map(function (x, k) { return '<i class="' + (k < jeu.k ? 'ok' : k === jeu.k ? 'ici' : '') + '"></i>'; }).join('') : ''; $('#pts').hidden = jeu.defis.length < 2; }
  function ecrire(t, cls) { texte.className = cls || ''; texte.innerHTML = F.html(t); }
  function humeur(h) { $('#tete').innerHTML = ic(D.image('tete:' + h), '0 0 100 104'); }
  function monter() {
    arreterEcrans();
    var d = jeu.defis[jeu.k];
    jeu.d = d; jeu.S = F.init(d); jeu.fini = false; jeu.voix = d.t;
    points(); ecrire(d.t); humeur('dit');
    scene.className = 't-' + d.type + (d.options && d.options[0] && d.options[0].txt ? ' q-texte' : '') + (d.etape ? ' e-' + d.etape : '');
    T[d.type].monter(d, jeu.S);
    caler();
    dire(d.t + modeDit(d));
  }
  function cleDe(e) { return e && e.getAttribute ? (e.getAttribute('data-a') || '') + '|' + (e.getAttribute('data-i') || '') : ''; }
  function garderFocus(f) {                                // refaire un bout d'écran sans perdre le clavier
    var c = cleDe(document.activeElement), dans = document.activeElement && (scene.contains(document.activeElement) || bas.contains(document.activeElement));
    f(); caler();
    if (!dans) return;
    var e = $$('[data-a]', scene).concat($$('[data-a]', bas)).filter(function (x) { return cleDe(x) === c && !x.disabled; })[0] || $('[data-a]:not([disabled])', scene) || $('[data-a]:not([disabled])', bas);
    if (e) e.focus({ preventScroll: true });
  }
  var SUITE = ' Touche le bouton rouge pour continuer.';
  function suivant() { jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }
  function gagne(mot, garde) {
    var d = jeu.d;
    jeu.fini = true; sons.oui(); humeur('joie');
    ecrire(mot || 'Bravo !', 'bravo'); jeu.voix = mot || 'Bravo !';
    var r = scene.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 3, 16);
    if (d.film && !garde) {
      arreterEcrans();
      scene.className = 'prime';
      scene.innerHTML = '<div class="zone"><div class="rang" data-n="1"><div class="img sujet"></div></div></div>';
      caler();
      jeu.sujet = ecran($('.sujet', scene), d.film);
    }
    $$('[data-a]', scene).forEach(function (b) { if (!b.classList.contains('lire')) b.disabled = true; });
    bas.innerHTML = btn('suite', 'suite', jeu.k < jeu.defis.length - 1 ? 'Continuer' : 'Terminer', '');
    $('[data-a="suite"]', bas).focus({ preventScroll: true });
    dire((mot || 'Bravo !') + (age === 4 ? SUITE : ''), null, 900);
  }
  function oups(aide) { if (jeu.d && jeu.d.type !== 'studio' && !F.juge(jeu.d, jeu.S).vide) jeu.fautes++; sons.oups(); humeur('oups'); ecrire(aide, 'aide'); dire(aide, null, 450); }
  function consigne() { if (texte.className === 'aide') { ecrire(jeu.d.t); humeur('dit'); } }

  /* ───────── les contrôleurs ───────── */
  var T = {};

  /* ordonner : des cases à remplir avec les images de la réserve */
  T.suite = {
    cible: function (S) { return S.cible != null && S.cases[S.cible] === -1 ? S.cible : S.cases.indexOf(-1); },
    html: function (d, S) {
      var cible = T.suite.cible(S);
      return '<div class="zone haut"><div class="rang bande" data-n="' + d.attendu.length + '">' + d.attendu.map(function (k, i) {
        var c = S.cases[i], num = '<b class="num">' + (i + 1) + '</b>';
        if (c === 'F') return '<div class="img fixe">' + vue(k) + num + '</div>';
        if (c < 0) return bouton('case', i, num, 'img vide' + (i === cible ? ' cible' : ''), 'Case ' + (i + 1) + ', vide');
        return bouton('ote', i, vue(d.palette[c]) + num, 'img pose', 'Case ' + (i + 1) + ' : reprendre cette image');
      }).join('') + '</div></div><div class="zone choix"><div class="rang reserve" data-n="' + d.palette.length + '">' + d.palette.map(function (k, j) {
        var parti = S.cases.indexOf(j) >= 0;
        return bouton('pal', j, vue(k), 'img' + (parti ? ' parti' : ''), 'Image ' + 'ABCDEFGH'.charAt(j), parti ? ' disabled' : '');
      }).join('') + '</div></div>';
    },
    monter: function (d, S) { scene.innerHTML = T.suite.html(d, S); bas.innerHTML = verifier(); T.suite.pret(S); },
    pret: function (S) { $('[data-a="ok"]', bas).disabled = S.cases.indexOf(-1) >= 0; },
    refaire: function () { garderFocus(function () { scene.innerHTML = T.suite.html(jeu.d, jeu.S); T.suite.pret(jeu.S); }); },
    agir: function (a, i, el, d, S) {
      var c;
      if (a === 'pal') { c = T.suite.cible(S); if (c < 0) return; S.cases[c] = +i; S.cible = null; sons.pose(); T.suite.refaire(); if (S.cases.indexOf(-1) < 0) $('[data-a="ok"]', bas).focus({ preventScroll: true }); }
      else if (a === 'case') { S.cible = +i; sons.tic(); T.suite.refaire(); }
      else if (a === 'ote') { S.cases[+i] = -1; S.cible = +i; sons.prend(); T.suite.refaire(); }
      else if (a === 'ok') {
        var r = F.juge(d, S);
        if (r.ok) { gagne(r.mot); return; }
        oups(r.aide);
        (r.mal || []).forEach(function (m) { secoue($('.bande [data-i="' + m + '"]', scene)); });
        if (r.mal && r.mal.length) { jeu.fini = true; plusTard(function () { jeu.fini = false; r.mal.forEach(function (m) { S.cases[m] = -1; }); T.suite.refaire(); }, 700); }
      }
    }
  };

  /* choisir : un sujet à regarder, des réponses à toucher */
  function optionHtml(o, k, S) {
    var cls = 'opt', dedans, nom = o.nom;
    if (o.img) { cls += ' img'; dedans = vue(o.img); nom = nom || 'Image ' + (k + 1); }
    else if (o.film) { cls += ' img'; dedans = ''; }
    else if (o.son) { cls += ' img sonore'; dedans = memo.muet ? vue(F.cles(F.SONS[o.son].film, 8)[2]) : signe('son') + '<b class="num">' + (k + 1) + '</b>'; nom = 'Bruit ' + (k + 1); }
    else { cls += ' txt'; dedans = '<span>' + F.html(o.txt) + '</span>'; }
    return bouton('opt', k, dedans, cls + (S.c === k ? ' choisi' : ''), nom, ' aria-pressed="' + (S.c === k) + '"');
  }
  T.choix = {
    monter: function (d, S) {
      var su = d.sujet, h = '', court = d.options.every(function (o) { return o.txt && o.txt.length < 4; }), texte = d.options[0].txt && !court;
      if (su) {
        h += '<div class="zone haut">';
        if (su.bande) h += '<div class="rang bande' + (su.boucle ? ' boucle' : '') + '" data-n="' + su.bande.length + '">' + su.bande.map(function (k, i) { return '<div class="img ' + (k ? 'fixe' : 'vide cible trou') + '">' + (k ? vue(k) : '<b class="point">?</b>') + '<b class="num">' + (i + 1) + '</b></div>'; }).join('') + '</div>' + (su.boucle ? '<p class="legende">' + signe('boucle') + '<span>La bande tourne en boucle</span></p>' : '');
        else if (su.thauma) h += '<div class="rang" data-n="1"><div class="img disque" id="disque">' + vue(su.thauma) + '</div></div>';
        else h += '<div class="rang" data-n="1"><div class="img sujet">' + (su.img ? vue(su.img) : '') + '</div></div>';
        h += '</div>';
      }
      h += '<div class="zone choix">' + (texte ? '<div class="textes">' : '<div class="rang options" data-n="' + d.options.length + '"' + (court ? ' data-ratio="1.25"' : '') + '>') + d.options.map(function (o, k) { return optionHtml(o, k, S); }).join('') + '</div></div>';
      scene.innerHTML = h;
      bas.innerHTML = d.valide ? verifier(d.valide, d.tourne ? 'boucle' : 'coche') : '';
      if (su && su.lecteur) jeu.sujet = ecran($('.sujet', scene), su.lecteur);
      d.options.forEach(function (o, k) { if (o.film) ecran($('[data-i="' + k + '"]', scene), o.film, { sansBouton: true }); });
    },
    agir: function (a, i, el, d, S) {
      var o, r;
      if (a === 'opt') {
        o = d.options[+i]; S.c = +i;
        if (!d.valide) {
          r = F.juge(d, S);
          if (r.ok) { el.classList.add('juste'); gagne(r.mot, !d.film); T.choix.film(d); }
          else { secoue(el); el.classList.add('faux'); el.disabled = true; oups(r.aide); var s = $('.opt:not([disabled])', scene); if (s) s.focus({ preventScroll: true }); }
          return;
        }
        consigne();
        $$('.opt', scene).forEach(function (b) { var oui = b === el; b.classList.toggle('choisi', oui); b.setAttribute('aria-pressed', oui); });
        if (o.son) { chut(); couperSons(); bruits[o.son](); pop(el); }
        else if (o.ips && jeu.sujet) { jeu.sujet.changer(F.clesDe(d.sujet.lecteur, o.ips), o.ips); sons.tic(); if (!jeu.sujet.L.joue && !CALME.matches) jeu.sujet.L.lire(); }
        else if (o.film) { sons.tic(); jeu.ecrans.forEach(function (e) { if (e.hote === el) { if (!e.L.joue) e.L.lire(); } else if (CALME.matches) e.L.pause(); }); }
        else sons.tic();
      } else if (a === 'ok') {
        r = F.juge(d, S);
        if (r.vide) { oups(r.aide); return; }
        if (d.tourne) { T.choix.tourne(d, S, r); return; }
        if (r.ok) { $$('.opt', scene)[S.c].classList.add('juste'); gagne(r.mot, !d.film); T.choix.film(d); }
        else { secoue($$('.opt', scene)[S.c]); oups(r.aide); }
      }
    },
    film: function () { /* le film de récompense est monté par gagne() */ },
    tourne: function (d, S, r) {                         // le disque tourne : les deux faces alternent, puis l'œil les mélange
      var el = $('#disque'), a = d.sujet.thauma, b = d.options[S.c].img, faces = [a, b], k = 0, mele = a + '+' + b.slice(3);
      function fin() {
        el.classList.remove('tourne'); el.innerHTML = vue(mele); el.classList.add('mele');
        if (r.ok) { gagne(r.mot, true); return; }
        oups(r.aide);
        plusTard(function () { jeu.fini = false; el.classList.remove('mele'); el.innerHTML = vue(a); }, 1600);
      }
      jeu.fini = true; sons.roule();
      if (CALME.matches || PRESSE) { fin(); return; }
      el.classList.add('tourne');
      (function pas() { k++; el.firstChild.outerHTML = vue(faces[k % 2]); if (k < 9) plusTard(pas, 130); else plusTard(fin, 130); })();
    }
  };

  /* régler : des boutons à choisir, un aperçu qui change tout de suite */
  function clesApercu(d, S) {
    var A = d.apercu, r = [], i;
    if (A.cles) return A.cles;
    for (i = 0; i < A.n; i++) r.push(A.prefixe + ':' + S.v.join(A.sep) + (A.n > 1 ? '@' + Math.round(1000 * i / A.n) : ''));
    return r;
  }
  function ipsApercu(d, S) { return d.apercu.ipsDe ? d.apercu.ipsDe[S.v[0]] : d.apercu.ips || 12; }
  T.regle = {
    monter: function (d, S) {
      scene.innerHTML = '<div class="zone haut"><div class="rang" data-n="1"><div class="img sujet"></div></div></div><div class="zone choix"><div class="reglages">' + d.reglages.map(function (R, k) {
        return '<div class="reglage" data-k="' + k + '" role="group" aria-label="' + esc(R.nom) + '"><span class="nom">' + F.html(R.nom) + '</span><span class="ops rang" data-n="' + R.options.length + '">' + R.options.map(function (o, v) {
          return bouton('reg', k + '-' + v, vue(o.img), 'img op' + (S.v[k] === v ? ' choisi' : ''), R.nom + ' : ' + o.nom, ' aria-pressed="' + (S.v[k] === v) + '"');
        }).join('') + '</span></div>';
      }).join('') + '</div></div>';
      bas.innerHTML = verifier();
      jeu.sujet = ecran($('.sujet', scene), { cles: clesApercu(d, S), ips: ipsApercu(d, S) });
    },
    agir: function (a, i, el, d, S) {
      if (a === 'reg') {
        var p = i.split('-'), k = +p[0], v = +p[1];
        consigne(); S.v[k] = v; sons.tic();
        $$('.reglage[data-k="' + k + '"] .op', scene).forEach(function (b, j) { b.classList.toggle('choisi', j === v); b.setAttribute('aria-pressed', j === v); });
        jeu.sujet.changer(clesApercu(d, S), ipsApercu(d, S));
      } else if (a === 'ok') {
        var r = F.juge(d, S);
        if (r.ok) { gagne(r.mot, true); return; }
        oups(r.aide); r.mal.forEach(function (m) { secoue($('.reglage[data-k="' + m + '"]', scene)); });
      }
    }
  };

  /* marquer : des images à cocher (poses clés), ou une ligne de temps où poser les bruits */
  T.marque = {
    cellules: function (d, S) {
      return d.cases.map(function (k, i) {
        var m = '', dit = [];
        d.pistes.forEach(function (P, p) { if (S.m[p][i]) { m += '<i class="marque p' + p + (d.synchro ? '' : ' cle') + '">' + signe(d.synchro ? 'note' : 'coche') + '</i>'; dit.push(P.nom); } });
        return bouton('cel', i, vue(k) + '<b class="num">' + (i + 1) + '</b>' + m, 'img cellule' + (m ? ' marquee' : ''), 'Image ' + (i + 1) + (dit.length ? ' : ' + dit.join(', ') : ''), ' aria-pressed="' + !!m + '"');
      }).join('');
    },
    monter: function (d, S) {
      scene.innerHTML = (d.synchro ? '<div class="zone haut"><div class="rang" data-n="1"><div class="img sujet"></div></div></div>' : '') +
        '<div class="zone choix"><div class="rang cellules" data-n="' + d.cases.length + '">' + T.marque.cellules(d, S) + '</div></div>';
      bas.innerHTML = (d.pistes.length > 1 ? '<span class="pistes" role="group" aria-label="Quel bruit poser ?">' + d.pistes.map(function (P, p) { return bouton('piste', p, '<i class="marque p' + p + '">' + signe('note') + '</i><span>' + P.nom + '</span>', 'btn clair piste' + (S.p === p ? ' choisi' : ''), 'Poser des ' + P.nom, ' aria-pressed="' + (S.p === p) + '"'); }).join('') + '</span>' : '') +
        (d.synchro ? btn('ecoute', 'lire', 'Écouter', 'clair') : '') + verifier();
      if (d.synchro) jeu.sujet = ecran($('.sujet', scene), { cles: d.cases, ips: d.ips }, { auto: false, sansBouton: true, surPassage: function (i) {
        $$('.cellule', scene).forEach(function (c, j) { c.classList.toggle('ici', j === i); });
        d.pistes.forEach(function (P, p) { if (jeu.S.m[p][i]) bruits[P.id](); });
      }, surEtat: function (j) { var b = $('[data-a="ecoute"]', bas); if (b) { b.innerHTML = signe(j ? 'pause' : 'lire') + '<span>' + (j ? 'Pause' : 'Écouter') + '</span>'; } if (!j) $$('.cellule.ici', scene).forEach(function (c) { c.classList.remove('ici'); }); } });
    },
    agir: function (a, i, el, d, S) {
      if (a === 'cel') {
        consigne(); S.m[S.p][+i] = !S.m[S.p][+i];
        chut();
        if (S.m[S.p][+i]) bruits[d.pistes[S.p].id](); else sons.prend();
        garderFocus(function () { $('.cellules', scene).innerHTML = T.marque.cellules(d, S); });
      } else if (a === 'piste') {
        S.p = +i; sons.tic(); $$('.piste', bas).forEach(function (b, p) { b.classList.toggle('choisi', p === S.p); b.setAttribute('aria-pressed', p === S.p); });
      } else if (a === 'ecoute') { chut(); jeu.sujet.basculer(); }
      else if (a === 'ok') {
        var r = F.juge(d, S);
        if (jeu.sujet) jeu.sujet.L.pause();
        if (r.ok) {
          gagne(r.mot, d.synchro);
          if (d.synchro && !CALME.matches) { jeu.sujet.L.aller(0); jeu.sujet.L.lire(); }
          if (d.synchro) bas.insertAdjacentHTML('afterbegin', btn('ecoute', 'lire', 'Écouter', 'clair'));
          return;
        }
        oups(r.aide);
        r.mal.forEach(function (m) { secoue($$('.cellule', scene)[m[1]]); });
        if (r.mal.length) { jeu.fini = true; plusTard(function () { jeu.fini = false; r.mal.forEach(function (m) { S.m[m[0]][m[1]] = false; }); garderFocus(function () { $('.cellules', scene).innerHTML = T.marque.cellules(d, S); }); }, 700); }
      }
    }
  };

  /* placer : sur un quadrillage, le mobile de chaque image libre se tire du doigt, ou avance carreau par carreau */
  T.place = {
    monter: function (d, S) {
      scene.innerHTML = '<div class="zone"><div class="rang" data-n="1"><div class="img quadrille" tabindex="0" role="application" aria-label="Le quadrillage. Tire le dessin avec le doigt. Au clavier : ' + (d.sens === 'v' ? 'haut et bas pour le déplacer, gauche et droite' : 'gauche et droite pour le déplacer, haut et bas') + ' pour changer d\'image."></div></div></div>';
      bas.innerHTML = '<span class="pas" role="group" aria-label="Déplacer d\'un carreau">' + bouton('moins', '', '−', 'pastille', d.sens === 'v' ? 'Un carreau plus bas' : 'Un carreau en arrière') + '<b aria-live="polite"></b>' + bouton('davantage', '', '+', 'pastille', d.sens === 'v' ? 'Un carreau plus haut' : 'Un carreau en avant') + '</span>' + btn('essai', 'lire', 'Essayer', 'clair') + verifier();
      jeu.sujet = null; T.place.peindre(d, S); T.place.gestes(d, S);
    },
    peindre: function (d, S, mal) {
      var q = $('.quadrille', scene); if (!q) return;
      q.innerHTML = vue(F.quadrille(d, S, mal));
      $('.pas b', bas).textContent = S.v[d.libres[S.p]];
    },
    arret: function (d, S) { if (jeu.sujet) { jeu.sujet.L.pause(); jeu.ecrans = []; jeu.sujet = null; T.place.peindre(d, S); $('[data-a="essai"] span', bas).textContent = 'Essayer'; } },
    mettre: function (d, S, v) { var k = d.libres[S.p]; v = Math.max(0, Math.min(d.max, v)); if (v === S.v[k]) return; S.v[k] = v; sons.tic(); T.place.peindre(d, S); },
    gestes: function (d, S) {
      var q = $('.quadrille', scene), doigt = null, n = d.bon.length, a = D.endroit(d.sens, d.max, n, 0, 0), b = D.endroit(d.sens, d.max, n, n - 1, d.max), axe = d.sens === 'v' ? 1 : 0;
      function point(ev) { var r = q.getBoundingClientRect(); return [(ev.clientX - r.left) / r.width * 160, (ev.clientY - r.top) / r.height * 120]; }
      function valeur(p) { return Math.round((p[axe] - a[axe]) / (b[axe] - a[axe]) * d.max); }
      // sans cela, Chrome prend un glissé rapide pour un défilement, et avale l'appui suivant sur un bouton
      q.addEventListener('touchstart', function (ev) { if (ev.cancelable) ev.preventDefault(); }, { passive: false });
      q.addEventListener('pointerdown', function (ev) {
        if (jeu.fini || doigt !== null || ev.pointerType === 'mouse' && ev.button !== 0) return;
        audio(); T.place.arret(d, S);
        var p = point(ev), k = (p[1 - axe] - a[1 - axe]) / (b[1 - axe] - a[1 - axe]) * (n - 1), m = 0;
        d.libres.forEach(function (l, i) { if (Math.abs(l - k) < Math.abs(d.libres[m] - k)) m = i; });
        if (Math.abs(d.libres[m] - k) > 1.2) return;                       // loin des images libres : on ne bouge rien
        doigt = ev.pointerId; try { q.setPointerCapture(doigt); } catch (e) { /* tant pis */ }
        S.p = m; sons.prend(); T.place.peindre(d, S); T.place.mettre(d, S, valeur(p));
      });
      q.addEventListener('pointermove', function (ev) { if (ev.pointerId === doigt && !jeu.fini) T.place.mettre(d, S, valeur(point(ev))); });
      function fin(ev) { if (ev.pointerId === doigt) { doigt = null; sons.pose(); } }
      q.addEventListener('pointerup', fin); q.addEventListener('pointercancel', fin);
      q.addEventListener('keydown', function (ev) {
        var s = { ArrowUp: 1, ArrowDown: -1, ArrowRight: 1, ArrowLeft: -1 }[ev.key], haut = /Up|Down/.test(ev.key);
        if (!s || jeu.fini) return;
        ev.preventDefault(); audio(); T.place.arret(d, S);
        if (haut === (d.sens === 'v')) T.place.mettre(d, S, S.v[d.libres[S.p]] + s);
        else { S.p = (S.p + (haut ? -s : s) + d.libres.length) % d.libres.length; sons.tic(); T.place.peindre(d, S); }
      });
    },
    agir: function (a, i, el, d, S) {
      var c, q = $('.quadrille', scene), L, joue = !!jeu.sujet;
      T.place.arret(d, S);
      if (a === 'moins' || a === 'davantage') T.place.mettre(d, S, S.v[d.libres[S.p]] + (a === 'moins' ? -1 : 1));
      else if (a === 'essai') {                                            // le film tel que l'enfant l'a placé, en boucle
        if (joue) return;
        c = F.mobiles(d, S.v); $('span', el).textContent = 'Arrêter';
        L = new Lecteur({ n: c.length, ips: d.film.ips, boucle: true, surImage: function (k) { q.innerHTML = vue(c[k]); } });
        jeu.sujet = { L: L }; jeu.ecrans.push({ L: L, hote: q }); L.lire();
      } else if (a === 'ok') {
        var r = F.juge(d, S);
        if (r.ok) { gagne(r.mot); return; }
        oups(r.aide); S.p = d.libres.indexOf(r.mal[0]); T.place.peindre(d, S, r.mal); secoue(q);
      }
    }
  };

  /* la séance de cinéma : l'enfant compose son film, puis le regarde */
  T.cine = {
    cles: function (action, decor) { return F.clesDe({ f: 'cine:' + decor + ':' + action, duree: 2, ips: 12 }); },
    monter: function (d) {
      var C = jeu.cine, h;
      if (d.etape === 'projection') {
        scene.innerHTML = '<div class="zone"><div class="rang" data-n="1"><div class="img sujet salle"></div></div></div>';
        bas.innerHTML = btn('ok', 'lire', 'Action !', 'or');
        jeu.sujet = ecran($('.sujet', scene), { cles: T.cine.cles(C.action || 'saute', C.decor || 'pre'), ips: 12 }, { auto: false, sansBouton: true, surImage: function () {
          if (jeu.sujet && jeu.sujet.L.tours >= 3 && !jeu.fini) { jeu.sujet.L.pause(); T.cine.fin(); }
        } });
        return;
      }
      h = '<div class="zone choix"><div class="rang options" data-n="3">' + d.options.map(function (o, k) {
        var dedans = d.etape === 'decor' ? vue('lieu:' + o) : d.etape === 'musique' ? signe('note') + '<b class="num">' + (k + 1) + '</b>' : '';
        return bouton('opt', k, dedans, 'opt img' + (d.etape === 'musique' ? ' sonore' : ''), d.noms[k], ' aria-pressed="false"');
      }).join('') + '</div></div>';
      scene.innerHTML = h;
      bas.innerHTML = verifier(d.etape === 'musique' ? 'C\'est celle-là' : 'Je choisis');
      if (d.etape === 'action') d.options.forEach(function (o, k) { ecran($('[data-i="' + k + '"]', scene), { cles: T.cine.cles(o, C.decor || 'pre'), ips: 12 }, { sansBouton: true }); });
    },
    fin: function () {
      jeu.fini = true; couperSons();
      ecrire('Quel beau film ! Bravo, c\'est toi qui l\'as fait.', 'bravo'); humeur('joie'); sons.clap();
      bas.innerHTML = btn('ok', 'lire', 'Revoir', 'clair') + btn('suite', 'suite', 'Terminer', '');
      $('[data-a="suite"]', bas).focus({ preventScroll: true });
      dire('Quel beau film ! Bravo, c\'est toi qui l\'as fait.' + SUITE + ' Pour le revoir, touche le bouton blanc.', null, 300);
    },
    agir: function (a, i, el, d, S) {
      var C = jeu.cine;
      if (a === 'opt') {
        consigne(); S.c = +i;
        $$('.opt', scene).forEach(function (b) { var oui = b === el; b.classList.toggle('choisi', oui); b.setAttribute('aria-pressed', oui); });
        if (d.etape === 'musique') { couperSons(); pop(el); dire(d.noms[S.c], function () { couperSons(); air(d.options[S.c], 1); }); return; }
        else { sons.tic(); if (d.etape === 'action') jeu.ecrans.forEach(function (e) { if (e.hote === el) { if (!e.L.joue) e.L.lire(); } else if (CALME.matches) e.L.pause(); }); }
        dire(d.noms[S.c]);
      } else if (a === 'ok') {
        if (d.etape === 'projection') {
          jeu.fini = false; chut(); couperSons(); sons.clap(); ecrire('Silence, on tourne !');
          jeu.sujet.L.pause(); jeu.sujet.L.aller(0); jeu.sujet.L.lire(); air(C.musique || 'gai', 3);
          bas.innerHTML = '';
          if (PRESSE) plusTard(function () { jeu.sujet.L.pause(); T.cine.fin(); }, 30);
          return;
        }
        var r = F.juge(d, S);
        if (!r.ok) { oups(r.aide); return; }
        C[d.etape] = d.options[S.c]; chut(); couperSons(); sons.plop();
        suivant();
      }
    }
  };

  /* mon studio : la table lumineuse */
  var A = null;                                           // l'atelier en cours : { images, i, outil, couleur, tampon, pelure, ips, case, vu, joue }
  function filmVide() { return { images: [[]], i: 0, outil: 'crayon', couleur: 0, tampon: 'grigri', pelure: true, ips: 6, place: -1, vu: false, cx: 160, cy: 120, bas: false, panneau: false, sale: false }; }
  T.studio = {
    monter: function () {
      if (!A) A = filmVide();
      A.panneau = false;
      scene.innerHTML = '<div class="zone table"><div class="rang" data-n="1"><div class="img feuille" id="feuille" tabindex="0" role="application" aria-label="La table lumineuse. Au doigt ou à la souris : dessine. Au clavier : les flèches déplacent la croix, Espace pose le tampon ou baisse et lève le crayon."></div></div></div>' +
        '<div class="zone outils"><div id="outils"></div><div id="pellicule"></div></div><div id="panneau" hidden></div>';
      bas.innerHTML = btn('films', 'films', 'Mes films', 'clair') + btn('garde', 'garde', 'Garder', 'clair') + btn('fini', 'coche', 'J\'ai fini', 'or');
      T.studio.outils(); T.studio.pellicule(); T.studio.peindre();
      T.studio.gestes();
    },
    outils: function () {
      var h = '<div class="groupe" role="group" aria-label="Crayons">' + D.ENCRES.map(function (c, k) { return bouton('encre', k, '<i style="background:' + c + '"></i>', 'pastille' + (A.outil === 'crayon' && A.couleur === k ? ' choisi' : ''), 'Crayon ' + ['bleu nuit', 'rouge', 'bleu', 'vert', 'orange'][k], ' aria-pressed="' + (A.outil === 'crayon' && A.couleur === k) + '"'); }).join('') + '</div>';
      h += '<div class="groupe" role="group" aria-label="Tampons">' + D.TAMPONS.map(function (t) { return bouton('tampon', t, ic(D.tampon(t, 20, t === 'grigri' ? 16 : 20), '0 0 40 40'), 'pastille' + (A.outil === 'tampon' && A.tampon === t ? ' choisi' : ''), 'Tampon ' + { grigri: 'Grigri', balle: 'balle', etoile: 'étoile', coeur: 'cœur', oiseau: 'oiseau' }[t], ' aria-pressed="' + (A.outil === 'tampon' && A.tampon === t) + '"'); }).join('') + '</div>';
      h += '<div class="groupe">' + bouton('annule', '', signe('retour'), 'pastille', 'Annuler le dernier trait') + bouton('efface', '', signe('poubelle'), 'pastille', 'Effacer cette image') +
        bouton('pelure', '', signe('oignon'), 'pastille' + (A.pelure ? ' choisi' : ''), 'Pelure d\'oignon : voir l\'image d\'avant en transparence', ' aria-pressed="' + A.pelure + '"') +
        bouton('lit', '', signe(A.joue ? 'pause' : 'lire'), 'pastille lecture', A.joue ? 'Arrêter le film' : 'Lire le film en boucle') +
        bouton('ips', '', '<b>' + A.ips + '</b><small>par s</small>', 'pastille cadence', 'Cadence : ' + A.ips + ' images par seconde. Toucher pour changer.') + '</div>';
      $('#outils').innerHTML = h;
    },
    pellicule: function () {
      var plein = A.images.length >= F.MAX_IMAGES;
      $('#pellicule').innerHTML = '<div class="vues" role="group" aria-label="Les images du film">' + A.images.map(function (im, k) { return bouton('va', k, ic(D.libre(im)) + '<b class="num">' + (k + 1) + '</b>', 'vuette' + (k === A.i ? ' choisi' : ''), 'Image ' + (k + 1), ' aria-pressed="' + (k === A.i) + '"'); }).join('') + '</div>' +
        '<div class="groupe">' + bouton('plus', '', signe('plus'), 'pastille', 'Ajouter une image vide', plein ? ' disabled' : '') + bouton('copie', '', signe('copie'), 'pastille', 'Ajouter une copie de cette image', plein ? ' disabled' : '') + bouton('ote', '', signe('poubelle') , 'pastille retire', 'Retirer cette image du film', A.images.length < 2 ? ' disabled' : '') + '</div>';
    },
    peindre: function (trait) {
      var f = $('#feuille'); if (!f) return;
      var av = A.pelure && !A.joue && A.i > 0 ? D.libre(A.images[A.i - 1], true) : '';
      var croix = document.activeElement === f && !A.joue ? '<path d="M' + (A.cx / 2 - 5) + ' ' + A.cy / 2 + 'h10M' + A.cx / 2 + ' ' + (A.cy / 2 - 5) + 'v10" stroke="#e8505b" stroke-width="1.5" fill="none"/>' + (A.bas ? '<circle cx="' + A.cx / 2 + '" cy="' + A.cy / 2 + '" r="3" fill="none" stroke="#e8505b"/>' : '') : '';
      f.innerHTML = ic(av + D.libre(A.images[A.i]) + (trait ? D.libre([trait]) : '') + croix);
    },
    ajoute: function (e) { var im = A.images[A.i]; if (im.length >= 60) { ecrire('Cette image est bien remplie ! Passe à l\'image suivante.', 'aide'); return false; } im.push(e); A.sale = true; return true; },
    point: function (ev) { var r = $('#feuille').getBoundingClientRect(); return [Math.max(0, Math.min(320, Math.round((ev.clientX - r.left) / r.width * 320))), Math.max(0, Math.min(240, Math.round((ev.clientY - r.top) / r.height * 240)))]; },
    gestes: function () {
      var f = $('#feuille'), trait = null, doigt = null;
      f.addEventListener('pointerdown', function (ev) {
        if (A.joue || doigt !== null || (ev.pointerType === 'mouse' && ev.button !== 0)) return;
        audio(); ev.preventDefault();
        var p = T.studio.point(ev);
        if (A.outil === 'tampon') { if (T.studio.ajoute({ t: 't', k: A.tampon, x: p[0], y: p[1] })) { sons.pose(); T.studio.peindre(); T.studio.vignette(); } return; }
        doigt = ev.pointerId; try { f.setPointerCapture(doigt); } catch (e) { /* tant pis */ }
        trait = { c: A.couleur, w: 2.5, p: p };
        T.studio.peindre(trait);
      });
      f.addEventListener('pointermove', function (ev) {
        if (ev.pointerId !== doigt || !trait) return;
        var p = T.studio.point(ev), n = trait.p.length;
        if (Math.abs(p[0] - trait.p[n - 2]) + Math.abs(p[1] - trait.p[n - 1]) < 3 || n >= 400) return;
        trait.p.push(p[0], p[1]); T.studio.peindre(trait);
      });
      function fin(ev) { if (ev.pointerId !== doigt) return; doigt = null; if (trait && T.studio.ajoute(trait)) { T.studio.vignette(); } trait = null; T.studio.peindre(); }
      f.addEventListener('pointerup', fin); f.addEventListener('pointercancel', fin);
      f.addEventListener('focus', function () { T.studio.peindre(); }); f.addEventListener('blur', function () { A.bas = false; T.studio.peindre(); });
      f.addEventListener('keydown', function (ev) {
        var pas = ev.shiftKey ? 24 : 8, d = { ArrowLeft: [-pas, 0], ArrowRight: [pas, 0], ArrowUp: [0, -pas], ArrowDown: [0, pas] }[ev.key], im = A.images[A.i], e;
        if (A.joue) return;
        if (d) {
          ev.preventDefault();
          A.cx = Math.max(0, Math.min(320, A.cx + d[0])); A.cy = Math.max(0, Math.min(240, A.cy + d[1]));
          if (A.bas && A.outil === 'crayon') { e = im[im.length - 1]; if (e && e.p && e.p.length < 400) e.p.push(A.cx, A.cy); T.studio.vignette(); }
          T.studio.peindre();
        } else if (ev.key === ' ' || ev.key === 'Enter') {
          ev.preventDefault(); audio();
          if (A.outil === 'tampon') { if (T.studio.ajoute({ t: 't', k: A.tampon, x: A.cx, y: A.cy })) sons.pose(); }
          else if (!A.bas) { if (T.studio.ajoute({ c: A.couleur, w: 2.5, p: [A.cx, A.cy] })) { A.bas = true; sons.tic(); } }
          else { A.bas = false; sons.tic(); }
          T.studio.peindre(); T.studio.vignette();
        }
      });
    },
    vignette: function () { var v = $$('.vuette', scene)[A.i]; if (v) v.firstChild.outerHTML = ic(D.libre(A.images[A.i])); },
    arret: function () { if (jeu.sujet) { jeu.sujet.pause(); jeu.sujet = null; } if (A.joue) { A.joue = false; garderFocus(T.studio.outils); T.studio.peindre(); } },
    lecture: function () {
      if (A.joue) { T.studio.arret(); return; }
      if (A.images.length < 2) { oups('Il faut au moins deux images pour faire un film. Touche le plus pour ajouter une image.'); return; }
      A.joue = true; A.vu = true; A.bas = false; garderFocus(T.studio.outils);
      var f = $('#feuille'), L = new Lecteur({ n: A.images.length, ips: A.ips, boucle: true, surImage: function (i) { f.innerHTML = ic(D.libre(A.images[i])); $$('.vuette', scene).forEach(function (v, k) { v.classList.toggle('ici', k === i); }); } });
      jeu.sujet = L; jeu.ecrans.push({ L: L, hote: f }); L.lire();
    },
    panneau: function () {
      var p = $('#panneau'); A.panneau = true; T.studio.arret();
      p.innerHTML = '<div class="boite" role="dialog" aria-label="Mes films"><h3>Mes films</h3><div class="etagere">' + (memo.films.length ? memo.films.map(function (f, k) {
        return '<div class="bobine' + (k === A.place ? ' ici' : '') + '">' + bouton('ouvre', k, ic(D.libre(f.images[0])) + '<b class="num">' + (k + 1) + '</b>', 'img', 'Ouvrir le film ' + (k + 1) + ' (' + f.images.length + ' images)') + bouton('jette', k, signe('poubelle'), 'pastille retire', 'Supprimer le film ' + (k + 1)) + '</div>';
      }).join('') : '<p>Ta boîte à films est vide. Dessine un film, puis touche Garder.</p>') + '</div><div class="suite">' + btn('neuf', 'plus', 'Nouveau film', 'clair') + btn('ferme', 'coche', 'Fermer', '') + '</div></div>';
      p.hidden = false;
      $('[data-a="ferme"]', p).focus({ preventScroll: true });
    },
    fermer: function () { A.panneau = false; $('#panneau').hidden = true; var b = $('[data-a="films"]', bas); if (b) b.focus({ preventScroll: true }); },
    tout: function () { T.studio.outils(); T.studio.pellicule(); T.studio.peindre(); },
    agir: function (a, i) {
      var copie;
      if (a !== 'lit' && a !== 'ips' && a !== 'fini' && a !== 'garde') T.studio.arret();
      consigne();
      switch (a) {
        case 'encre': A.outil = 'crayon'; A.couleur = +i; sons.tic(); garderFocus(T.studio.outils); break;
        case 'tampon': A.outil = 'tampon'; A.tampon = i; A.bas = false; sons.tic(); garderFocus(T.studio.outils); break;
        case 'annule': if (A.images[A.i].length) { A.images[A.i].pop(); A.bas = false; A.sale = true; sons.prend(); T.studio.peindre(); T.studio.vignette(); } break;
        case 'efface': if (A.images[A.i].length) { A.images[A.i] = []; A.bas = false; A.sale = true; sons.prend(); T.studio.peindre(); T.studio.vignette(); } break;
        case 'pelure': A.pelure = !A.pelure; sons.tic(); garderFocus(T.studio.outils); T.studio.peindre(); break;
        case 'lit': audio(); T.studio.lecture(); break;
        case 'ips': A.ips = A.ips === 3 ? 6 : A.ips === 6 ? 12 : 3; A.sale = true; sons.tic(); if (A.joue && jeu.sujet) jeu.sujet.cadence(A.ips); garderFocus(T.studio.outils); break;
        case 'va': A.i = +i; A.bas = false; sons.tic(); garderFocus(T.studio.pellicule); T.studio.peindre(); break;
        case 'plus': case 'copie':
          if (A.images.length >= F.MAX_IMAGES) break;
          copie = a === 'copie' ? JSON.parse(JSON.stringify(A.images[A.i])) : [];
          A.images.splice(A.i + 1, 0, copie); A.i++; A.bas = false; A.sale = true; sons.pose(); garderFocus(T.studio.pellicule); T.studio.peindre();
          if (a === 'copie') ecrire('Voilà une copie. Change un petit peu le dessin : c\'est comme ça qu\'on anime !');
          break;
        case 'ote': if (A.images.length > 1) { A.images.splice(A.i, 1); A.i = Math.min(A.i, A.images.length - 1); A.sale = true; sons.prend(); garderFocus(T.studio.pellicule); T.studio.peindre(); } break;
        case 'garde': T.studio.garder(); break;
        case 'films': T.studio.panneau(); break;
        case 'ferme': T.studio.fermer(); break;
        case 'neuf': A = filmVide(); T.studio.fermer(); T.studio.tout(); caler(); ecrire('Une table toute propre pour un nouveau film !'); break;
        case 'ouvre': copie = memo.films[+i]; if (copie) { A = filmVide(); A.images = JSON.parse(JSON.stringify(copie.images)); A.ips = copie.ips; A.place = +i; T.studio.fermer(); T.studio.tout(); ecrire('Voici ton film ' + (+i + 1) + '. Touche Lire pour le regarder.'); } break;
        case 'jette': if (memo.films[+i]) { memo.films.splice(+i, 1); if (A.place === +i) A.place = -1; else if (A.place > +i) A.place--; noter(); sons.prend(); T.studio.panneau(); } break;
        case 'fini':
          if (A.images.length < 2 || !A.vu) { oups(A.images.length < 2 ? 'Ajoute encore au moins une image à ton film, avec le plus.' : 'Regarde d\'abord ton film : touche Lire.'); break; }
          T.studio.arret(); if (A.sale) T.studio.garder(true); feter(); break;
      }
    },
    garder: function (muet) {
      var f = { ips: A.ips, images: JSON.parse(JSON.stringify(A.images)) }, avant = memo.films.slice(), place = A.place;
      if (!A.images.some(function (im) { return im.length; })) { if (!muet) oups('Dessine d\'abord quelque chose !'); return; }
      if (place < 0 && memo.films.length >= F.MAX_FILMS) { if (!muet) oups('Ta boîte à films est pleine. Ouvre Mes films et supprime un film.'); return; }
      if (place >= 0 && memo.films[place]) memo.films[place] = f; else { memo.films.push(f); place = memo.films.length - 1; }
      if (!noter()) { memo.films = avant; if (!muet) oups('Impossible de garder le film sur cet appareil.'); return; }
      A.place = place; A.sale = false;
      if (!muet) { sons.oui(); humeur('joie'); ecrire('Ton film est gardé dans ta boîte à films, à la place ' + (place + 1) + '.', 'bravo'); dire('Ton film est gardé.'); }
    }
  };

  function geste(ev) {
    var el = ev.target.closest && ev.target.closest('[data-a]'); if (!el || el.disabled || !jeu.d) return;
    var a = el.getAttribute('data-a'), i = el.getAttribute('data-i');
    audio();
    if (a === 'suite') { suivant(); return; }
    if (jeu.fini && !(jeu.d.type === 'cine' && a === 'ok') && !(a === 'ecoute')) return;
    T[jeu.d.type].agir(a, i, el, jeu.d, jeu.S);
  }
  scene.addEventListener('click', geste); bas.addEventListener('click', geste);

  /* ───────── la fête à la fin d'une activité ───────── */
  var feteDit = '';
  function feter() {
    toutArreter();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, total = acts.length, raison, suiv = -1;
    if (!deja && !a.libre) { try { if (joueur()) JR.resultat(jeu.fautes <= 3); } catch (e) { /* sans joueur */ } }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    if (!deja) memo.fait[age].push(a.id);
    nb = memo.fait[age].length;
    // toutes les trois activités terminées : un paquet de cartes, une seule fois par palier et par âge
    raison = 'studio-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    acts.forEach(function (x, i) { if (suiv < 0 && !estFait(x)) suiv = i; });
    var tout = nb === total;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + ic(D.image('tete:joie'), '0 0 100 104') + '</div><div class="etoiles" aria-hidden="true">' + [1, 2, 3].map(function () { return '<i>' + ic(D.tampon('etoile', 20, 21), '0 0 40 40') + '</i>'; }).join('') + '</div>' +
      '<h2>' + (tout && !deja ? 'Tout le studio est à toi\u00a0!' : 'Bravo\u00a0!') + '</h2><p>' + (tout && !deja ? 'Tu sais comment on fabrique un dessin animé, image par image.' : 'Atelier réussi\u00a0: ' + F.html(a.nom) + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' ateliers réussis\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suiv >= 0 ? '<button type="button" class="btn" id="suivant">Atelier suivant</button>' : '') + '<button type="button" class="btn clair" id="encore">' + (a.libre ? 'Retourner au studio' : 'Rejouer') + '</button><button type="button" class="btn clair" id="versCarte">Les ateliers</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    feteDit = 'Bravo ! ' + (tout && !deja ? 'Tout le studio est à toi !' : 'Atelier réussi !') + (offert && paquet ? ' Et tu gagnes un paquet de cartes ! Pour l\'ouvrir, touche le bouton jaune.' : '') +
      (age !== 4 ? '' : suiv >= 0 ? ' Pour l\'atelier suivant, touche le bouton rouge.' : ' Pour rejouer, touche un bouton blanc.');
    dire(feteDit, null, 1900);                             // après la fanfare
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suiv); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versCarte').addEventListener('click', function () { audio(); carte(a.id); });
    var b = $('#suivant') || $('#versCarte'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#ateliers').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.atelier'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  function quitter() { if (A && A.sale && jeu.d && jeu.d.type === 'studio') T.studio.garder(true); }
  $('#maison').addEventListener('click', function () { audio(); quitter(); if (document.body.dataset.ecran === 'carte') accueil(); else carte(); });
  function redire() {
    var ici = document.body.dataset.ecran, d = jeu.d;
    audio();
    if (ici === 'carte') return dire(carteDit());
    if (ici === 'fete') return dire(feteDit);
    if (!d || d.type === 'cine' && d.etape === 'projection' && jeu.sujet && jeu.sujet.L.joue) return;     // pendant la projection, on regarde
    couperSons(); if (d.synchro && jeu.sujet) jeu.sujet.L.pause();
    dire(texte.className === 'bravo' ? texte.textContent + (age === 4 ? SUITE : '') : (texte.className ? texte.textContent + (age === 4 && d.type !== 'studio' ? ' ' + d.t : '') : d.t) + modeDit(d));
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () {
    memo.muet = !memo.muet; noter(); majSon();
    if (memo.muet) { chut(); couperSons(); } else { audio(); sons.plop(); }
    if (jeu.d && !jeu.fini && jeu.d.type === 'choix' && jeu.d.options[0].son) $$('.opt', scene).forEach(function (b, k) { var neuf = document.createElement('div'); neuf.innerHTML = optionHtml(jeu.d.options[k], k, jeu.S); if (b.disabled) { neuf.firstChild.disabled = true; neuf.firstChild.className = b.className; } b.parentNode.replaceChild(neuf.firstChild, b); });
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Escape' || document.body.dataset.ecran === 'accueil') return;
    if (A && A.panneau && jeu.d && jeu.d.type === 'studio') { T.studio.fermer(); return; }
    quitter(); if (document.body.dataset.ecran === 'carte') accueil(); else carte();
  });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { quitter(); if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { chut(); couperSons(); jeu.ecrans.forEach(function (e) { if (e.L.joue && e.bouton) e.L.pause(); }); } });

  // l'accueil : un dessin par âge, et Grigri entre les deux
  $('#age4 .dessin').innerHTML = vue('fleur@1000');
  $('#age7 .dessin').innerHTML = vue('app:table');
  $('#accueil .chef').innerHTML = ic(D.image('tete:joie'), '0 0 100 104');
  $('#carte .chef').innerHTML = ic(D.image('tete:dit'), '0 0 100 104');
  majSon();
  accueil();
  if (GRAINE) window.__studio = { jeu: jeu, memo: memo, atelier: function () { return A; } };
})();
