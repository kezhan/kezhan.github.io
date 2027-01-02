// Le carnaval des rythmes : le jeu. Les défis et les juges sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, les sons (Web Audio, tout est fabriqué sur place), la voix, l'horloge, et un contrôleur par sorte
// de défi : T.pulsation (taper avec la musique), T.echo (répéter), T.choix (écouter ou lire, puis choisir),
// T.frappe (jouer une mesure écrite, à une ou deux mains), T.ecrire (dictée, mesure à compléter), T.grille (la boucle).
// L'heure qui compte est celle du son : AudioContext.currentTime, corrigée du retard de la sortie audio. Sans son
// (coupé, ou pas d'audio), l'horloge du navigateur prend le relais et tout ce qui s'entend se voit aussi.
(function () {
  'use strict';
  var R = window.Rythmes, D = window.Dessins, C = D.C, COUL = D.COULEURS;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : tous les chars ouverts (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var ESSAI = /[?&]essai\b/.test(location.search);         // ?essai : montre l'état du jeu aux essais automatiques (window.Carnaval)
  var CLE = 'rythmes-v1', NB = '\u00a0';
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte');

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, paquets: {}, muet: false, boucle: null };
  function connus(t, age) {                // seulement de vrais chars, une fois chacun : une mémoire abîmée ne casse rien
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && R.ACT[age].some(function (a) { return a.id === id; }); vus[id] = 1; return bon; });
  }
  function grilleSaine(g) {
    if (!g || typeof g !== 'object') return null;
    var s = R.grilleVide(), ok = true;
    R.RANGS.forEach(function (r) { if (!Array.isArray(g[r]) || g[r].length !== R.PAS) ok = false; else s[r] = g[r].map(function (x) { return x ? 1 : 0; }); });
    return ok ? s : null;
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet; memo.boucle = grilleSaine(lu.boucle);
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function habit(a) { window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || a, 'F', 'arts'); }   // the common style: letters, corners and inks follow the age
  habit(4);
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= R.ACT[a].length; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0, image = 0;            // tour : change dès qu'on quitte le défi en cours
  function aLHeure(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, ms); minuteries.push(id); return id; }     // une attente musicale : jamais raccourcie
  function plusTard(f, ms) { return aLHeure(f, PRESSE ? Math.min(ms, 200) : ms); }                                                        // une pause entre deux défis
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function fois(n, s) { var r = '', i; for (i = 0; i < n; i++) r += typeof s === 'function' ? s(i) : s; return r; }
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function bat(elt, cls) { if (!elt) return; cls = cls || 'bat'; elt.classList.remove(cls); void elt.getBoundingClientRect(); elt.classList.add(cls); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = COUL[i % COUL.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function ecran() { return document.body.dataset.ecran; }

  /* ───────── les sons : tout est fabriqué ici, rien à télécharger ───────── */
  var ctx = null, maitre = null, sortie = null, grain = null;
  function nouvelleSortie() {                           // une sortie par défi : la couper fait taire tout ce qui était prévu
    if (!ctx) return;
    if (sortie) { var v = sortie; try { v.gain.setTargetAtTime(0, ctx.currentTime, 0.015); } catch (e) { /* rien */ } setTimeout(function () { try { v.disconnect(); } catch (e) { /* rien */ } }, 250); }
    sortie = ctx.createGain(); sortie.connect(maitre);
  }
  function audio() {
    if (!ctx) {
      var A = window.AudioContext || window.webkitAudioContext;
      if (A) { try { ctx = new A(); maitre = ctx.createGain(); maitre.gain.value = memo.muet ? 0 : 0.9; maitre.connect(ctx.destination); nouvelleSortie(); } catch (e) { ctx = null; } }
    }
    if (ctx && ctx.state === 'suspended') { try { ctx.resume(); } catch (e) { /* rien */ } }
  }
  function visuel() { return memo.muet || !ctx || ctx.state !== 'running'; }      // vrai : on n'entend rien, il faut tout montrer
  function osc(type, f, t, dur, vol, vers) {
    var o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(Math.max(vol, 0.0002), t + 0.005); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(sortie); o.start(t); o.stop(t + dur + 0.05);
  }
  function bruit(t, dur, type, freq, q, vol) {
    if (!grain) { var k = ctx.sampleRate, i; grain = ctx.createBuffer(1, k, k); var d = grain.getChannelData(0); for (i = 0; i < k; i++) d[i] = Math.random() * 2 - 1; }
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain();
    s.buffer = grain; f.type = type; f.frequency.value = freq; f.Q.value = q;
    g.gain.setValueAtTime(Math.max(vol, 0.0002), t); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    s.connect(f); f.connect(g); g.connect(sortie); s.start(t, Math.random() * 0.5); s.stop(t + dur + 0.02);
  }
  var INSTR = {                                          // (instant sur l'horloge audio, force de 0 à 1, durée)
    tambour: function (t, v) { osc('sine', 175, t, 0.3, 0.95 * v, 52); osc('triangle', 120, t, 0.12, 0.3 * v, 70); bruit(t, 0.07, 'lowpass', 1100, 0.7, 0.4 * v); },
    clave: function (t, v) { osc('sine', 2450, t, 0.075, 0.5 * v); osc('triangle', 1225, t, 0.05, 0.25 * v); },
    maracas: function (t, v) { bruit(t, 0.1, 'highpass', 5200, 0.8, 0.42 * v); bruit(t + 0.012, 0.05, 'bandpass', 8000, 1.5, 0.2 * v); },
    cloche: function (t, v) { osc('square', 587, t, 0.32, 0.13 * v); osc('square', 845, t, 0.26, 0.1 * v); osc('sine', 1174, t, 0.5, 0.12 * v); },
    tic: function (t, v) { osc('triangle', 1250, t, 0.045, 0.22 * v); },
    tac: function (t, v) { osc('triangle', 1750, t, 0.06, 0.3 * v); },
    basse: function (t, v, dur, f) { osc('triangle', f || 196, t, dur || 0.3, 0.2 * v); },
    trompette: function (t, v, dur) {
      var o = ctx.createOscillator(), f = ctx.createBiquadFilter(), g = ctx.createGain(); dur = Math.max(0.1, dur || 0.3);
      o.type = 'sawtooth'; o.frequency.setValueAtTime(349.2, t); f.type = 'lowpass'; f.frequency.value = 1500; f.Q.value = 2;
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.2 * v, t + 0.03); g.gain.setValueAtTime(0.2 * v, t + dur - 0.05); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
      o.connect(f); f.connect(g); g.connect(sortie); o.start(t); o.stop(t + dur + 0.05);
    }
  };
  function tout2suite(inst, vol, dur) { if (ctx && ctx.state === 'running') { try { INSTR[inst](ctx.currentTime, vol == null ? 1 : vol, dur); } catch (e) { /* rien */ } } }
  function cloche(f, quand, dur, vol) { var t = ctx.currentTime + quand; osc('sine', f, t, dur, vol); osc('sine', f * 2.01, t, dur * 0.7, vol * 0.4); osc('sine', f * 3.02, t, dur * 0.4, vol * 0.2); }
  function effet(f) { if (ctx && ctx.state === 'running') { try { f(); } catch (e) { /* rien */ } } }
  var sons = {
    oups: function () { effet(function () { osc('sine', 392, ctx.currentTime, 0.16, 0.1); osc('sine', 330, ctx.currentTime + 0.14, 0.24, 0.1); }); },
    oui: function () { effet(function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); }); },
    pose: function () { effet(function () { osc('triangle', 520, ctx.currentTime, 0.08, 0.12, 700); }); },
    atoi: function () { effet(function () { cloche(1568, 0, 0.5, 0.09); }); },
    bravo: function () {
      effet(function () {
        var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05, i = 0;
        air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); INSTR[i++ % 2 ? 'clave' : 'tambour'](ctx.currentTime + x, 0.5); x += k[1] * 0.15; });
      });
    }
  };

  /* ───────── l'horloge d'un morceau ───────── */
  // Une piste part dans un dixième de seconde. Ses instants se comptent en secondes depuis ce départ.
  //   p.son(instrument, t, force, durée)   programme le son, à l'échantillon près
  //   p.voir(t, f)                         appelle f quand le son de l'instant t sort du haut-parleur
  //   p.ici()                              l'instant présent, tel qu'on l'entend
  function Piste() {
    var a = !!(ctx && ctx.state === 'running');
    var p = { audio: a, retard: a ? borne(ctx.outputLatency || ctx.baseLatency || 0, 0, 0.25) : 0 };
    p.brut = function () { return a ? ctx.currentTime : performance.now() / 1000; };
    p.t0 = p.brut() + 0.12;
    p.ici = function () { return p.brut() - p.t0 - p.retard; };
    p.son = function (inst, t, vol, dur, f) { if (a) { try { INSTR[inst](p.t0 + t, vol == null ? 1 : vol, dur, f); } catch (e) { /* rien */ } } };
    p.voir = function (t, f) { return aLHeure(f, Math.max(0, (t - p.ici()) * 1000)); };
    p.ms = function (t) { return performance.now() + (t - p.ici()) * 1000; };
    return p;
  }
  // un métronome sans fin : f(k, t) est appelée un peu avant chaque temps, pour le programmer
  function tourner(p, per, f) {
    var k = 0;
    (function avance() { while (k * per < p.ici() + p.retard + 0.4) { f(k, k * per); k++; } aLHeure(avance, 80); })();
  }
  function retardDoigt(ev) { var l = ev && ev.timeStamp ? (performance.now() - ev.timeStamp) / 1000 : 0; return l > 0 && l < 0.15 ? l : 0; }

  /* ───────── la voix ───────── */
  var voix = null, LG = window.Langues && Langues.active ? Langues.langue : 'fr';
  // « temps » ne change pas en français, mais ailleurs : 1 beat, 2 beats
  function motTemps(n) { return LG === 'fr' ? '<b>temps</b>' : '<b translate="no">' + Langues.t(n + ' temps').replace(/^\d+\s*/, '') + '</b>'; }
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return x.lang.toLowerCase().indexOf(LG) === 0; });
    voix = v.filter(function (x) { return /fr[-_]FR|en[-_]GB/i.test(x.lang); })[0] || v[0] || null;
  }
  // dit la phrase ; puis() est appelée quand elle est finie (ou tout de suite s'il n'y a pas de voix)
  var parole = 0;                                        // une phrase remplacée par une autre n'appelle plus rien
  function dire(txt, puis) {
    var fini = false, t = tour, n = ++parole, parti = false;
    function fin() { if (fini || n !== parole) return; fini = true; if (puis && t === tour) puis(); }
    if (PRESSE || memo.muet || !window.speechSynthesis || !txt) { if (puis) aLHeure(fin, PRESSE ? 60 : 500); return; }
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(LG === 'fr' ? String(txt).replace(/<[^>]+>/g, '').replace(/[«»]/g, '') : String(txt));
      u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      // la musique attend la vraie fin de la phrase ; si aucune voix ne commence, ou si la fin n'est jamais annoncée, on continue quand même
      u.onstart = function () { parti = true; };
      if (puis) { u.onend = fin; u.onerror = fin; aLHeure(function () { if (!parti) fin(); }, 2000); aLHeure(fin, 3000 + 120 * txt.length); }
      speechSynthesis.speak(u);
    } catch (e) { fin(); }
  }
  function chut() { parole++; if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } }     // l'enfant veut écouter ou jouer : la voix lui laisse la place
  function silence() {                                   // on quitte le défi : plus rien ne doit sonner ni arriver
    tour++; parole++; minuteries.forEach(clearTimeout); minuteries = [];
    if (image) { cancelAnimationFrame(image); image = 0; }
    if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }
    nouvelleSortie();
  }

  /* ───────── les écrans ───────── */
  var age = 4, chars = R.ACT[4];
  function estFait(a) { return memo.fait[age].indexOf(a.id) >= 0; }
  function montrer(nom) {
    ['accueil', 'defile', 'jeu', 'fete'].forEach(function (s) { $('#' + s).hidden = s !== nom; });
    document.body.dataset.ecran = nom;
    $('#maison').hidden = nom === 'accueil'; $('#redire').hidden = !(nom === 'jeu' || age === 4 && (nom === 'defile' || nom === 'fete'));
    $('#maison').setAttribute('aria-label', nom === 'defile' ? 'Changer d’âge' : 'Revenir au défilé');
    $('#titre').textContent = nom === 'jeu' || nom === 'fete' ? jeu.act.nom : '';
    $('#muet').hidden = !(nom === 'jeu' && memo.muet);
  }
  function accueil() {
    silence(); jeu.d = null;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + R.ACT[a].length; });
    montrer('accueil');
  }
  function choisirAge(a) {
    age = a; chars = R.ACT[a]; document.body.dataset.age = a; habit(a); document.body.dataset.serie = a;
    defile();
    if (age !== 4) dire(memo.fait[age].length ? 'Choisis un char.' : 'Bienvenue au carnaval\u00a0! Touche le premier char.');
  }
  function defileDit() {
    var n = memo.fait[age].length;
    return !n ? 'Bienvenue au carnaval\u00a0! Touche le premier char, celui qui est entouré de rose.' : n === chars.length ? 'Tout le défilé est réussi\u00a0! Touche un char pour rejouer.' : 'Touche le char entouré de rose. Tu peux aussi rejouer un char qui a son étoile.';
  }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function defile(nouveau) {
    silence(); jeu.d = null;
    var prochain = -1;
    chars.forEach(function (a, i) { if (prochain < 0 && !estFait(a)) prochain = i; });
    $('#chars').innerHTML = chars.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
      return '<button type="button" class="char ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') +
        ' aria-label="' + (i + 1) + '. ' + a.nom + (fait ? ' (réussi)' : etat === 'ferme' ? ' (pas encore ouvert)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span>' + D.vignette(a.id) + '<span class="nom">' + a.nom + '</span>' +
        (fait ? '<span class="etoile" aria-hidden="true">★</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"></span>' : '') + '</button>';
    }).join('');
    $('#chars').dataset.n = chars.length; $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    $('#compte').textContent = memo.fait[age].length + ' / ' + chars.length;
    $('#defile .chef').innerHTML = D.perroquet(memo.fait[age].length === chars.length);
    montrer('defile');
    if (age === 4) dire(defileDit());
  }

  /* ───────── un char : une suite de défis ───────── */
  var jeu = { i: 0, act: null, defis: [], k: 0, d: null, S: null, T: null, rates: 0, fautes: 0, bloque: false, grille: null };
  var T = {};
  function lancer(i) {
    silence();
    jeu.i = i; jeu.act = chars[i]; jeu.k = 0; jeu.fautes = 0; jeu.refus = 0; jeu.grille = R.grilleVide();
    jeu.defis = R.defis(age, jeu.act.id, GRAINE != null ? +GRAINE : Math.floor(Math.random() * 1e6));
    montrer('jeu');
    presenter();
  }
  function points() { $('#pts').innerHTML = fois(jeu.defis.length, function (i) { return '<i class="' + (i < jeu.k ? 'fait' : i === jeu.k ? 'ici' : '') + '"></i>'; }); }
  function consigne(txt, cls) { texte.textContent = txt; texte.className = cls || ''; if (!cls) $('#consigne').classList.remove('bat'); }
  // une explication, écrite et dite (après le petit « oups »). puis() attend que la voix ait fini et que l'enfant ait eu le temps de lire.
  function aide(txt, puis) {
    var n = 0;
    function un() { if (++n === 2) puis(); }
    consigne(txt, 'aide'); bat($('#consigne'), 'bat');
    parole++; aLHeure(function () { dire(txt, puis ? un : null); }, PRESSE ? 0 : 450);
    if (puis) plusTard(un, visuel() ? 3500 : 1900);
  }
  function presenter() {
    silence();
    var d = jeu.d = jeu.defis[jeu.k];
    jeu.rates = 0; jeu.bloque = false; jeu.S = {}; jeu.T = T[d.t];
    points();
    scene.className = 't-' + d.t + ' a-' + jeu.act.id + (d.genre ? ' g-' + d.genre : ''); scene.innerHTML = ''; bas.innerHTML = '';
    $('#muet').hidden = !memo.muet;
    jeu.T.monter(d);
    consigne(d.texte);
    dire(d.voix, function () { if (jeu.T.demarrer) jeu.T.demarrer(d); });
  }
  function suivant() { jeu.k++; if (jeu.k >= jeu.defis.length) feter(); else presenter(); }
  function gagne(elt) {
    if (jeu.bloque) return;
    jeu.bloque = true; silence(); sons.oui();
    var p = $$('#pts i')[jeu.k]; if (p) { p.className = 'fait'; bat(p, 'pop'); }
    var r = (elt || scene).getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    scene.classList.add('gagne');
    plusTard(suivant, 1300);
  }
  function rate() { jeu.rates++; jeu.refus++; jeu.fautes++; sons.oups(); }
  function bouton(id, cls, ico, nom) { return '<button type="button" class="btn ' + cls + '" id="' + id + '">' + D.icone(ico) + '<span>' + nom + '</span></button>'; }
  function padHTML(id, inst, nom, touche) { return '<button type="button" class="pad pad-' + inst + '" id="' + id + '" aria-label="' + nom + '">' + D.instrument(inst) + (touche ? '<kbd aria-hidden="true">' + touche + '</kbd>' : '') + '</button>'; }
  function brancherPad(elt, f) {
    elt.addEventListener('pointerdown', function (ev) { if (ev.button > 0) return; ev.preventDefault(); audio(); bat(elt, 'tape'); f(ev); });
    elt.addEventListener('keydown', function (ev) { if (ev.key !== 'Enter' && ev.key !== ' ') return; ev.preventDefault(); ev.stopPropagation(); if (ev.repeat) return; audio(); bat(elt, 'tape'); f(ev); });
    elt.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  }
  function verdict(cls, txt) { var v = $('#verdict'); if (!v) return; v.textContent = txt; v.className = 'verdict ' + cls; bat(v, 'pop'); var p = $('.pad'); if (p && cls) { p.classList.remove('v-ok', 'v-tot', 'v-tard'); p.classList.add('v-' + cls); } }

  /* ───────── T.pulsation : taper avec la musique (la danse, le char, le métronome) ───────── */
  var BETES = ['ours', 'lapin', 'grenouille', 'chat'], AIR = [196, 247, 294, 247, 330, 294, 247, 220];
  T.pulsation = {
    monter: function (d) {
      var id = jeu.act.id, vue;
      jeu.S = { n: 0, bons: {}, piste: null, per: 60 / d.bpm, vu: -1, ecarts: [] };
      if (id === 'char') vue = '<div class="route" id="route"><i class="paves">' + fois(d.pas + 1, '<b></b>') + '</i><div class="lechar" id="lechar"><div class="saut" id="danseur">' + D.char(BETES[jeu.k % 4]) + '</div></div><div class="arrivee">' + D.drapeau() + '</div></div>';
      else if (id === 'tempo') vue = '<div class="metro" id="danseur">' + D.metronome() + '</div><div class="allure"><b>' + d.bpm + '</b><span>à la minute</span><em>' + d.nom + '</em></div>';
      else vue = '<div class="danseur" id="danseur">' + D.bete(d.bete) + '</div>';
      scene.innerHTML = '<div class="piste">' + vue + '<i class="lampe" id="lampe"></i></div><div class="jauge" id="jauge">' + fois(d.but, '<i></i>') + '</div>' +
        '<div class="frappe"><p class="verdict" id="verdict" aria-live="polite"></p>' + padHTML('pad', 'tambour', 'Le tambour\u00a0: tape ici, en rythme') + '</div>';
      brancherPad($('#pad'), T.pulsation.frappe);
      if (id === 'tempo') $('#danseur').style.setProperty('--per', (60 / d.bpm) + 's');
    },
    demarrer: function (d) {
      var S = jeu.S, p, danse = jeu.act.id !== 'tempo';
      S.piste = p = Piste(); S.bons = {}; S.vu = -1;
      tourner(p, S.per, function (k, t) {
        var entend = !d.cache || k < 4 || (k % (d.cache[0] + d.cache[1])) < d.cache[0];
        if (entend) { p.son(k % 4 === 0 ? 'tac' : 'tic', t, 1); if (danse) { p.son('basse', t, 0.8, S.per * 0.8, AIR[(k + (d.air || 0) * 3) % 8]); p.son('maracas', t + S.per / 2, d.guide && k < 8 ? 0.8 : d.contre ? 0.0002 : 0.25); } }
        if (d.guide) p.voir(t + S.per / 2, function () { bat($('#lampe')); });
        p.voir(t, function () {
          S.vu = k;
          var dn = $('#danseur'), pi = $('.piste');
          if (pi) pi.classList.toggle('cache', !entend);
          if (entend || age === 4) { if (!d.guide) bat($('#lampe')); if (jeu.act.id === 'tempo') { if (dn) dn.classList.toggle('droite', k % 2 === 1); } else bat(dn); }
          var pv = $$('.paves b'); pv.forEach(function (b, i) { b.classList.toggle('la', i === S.n + 1); });
        });
      });
      $('#pad').classList.add('atoi');
    },
    frappe: function (ev) {
      var S = jeu.S, d = jeu.d;
      tout2suite('tambour', 0.9);
      if (jeu.bloque || !S.piste) return;
      var pos = (S.piste.ici() - retardDoigt(ev)) / S.per - (d.contre ? 0.5 : 0), brut = pos - Math.round(pos), j;
      pos -= R.decalage(S.ecarts); S.ecarts.push(brut);
      j = R.jugerPulsation(pos, Math.min(0.5, R.tolerance(d) * (S.vu > 28 ? 1.5 : 1)));
      S.dernier = { pos: pos, k: j.k, ecart: j.ecart, ok: j.ok };
      if (j.ok && S.bons[j.k]) return;                              // deux coups sur le même temps : le second ne compte pas
      if (j.ok) { S.bons[j.k] = 1; S.n++; verdict('ok', 'Pile\u00a0!'); }
      else { jeu.fautes++; verdict(j.ecart < 0 ? 'tot' : 'tard', d.contre && Math.abs(j.ecart) > 0.36 ? 'Ça, c’est sur le temps' : j.ecart < 0 ? 'Trop tôt' : 'Trop tard'); if (d.strict && S.n > 0) S.n--; }
      $$('#jauge i').forEach(function (e, i) { e.classList.toggle('plein', i < S.n); });
      var ch = $('#lechar'); if (ch) ch.style.setProperty('--ou', S.n / d.pas);
      if (S.n >= d.but) gagne($('.piste'));
    },
    touche: function (k, ev) { bat($('#pad'), 'tape'); T.pulsation.frappe(ev); }
  };

  /* ───────── T.echo : le perroquet tape, l'enfant répète ───────── */
  T.echo = {
    monter: function (d) {
      jeu.S = { phase: 'attente', frappes: [], per: 60 / d.bpm };
      scene.innerHTML = '<div class="maitre"><div class="perro" id="perro">' + D.perroquet(false) + '</div><div class="sontambour" id="sontambour">' + D.instrument('tambour') + '</div><div class="pastilles" id="modele">' + fois(d.coups.length, '<i></i>') + '</div></div>' +
        '<div class="frappe"><div class="pastilles moi" id="moi">' + fois(d.coups.length, '<i></i>') + '</div>' + padHTML('pad', 'tambour', 'Ton tambour\u00a0: répète le rythme') + '</div>';
      bas.innerHTML = bouton('reecoute', 'clair', 'ecoute', 'Réécouter');
      brancherPad($('#pad'), T.echo.frappe);
      $('#reecoute').addEventListener('click', function () { audio(); if (!jeu.bloque && jeu.S.phase !== 'ecoute') { chut(); T.echo.demarrer(jeu.d); } });
    },
    demarrer: function (d) {
      var S = jeu.S, p = Piste(), dernier = d.coups[d.coups.length - 1];
      S.phase = 'ecoute'; S.frappes = []; if (S.veille) clearTimeout(S.veille);
      $('#pad').classList.remove('atoi'); $$('.pastilles i').forEach(function (e) { e.className = ''; });
      d.coups.forEach(function (c, i) {
        p.son('tambour', c * S.per, 1);
        p.voir(c * S.per, function () { bat($('#perro')); bat($('#sontambour')); var e = $$('#modele i')[i]; if (e) { e.className = 'plein'; bat(e, 'pop'); } });
      });
      p.voir((dernier + 1) * S.per, function () { S.phase = 'frappe'; S.depuis = performance.now(); $('#pad').classList.add('atoi'); sons.atoi(); });
    },
    frappe: function (ev) {
      var S = jeu.S, d = jeu.d;
      tout2suite('tambour', 0.9);
      if (jeu.bloque) return;
      if (S.phase !== 'frappe') { if (S.phase === 'ecoute') secoue($('#pad')); return; }
      S.frappes.push(performance.now() / 1000 - retardDoigt(ev));
      var e = $$('#moi i')[S.frappes.length - 1]; if (e) { e.className = 'plein'; bat(e, 'pop'); }
      if (S.veille) clearTimeout(S.veille);
      S.veille = aLHeure(T.echo.juger, S.frappes.length >= d.coups.length ? 420 : 2400);
    },
    juger: function () {
      var S = jeu.S, d = jeu.d;
      if (S.phase !== 'frappe' || jeu.bloque) return;
      S.phase = 'juge';
      var j = R.jugerEcho(d.coups, S.frappes, jeu.rates < 1);
      S.dernier = j;
      if (j.ok) return gagne($('#pad'));
      rate(); secoue($('#moi'));
      if (j.raison === 'nombre') aide('Le perroquet a tapé ' + d.coups.length + ' fois, et toi ' + S.frappes.length + ' fois. Écoute encore en comptant les coups.', encore);
      else aide('Tu as tapé le bon nombre de coups\u00a0! Mais certains coups sont tout près l’un de l’autre, et d’autres plus loin. Écoute encore.', encore);
      function encore() { T.echo.demarrer(d); }
    },
    touche: function (k, ev) { bat($('#pad'), 'tape'); T.echo.frappe(ev); }
  };

  /* ───────── T.choix : écouter (ou lire), puis toucher la bonne réponse ───────── */
  function flash(sel, cls) { var e = $(sel); if (e) { e.classList.remove('fort', 'doux'); if (cls) e.classList.add(cls); bat(e); } }
  function trace(t, dur, total) { var r = $('#ruban'); if (r) r.insertAdjacentHTML('beforeend', '<i style="left:' + (t / total * 100) + '%;width:' + Math.max(2, dur / total * 100 - 1.5) + '%"></i>'); }
  function carteFig(id) { return '<span class="carte">' + D.figure(id) + '</span>'; }
  function mesureHTML(mesure, chiffre, bas) {
    return '<div class="partition"><span class="chiffrage"><b>' + chiffre + '</b><b>' + (bas || 4) + '</b></span><div class="portee" id="portee" style="--t:' + R.duree(mesure) + '">' +
      mesure.map(function (f, i) { return '<span class="carte" data-i="' + i + '" style="flex:' + R.FIG[f].temps + '">' + D.svg(D.fig[f](), '0 4 ' + (R.FIG[f].temps * 60) + ' 72', 'figure') + '</span>'; }).join('') + '<i class="curseur" id="curseur" hidden></i></div></div>';
  }
  var MAJ = function (s) { return s.charAt(0).toUpperCase() + s.slice(1); };
  var GENRES = {
    fortdoux: {
      scene: function (d) { return '<div class="vedette" id="vedette">' + D.instrument(d.instr) + '</div>'; },
      jouer: function (d, p) { [0, 0.5, 1, 1.5].forEach(function (t) { p.son(d.instr, t, d.rep === 'fort' ? 1 : 0.1); p.voir(t, function () { flash('#vedette', visuel() ? d.rep : ''); }); }); return 2.1; },
      bouton: function (d, id) { return { nom: id === 'fort' ? 'Fort' : 'Doux', html: '<span class="img ' + id + '">' + D.bete(id === 'fort' ? 'ours' : 'souris') + '</span><b>' + (id === 'fort' ? 'Fort' : 'Doux') + '</b>' }; }
    },
    vitelent: {
      scene: function (d) { return '<div class="vedette" id="vedette">' + D.instrument(d.instr) + '</div>'; },
      jouer: function (d, p) { var per = 60 / d.bpm, n = d.rep === 'vite' ? 9 : 4, i; for (i = 0; i < n; i++) { p.son(d.instr, i * per, 0.8); p.voir(i * per, function () { flash('#vedette'); }); } return n * per + 0.2; },
      bouton: function (d, id) { return { nom: id === 'vite' ? 'Vite' : 'Lent', html: '<span class="img">' + (id === 'vite' ? D.bete('lapin') : D.tortue()) + '</span><b>' + (id === 'vite' ? 'Vite' : 'Lent') + '</b>' }; }
    },
    qui: {
      scene: function (d) { return '<div class="rideau" id="rideau"><div class="vedette" id="vedette">' + D.instrument(d.rep) + '</div><i class="g"></i><i class="d"></i><b class="tringle"></b></div>'; },
      jouer: function (d, p) { $('#rideau').classList.toggle('ouvert', visuel()); [0, 0.5, 1, 1.25, 1.5, 2].forEach(function (t) { p.son(d.rep, t, 0.9); p.voir(t, function () { flash('#rideau'); flash('#vedette'); }); }); return 2.6; },
      bouton: function (d, id) { return { nom: MAJ(R.INSTR[id].nom), html: '<span class="img">' + D.instrument(id) + '</span><b>' + R.INSTR[id].court + '</b>' }; }
    },
    longcourt: {
      scene: function () { return '<div class="vedette" id="vedette">' + D.instrument('trompette') + '</div><div class="ruban" id="ruban"></div>'; },
      jouer: function (d, p) {
        var t = 0, total = d.sons.reduce(function (s, x) { return s + (x === 'L' ? 1.75 : 0.61); }, 0);
        $('#ruban').innerHTML = ''; $('#ruban').classList.toggle('montre', visuel());
        d.sons.forEach(function (x) {
          var dur = x === 'L' ? 1.3 : 0.16, t0 = t;
          p.son('trompette', t0, 0.9, dur);
          p.voir(t0, function () { var v = $('#vedette'); if (v) v.classList.add('tenu'); trace(t0, dur, total); });
          p.voir(t0 + dur, function () { var v = $('#vedette'); if (v) v.classList.remove('tenu'); });
          t += dur + 0.45;
        });
        return t;
      },
      bouton: function (d, id) { return { nom: id.split('').map(function (x) { return x === 'L' ? 'long' : 'court'; }).join(', '), html: '<span class="img large">' + D.motif(id) + '</span>' }; }
    },
    'fig-nom': { scene: function (d) { return '<div class="grande">' + carteFig(d.figure) + '</div>'; }, bouton: function (d, id) { return { nom: R.FIG[id].court, html: '<b>' + MAJ(R.FIG[id].court) + '</b>' }; } },
    'fig-temps': { scene: function (d) { return '<div class="grande">' + carteFig(d.figure) + '</div>'; }, bouton: function (d, id) { return { nom: id + ' temps', html: '<b class="chiffre">' + id + '</b>' + motTemps(id) }; } },
    'fig-trouver': { scene: function (d) { return '<div class="bulle"><span class="qui">' + D.tete() + '</span><b>' + MAJ(R.FIG[d.figure].court) + '</b></div>'; }, bouton: function (d, id) { return { nom: R.FIG[id].court, html: carteFig(id) }; } },
    'fig-ecrire': { scene: function (d) { return '<div class="bulle"><span class="qui">' + D.tete() + '</span><b>«\u00a0' + R.FIG[d.figure].dit + '\u00a0»</b></div>'; }, bouton: function (d, id) { return { nom: R.FIG[id].court, html: carteFig(id) }; } },
    'fig-entendre': {
      scene: function () { return '<div class="vedette" id="vedette">' + D.instrument('trompette') + '</div><div class="battue"><i class="lampe" id="lampe"></i><div class="ruban" id="ruban"></div></div>'; },
      jouer: function (d, p) {
        var per = 60 / d.bpm, f = R.FIG[d.figure];
        $('#ruban').innerHTML = ''; $('#ruban').classList.toggle('montre', visuel());
        [0, 1, 2, 3].forEach(function (k) { p.son(k ? 'tic' : 'tac', k * per, k < 2 ? 1 : 0.45); p.voir(k * per, function () { flash('#lampe'); }); });
        f.coups.forEach(function (c, i) {
          var t0 = (2 + c) * per, dur = f.tenue[i] * per * 0.92;
          p.son('trompette', t0, 0.9, dur);
          p.voir(t0, function () { var v = $('#vedette'); if (v) v.classList.add('tenu'); bat(v); trace(t0 - 2 * per, dur, 2 * per); });
          p.voir(t0 + dur, function () { var v = $('#vedette'); if (v) v.classList.remove('tenu'); });
        });
        return 4.2 * per;
      },
      bouton: function (d, id) { return { nom: R.FIG[id].court, html: carteFig(id) }; }
    },
    'mes-entendre': {
      scene: function () { return '<div class="vedette" id="vedette">' + D.instrument('tambour') + '</div><i class="lampe" id="lampe"></i>'; },
      jouer: function (d, p) {
        var per = 60 / d.bpm, n = d.temps * (d.temps === 2 ? 4 : 3), k;
        for (k = 0; k < n; k++) (function (k) {
          var fort = k % d.temps === 0;
          if (fort) { p.son('tambour', k * per, 1); p.son('tac', k * per, 0.8); } else p.son('clave', k * per, 0.45);
          p.voir(k * per, function () { flash('#vedette', visuel() ? (fort ? 'fort' : 'doux') : ''); flash('#lampe', visuel() ? (fort ? 'fort' : 'doux') : ''); });
        })(k);
        return n * per + 0.2;
      },
      bouton: function (d, id) { return { nom: id + ' temps', html: '<b class="chiffre">' + id + '</b>' + motTemps(id) }; }
    },
    'bal-entendre': {
      scene: function () { return '<div class="vedette" id="vedette">' + D.instrument('tambour') + '</div><i class="lampe" id="lampe"></i>'; },
      jouer: function (d, p) {
        var per = 60 / d.bpm, n = +d.rep, k;
        for (k = 0; k < 4 * n; k++) (function (k) {
          var fort = k % n === 0, t = k * per / n;
          p.son(fort ? 'tambour' : 'clave', t, fort ? 1 : 0.5);
          p.voir(t, function () { if (fort) flash('#vedette', visuel() ? 'fort' : ''); flash('#lampe', visuel() ? (fort ? 'fort' : 'doux') : ''); });
        })(k);
        p.son('tambour', 4 * per, 1); p.voir(4 * per, function () { flash('#vedette', visuel() ? 'fort' : ''); });
        return 4 * per + 0.4;
      },
      bouton: function (d, id) { return { nom: 'en ' + id, html: '<b>en</b><b class="chiffre">' + id + '</b>' }; }
    },
    'chiffre-lire': { scene: function (d) { return mesureHTML(d.mesure, '?', '?'); }, bouton: function (d, id) { var c = id.split('/'); return { nom: c[0] + ' ' + c[1], html: '<span class="chiffrage"><b>' + c[0] + '</b><b>' + c[1] + '</b></span>' }; } },
    'mes-lire': { scene: function (d) { return mesureHTML(d.mesure, '?'); }, bouton: function (d, id) { return { nom: id + ' temps', html: '<b class="chiffre">' + id + '</b>' + motTemps(id) }; } }
  };
  T.choix = {
    monter: function (d) {
      var g = GENRES[d.genre];
      jeu.S = { joue: false };
      scene.innerHTML = '<div class="estrade" id="estrade">' + g.scene(d) + '</div><div class="reponses" id="reponses" data-n="' + d.choix.length + '">' +
        d.choix.map(function (id) { var b = g.bouton(d, id); return '<button type="button" class="rep" data-id="' + id + '" aria-label="' + b.nom + '">' + b.html + '</button>'; }).join('') + '</div>';
      if (g.jouer) { bas.innerHTML = bouton('reecoute', 'clair', 'ecoute', 'Réécouter'); $('#reecoute').addEventListener('click', function () { audio(); if (jeu.S.joue || jeu.bloque) return; chut(); consigne(d.texte); T.choix.ecouter(); }); T.choix.verrou(true); }
      $('#reponses').addEventListener('click', function (ev) {
        var b = ev.target.closest && ev.target.closest('.rep'); if (!b || b.disabled || jeu.bloque) return;
        audio();
        if (b.getAttribute('data-id') === d.rep) { b.classList.add('juste'); bat(b, 'pop'); return gagne(b); }
        b.classList.add('faux'); b.disabled = true; secoue(b); rate();
        if (g.jouer) T.choix.verrou(true);
        aide(R.expliquer(d, b.getAttribute('data-id')), function () { if (g.jouer) { consigne(d.texte); T.choix.ecouter(); } });
      });
    },
    verrou: function (oui) { if (PRESSE) oui = false; $$('.rep').forEach(function (b) { if (!b.classList.contains('faux')) b.disabled = !!oui; }); var r = $('#reponses'); if (r) r.classList.toggle('attente', !!oui); },
    ecouter: function () {
      var d = jeu.d, S = jeu.S, g = GENRES[d.genre];
      if (!g.jouer || S.joue || jeu.bloque) return;
      S.joue = true; T.choix.verrou(true);
      var p = Piste(), fin = g.jouer(d, p);
      p.voir(fin, function () { S.joue = false; S.entendu = true; T.choix.verrou(false); });
    },
    demarrer: function () { T.choix.ecouter(); }
  };

  /* ───────── T.frappe : jouer une mesure écrite, à une main ou à deux ───────── */
  T.frappe = {
    monter: function (d) {
      var att = R.attendus(d), deux = !!d.mains, part;
      jeu.S = { phase: 'attente', frappes: [], att: att, per: 60 / d.bpm, inst: { g: 'tambour', d: deux ? 'clave' : 'tambour' } };
      if (deux) {
        part = '<div class="partition deux"><div class="portee" id="portee">' + ['g', 'd'].map(function (m) {
          return '<div class="ligne ' + m + '"><span class="qui">' + D.instrument(jeu.S.inst[m]) + '</span>' + fois(8, function (i) {
            var a = d.mains[m].indexOf(i / 2) >= 0; return '<span class="case' + (i % 2 ? ' et' : '') + '">' + (a ? '<i class="rond" data-m="' + m + '" data-t="' + (i / 2) + '"></i>' : '') + '</span>';
          }) + '</div>';
        }).join('') + '<div class="ligne nums"><span class="qui"></span>' + fois(8, function (i) { return '<span class="case">' + (i % 2 ? '' : i / 2 + 1) + '</span>'; }) + '</div><i class="curseur" id="curseur" hidden></i></div></div>';
      } else part = mesureHTML(d.mesure, d.huit ? 6 : d.temps, d.huit ? 8 : 4);
      scene.innerHTML = part + '<div class="decompte" id="decompte" aria-hidden="true">' + fois(d.compte || 4, function (i) { return '<i>' + (d.huit ? i % 2 + 1 : i + 1) + '</i>'; }) + '</div>' +
        '<div class="frappe' + (deux ? ' deux' : '') + '"><p class="verdict" id="verdict" aria-live="polite"></p>' +
        (deux ? padHTML('padg', 'tambour', 'Main gauche\u00a0: le tambour (touche F)', 'F') + padHTML('padd', 'clave', 'Main droite\u00a0: les claves (touche J)', 'J') : padHTML('padd', 'tambour', 'Le tambour\u00a0: frappe le rythme')) + '</div>';
      if (deux) brancherPad($('#padg'), function (ev) { T.frappe.frappe('g', ev); });
      brancherPad($('#padd'), function (ev) { T.frappe.frappe('d', ev); });
    },
    curseur: function (x) {                              // x : en temps depuis le début de la mesure
      var c = $('#curseur'), d = jeu.d; if (!c) return;
      c.hidden = false;
      c.style.left = borne(d.mains ? 12 + (x * 2 + 0.5) / 8 * 88 : (x * 60 + 18) / (d.temps * 60) * 100, d.mains ? 12 : 0, 100) + '%';
    },
    demarrer: function (d) { T.frappe.tour(false); },
    tour: function (demo) {
      var S = jeu.S, d = jeu.d, per = S.per, p = S.piste = Piste(), k, N = d.compte || 4;
      S.frappes = []; S.phase = demo ? 'demo' : 'compte'; S.demo = demo;
      $$('.carte, .rond', scene).forEach(function (e) { e.classList.remove('ok', 'ko'); });
      $$('.pad').forEach(function (e) { e.classList.remove('atoi'); });
      verdict('', demo ? 'Écoute et regarde…' : '');
      if (d.huit) for (k = 0; k < (N + d.temps) * 3; k++) if (k % 3) p.son('tic', k * per / 3, 0.3);      // les trois croches de chaque temps
      for (k = 0; k < N; k++) (function (k) {
        p.son(k ? 'tic' : 'tac', k * per, 1);
        p.voir(k * per, function () { $$('#decompte i').forEach(function (e, i) { e.classList.toggle('la', i === k); }); });
      })(k);
      for (k = 0; k < d.temps; k++) p.son('tic', (N + k) * per, 0.35);
      p.voir((N - 0.5) * per, function () {
        if (!demo) { S.phase = 'joue'; $$('.pad').forEach(function (e) { e.classList.add('atoi'); }); }
        (function suit() { if (S.phase !== 'joue' && S.phase !== 'demo') return; T.frappe.curseur(p.ici() / per - N); image = requestAnimationFrame(suit); })();
      });
      p.voir(N * per, function () { $$('#decompte i').forEach(function (e) { e.classList.remove('la'); }); });
      if (demo) S.att.forEach(function (a) {
        p.son(S.inst[a.main], (N + a.t) * per, 1);
        p.voir((N + a.t) * per, function () { bat(a.i != null ? $('.carte[data-i="' + a.i + '"]', scene) : $('.rond[data-m="' + a.main + '"][data-t="' + a.t + '"]')); bat($('#pad' + a.main), 'tape'); });
      });
      p.voir((N + d.temps + 0.42) * per, function () {
        if (image) { cancelAnimationFrame(image); image = 0; }
        if (demo) { S.phase = 'attente'; plusTard(function () { T.frappe.tour(false); }, 700); } else T.frappe.juger();
      });
    },
    frappe: function (main, ev) {
      var S = jeu.S, d = jeu.d;
      tout2suite(S.inst[main], 0.9);
      if (jeu.bloque || !S.piste) return;
      if (S.phase !== 'joue') { if (S.phase === 'compte') verdict('tot', 'Attends la fin du décompte'); return; }
      S.frappes.push({ t: (S.piste.ici() - retardDoigt(ev)) / S.per - (d.compte || 4), main: main });
    },
    juger: function () {
      var S = jeu.S, d = jeu.d;
      if (S.phase !== 'joue' || jeu.bloque) return;
      S.phase = 'juge';
      var j = R.jugerFrappes(S.att, S.frappes, d.tol + (jeu.rates >= 2 ? 0.07 : 0)), parCarte = {};
      S.dernier = j;
      S.att.forEach(function (a, i) {
        if (a.i != null) parCarte[a.i] = parCarte[a.i] === false ? false : j.etats[i];
        else { var r = $('.rond[data-m="' + a.main + '"][data-t="' + a.t + '"]'); if (r) r.classList.add(j.etats[i] ? 'ok' : 'ko'); }
      });
      Object.keys(parCarte).forEach(function (i) { var c = $('.carte[data-i="' + i + '"]', scene); if (c) c.classList.add(parCarte[i] ? 'ok' : 'ko'); });
      if (j.ok) { verdict('ok', 'Bravo\u00a0!'); return gagne($('#portee')); }
      rate(); secoue($('#portee'));
      var msg = !S.frappes.length ? 'À toi de jouer\u00a0: frappe quand la baguette passe sur les notes.' : j.enTrop && !j.manques ? 'Trop de coups\u00a0! Un coup par note' + (d.mesure && d.mesure.indexOf('s') >= 0 ? ', et rien sur le soupir.' : d.mesure && d.mesure.indexOf('d') >= 0 ? ', et rien sur le demi-soupir.' : '.') :
        j.manques && !j.enTrop ? 'Il manque des coups. Relis bien.' : d.mains ? 'Pas tout à fait\u00a0: regarde bien quelle main joue.' : 'Pas tout à fait en rythme. Suis la baguette\u00a0!';
      verdict('tard', ''); aide(msg, function () { consigne(d.texte); T.frappe.tour(jeu.rates >= 2); });
    },
    touche: function (k, ev) {
      var m = jeu.d.mains ? (k === 'f' ? 'g' : k === 'j' ? 'd' : '') : 'd';
      if (m) { bat($('#pad' + m), 'tape'); T.frappe.frappe(m, ev); }
    }
  };

  /* ───────── T.ecrire : la dictée, et la mesure à compléter ───────── */
  T.ecrire = {
    monter: function (d) {
      jeu.S = { mis: [], joue: false };
      function fixes(l, o) { return l.map(function (f, i) { return '<span class="carte fixe" data-i="' + (o + i) + '" style="flex:' + R.FIG[f].temps + '">' + D.svg(D.fig[f](), '0 4 ' + (R.FIG[f].temps * 60) + ' 72', 'figure') + '</span>'; }).join(''); }
      scene.innerHTML = '<div class="partition ecr"><span class="chiffrage"><b>' + (d.huit ? 6 : d.temps) + '</b><b>' + (d.huit ? 8 : 4) + '</b></span><div class="mesure" style="--t:' + d.temps + '"><div class="portee" id="portee" style="--t:' + d.temps + '">' + fixes(d.avant, 0) +
        '<div class="trou" id="trou" style="flex:' + d.trou + '"></div>' + fixes(d.apres, 100) + '</div>' +
        '<div class="reperes" id="reperes">' + fois(d.temps, function (i) { return '<i>' + (i + 1) + '</i>'; }) + '<div class="ruban" id="ruban"></div></div></div></div>' +
        '<div class="palette" id="palette" data-n="' + (d.ids || R.IDS).length + '">' + (d.ids || R.IDS).map(function (f) { return '<button type="button" class="rep fig" data-f="' + f + '" aria-label="' + MAJ(R.FIG[f].court) + ', ' + R.FIG[f].temps + ' temps">' + carteFig(f) + '<b>' + R.FIG[f].court + '</b></button>'; }).join('') + '</div>';
      bas.innerHTML = bouton('reecoute', 'clair', 'ecoute', d.genre === 'dictee' ? 'Réécouter' : 'Écouter') + bouton('gomme', 'clair', 'gomme', 'Effacer');
      $('#reecoute').addEventListener('click', function () { audio(); if (jeu.S.joue || jeu.bloque || jeu.S.verifie) return; chut(); T.ecrire.ecouter(d.genre !== 'dictee'); });
      $('#gomme').addEventListener('click', function () { audio(); if (jeu.bloque || jeu.S.verifie || !jeu.S.mis.length) return; jeu.S.mis.pop(); sons.pose(); T.ecrire.dessine(); });
      $('#palette').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.rep'); if (b && !jeu.bloque) { audio(); T.ecrire.poser(b.getAttribute('data-f'), b); } });
      T.ecrire.dessine();
    },
    dessine: function () {
      var S = jeu.S, d = jeu.d, reste = d.trou - R.duree(S.mis);
      $('#trou').innerHTML = S.mis.map(function (f, i) { return '<span class="carte mise" data-i="' + (10 + i) + '" style="flex:' + R.FIG[f].temps + '">' + D.svg(D.fig[f](), '0 4 ' + (R.FIG[f].temps * 60) + ' 72', 'figure') + '</span>'; }).join('') +
        (reste > 0 ? '<span class="vide" style="flex:' + reste + '"><b>?</b></span>' : '');
      $('#gomme').disabled = !S.mis.length || !!S.verifie;
    },
    entier: function () { var d = jeu.d; return d.avant.concat(jeu.S.mis, d.apres); },
    // fait sonner une mesure : celle du modèle (dictée), ou celle qui est posée
    ecouter: function (posee, puis) {
      var S = jeu.S, d = jeu.d, per = 60 / d.bpm, p, avant = posee ? 0 : 2, inst = d.genre === 'dictee' ? 'trompette' : 'tambour', coups, k;
      if (!puis && (S.joue || jeu.bloque)) return;
      if (puis) silence();                       // la mesure finie passe avant tout ce qui sonnait encore
      S.joue = true; p = Piste();
      if (posee) { coups = R.coups(d.avant).concat(R.coups(S.mis).map(function (c) { return { t: c.t + R.duree(d.avant), dur: c.dur }; }), R.coups(d.apres).map(function (c) { return { t: c.t + R.duree(d.avant) + d.trou, dur: c.dur }; })); }
      else coups = R.coups(d.mesure);
      $('#ruban').innerHTML = ''; $('#ruban').classList.toggle('montre', visuel() && !posee);
      for (k = 0; k < avant; k++) p.son(k ? 'tic' : 'tac', k * per, 1);
      for (k = 0; k < d.temps; k++) (function (k) {
        p.son('tic', (avant + k) * per, 0.4);
        p.voir((avant + k) * per, function () { $$('#reperes > i').forEach(function (e, i) { e.classList.toggle('la', i === k); }); });
      })(k);
      coups.forEach(function (c) {
        p.son(inst, (avant + c.t) * per, 0.9, c.dur * per * 0.92);
        p.voir((avant + c.t) * per, function () { trace(c.t, c.dur * 0.92, d.temps); });
      });
      p.voir((avant + d.temps + 0.3) * per, function () { S.joue = false; $$('#reperes > i').forEach(function (e) { e.classList.remove('la'); }); if (puis) puis(); });
    },
    demarrer: function (d) { if (d.genre === 'dictee') T.ecrire.ecouter(false); },
    poser: function (f, b) {
      var S = jeu.S, d = jeu.d, reste = d.trou - R.duree(S.mis);
      if (S.verifie) return;
      if (R.FIG[f].temps > reste) { secoue(b); rate(); aide(reste > 0 ? 'Trop long\u00a0! Il reste ' + reste + ' temps à remplir.' : 'La mesure est pleine.'); return; }
      S.mis.push(f); sons.pose(); T.ecrire.dessine();
      if (R.duree(S.mis) === d.trou) { S.verifie = true; $('#gomme').disabled = true; plusTard(T.ecrire.verifier, 450); }
    },
    verifier: function () {
      var S = jeu.S, d = jeu.d, i, faux = -1;
      if (R.duree(S.mis) !== d.trou) { S.verifie = false; return; }
      if (d.genre === 'dictee') {
        for (i = 0; i < Math.max(S.mis.length, d.mesure.length); i++) if (S.mis[i] !== d.mesure[i]) { faux = i; break; }
        if (faux < 0) { $$('#trou .carte').forEach(function (c) { c.classList.add('ok'); }); return gagne($('#portee')); }
        $$('#trou .carte').forEach(function (c, k) { c.classList.add(k < faux ? 'ok' : 'ko'); });
        rate(); secoue($('#trou')); aide('Au temps ' + (R.duree(S.mis.slice(0, faux)) + 1) + ', tu as écrit ' + R.ECRIT[S.mis[faux]] + '. Écoute ce que joue la trompette à cet endroit.',
          function () { S.mis = S.mis.slice(0, faux); S.verifie = false; T.ecrire.dessine(); T.ecrire.ecouter(false); });
        return;
      }
      if (d.cartes && S.mis.length !== d.cartes) {
        $$('#trou .carte').forEach(function (c) { c.classList.add('ko'); });
        rate(); secoue($('#trou')); aide('Le compte est bon, mais il faut exactement ' + (d.cartes === 1 ? 'une seule carte. Quelle figure dure ' + d.trou + ' temps à elle seule\u00a0?' : d.cartes + ' cartes, qui font ' + d.trou + ' temps à elles ' + (d.cartes === 3 ? 'trois.' : 'deux.')));
        plusTard(function () { S.mis = []; S.verifie = false; T.ecrire.dessine(); }, 1500);
        return;
      }
      $$('#trou .carte').forEach(function (c) { c.classList.add('ok'); });
      jeu.bloque = true;
      T.ecrire.ecouter(true, function () { jeu.bloque = false; gagne($('#portee')); });
    }
  };

  /* ───────── T.grille : composer sa boucle, la fanfare la joue ───────── */
  var FANFARE = { tambour: 'ours', clave: 'chat', maracas: 'grenouille', cloche: 'lapin' };
  T.grille = {
    monter: function (d) {
      var g = jeu.grille;
      jeu.S = { joue: false };
      scene.innerHTML = '<div class="fanfare" id="fanfare">' + R.RANGS.map(function (r) { return '<span data-r="' + r + '">' + D.bete(FANFARE[r]) + '<i>' + D.instrument(r) + '</i></span>'; }).join('') + '</div>' +
        '<div class="grille" id="grille"><div class="rang nums"><span class="lab"></span><div class="cases">' + fois(8, function (i) { return '<i class="' + (i % 2 ? 'et' : '') + '">' + (i % 2 ? '·' : i / 2 + 1) + '</i>'; }) + '</div></div>' +
        R.RANGS.map(function (r, j) {
          return '<div class="rang' + (r === d.rang ? ' vise' : '') + '" data-r="' + r + '" style="--c:' + COUL[j] + '"><span class="lab">' + D.instrument(r) + '<b>' + R.INSTR[r].court + '</b></span><div class="cases">' +
            fois(8, function (i) { return '<button type="button" class="case' + (i % 2 ? ' et' : '') + '" data-r="' + r + '" data-i="' + i + '" aria-pressed="' + (g[r][i] ? 'true' : 'false') + '" aria-label="' + R.INSTR[r].court + ', ' + (i % 2 ? 'après le temps ' + ((i + 1) / 2) : 'temps ' + (i / 2 + 1)) + '"></button>'; }) + '</div></div>';
        }).join('') + '</div>';
      bas.innerHTML = bouton('fanfarer', '', 'joue', 'Faire jouer la fanfare') + bouton('vider', 'clair', 'vide', 'Tout effacer');
      $('#grille').addEventListener('click', function (ev) {
        var b = ev.target.closest && ev.target.closest('.case'); if (!b || b.tagName !== 'BUTTON' || jeu.bloque) return;
        audio();
        var r = b.getAttribute('data-r'), i = +b.getAttribute('data-i');
        g[r][i] = g[r][i] ? 0 : 1; b.setAttribute('aria-pressed', g[r][i] ? 'true' : 'false');
        if (g[r][i]) { tout2suite(r, 0.9); bat(b, 'pop'); }
      });
      $('#fanfarer').addEventListener('click', function () { audio(); T.grille.jouer(); });
      $('#vider').addEventListener('click', function () {
        audio(); if (jeu.bloque || jeu.S.joue) return;
        R.RANGS.forEach(function (r) { if (d.regle === 'libre' || r === d.rang) g[r] = [0, 0, 0, 0, 0, 0, 0, 0]; });
        $$('#grille button.case').forEach(function (b) { b.setAttribute('aria-pressed', g[b.getAttribute('data-r')][+b.getAttribute('data-i')] ? 'true' : 'false'); });
      });
    },
    jouer: function () {
      var S = jeu.S, d = jeu.d, g = jeu.grille, p, pas = 60 / d.bpm / 2, n = R.PAS * (d.regle === 'libre' ? 2 : 1), s;
      if (S.joue || jeu.bloque) return;
      S.joue = true; p = Piste();
      for (s = 0; s < n; s++) (function (s) {
        var i = s % R.PAS;
        R.RANGS.forEach(function (r) { if (g[r][i]) p.son(r, s * pas, r === 'maracas' ? 0.7 : 0.9); });
        p.voir(s * pas, function () {
          $$('#grille .case, #grille .nums i').forEach(function (c) { c.classList.remove('la'); });
          $$('#grille .rang').forEach(function (rg) { var c = $$('.cases > *', rg)[i]; if (c) c.classList.add('la'); });
          R.RANGS.forEach(function (r) { if (g[r][i]) { bat($('#fanfare [data-r="' + r + '"]')); bat($('#grille .rang[data-r="' + r + '"] .lab')); } });
        });
      })(s);
      p.voir(n * pas + 0.15, function () {
        S.joue = false;
        $$('#grille .la').forEach(function (c) { c.classList.remove('la'); });
        var j = R.jugerGrille(d, g);
        S.dernier = j;
        if (j.ok) { if (d.regle === 'libre') { memo.boucle = g; noter(); } return gagne($('#grille')); }
        rate(); secoue(j.rang ? $('#grille .rang[data-r="' + j.rang + '"]') : $('#grille')); aide(d.aide);
      });
    },
    demarrer: function () { var b = $('#fanfarer'); if (b) b.classList.add('pret'); }
  };

  /* ───────── la fête ───────── */
  var feteDit = '';
  function feter() {
    silence();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, total = chars.length, raison, suite = -1;
    if (!deja) { try { if (joueur()) JR.resultat(jeu.refus <= 3 && jeu.fautes <= 14); } catch (e) { /* sans joueur */ } memo.fait[age].push(a.id); }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    nb = memo.fait[age].length;
    // tous les trois chars terminés : un paquet de cartes, une seule fois par palier et par âge
    raison = 'rythmes-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    chars.forEach(function (x, i) { if (suite < 0 && !estFait(x)) suite = i; });
    var tous = nb === total && !deja;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + D.perroquet(true) + '</div><div class="etoiles" aria-hidden="true"><i>★</i><i>★</i><i>★</i></div>' +
      '<h2>' + (tous ? 'Tout le défilé est passé\u00a0!' : 'Bravo\u00a0!') + '</h2><p>' + (tous ? 'Tu as mené toute la fanfare en rythme.' : 'Char réussi\u00a0: ' + a.nom.replace(/\u00a0\?$/, '') + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' chars réussis\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quelle belle fanfare\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suite >= 0 ? '<button type="button" class="btn" id="suivant">Char suivant</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versDefile">Le défilé</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    feteDit = 'Bravo\u00a0! ' + (tous ? 'Tout le défilé est passé\u00a0!' : 'Char réussi\u00a0!') + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0! Pour l’ouvrir, touche le bouton jaune.' : '') +
      (age !== 4 ? '' : suite >= 0 ? ' Pour le char suivant, touche le bouton rose.' : ' Touche un bouton blanc pour rejouer.');
    aLHeure(function () { dire(feteDit); }, 2000);          // après la fanfare
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suite); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versDefile').addEventListener('click', function () { audio(); defile(a.id); });
    var b = $('#suivant') || $('#versDefile'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#chars').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.char'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  $('#maison').addEventListener('click', function () { audio(); if (ecran() === 'defile') accueil(); else defile(); });
  // Réécouter la consigne : ce qui jouait s'arrête, la voix parle seule, puis l'exercice repart où il en était.
  function redire() {
    audio();
    if (ecran() === 'defile') return dire(defileDit());
    if (ecran() === 'fete') return dire(feteDit);
    if (!jeu.d || jeu.bloque || jeu.S.verifie) return;
    var S = jeu.S, phrase = texte.className ? texte.textContent : jeu.d.voix;
    silence(); S.joue = false; S.piste = null; if (S.phase) S.phase = 'attente';
    $$('.la', scene).forEach(function (e) { e.classList.remove('la'); }); $$('.tenu', scene).forEach(function (e) { e.classList.remove('tenu'); }); $$('.pad').forEach(function (e) { e.classList.remove('atoi'); });
    dire(phrase, function () { if (jeu.T.demarrer) jeu.T.demarrer(jeu.d); });
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () {
    memo.muet = !memo.muet; noter(); majSon(); audio();
    if (maitre) maitre.gain.value = memo.muet ? 0 : 0.9;
    if (memo.muet) chut();
    if (ecran() === 'jeu' && !jeu.bloque) presenter(); else if (!memo.muet) tout2suite('clave', 0.8);     // le défi repart : rideau ouvert et lumières si le son est coupé
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape' && ecran() !== 'accueil') { if (ecran() === 'defile') accueil(); else defile(); return; }
    if (ev.repeat || ev.ctrlKey || ev.metaKey || ev.altKey || ecran() !== 'jeu' || !jeu.T || !jeu.T.touche) return;
    var k = ev.key.toLowerCase(), a = document.activeElement;
    if (k === ' ' && a && a !== document.body && /^(BUTTON|A)$/.test(a.tagName)) return;      // la barre d'espace appartient d'abord au bouton choisi
    if (k === ' ' || k === 'f' || k === 'j') { ev.preventDefault(); audio(); jeu.T.touche(k === ' ' ? 'espace' : k, ev); }
  });
  document.addEventListener('visibilitychange', function () {       // l'onglet se cache : la musique s'arrête ; il revient : le défi repart
    if (ecran() !== 'jeu' || !jeu.d) { if (document.hidden) chut(); return; }
    if (document.hidden) silence(); else if (jeu.bloque) suivant(); else presenter();
  });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });

  // l'accueil : un dessin par âge, et Samba entre les deux
  $('#age4 .dessin').innerHTML = D.vignette('pulse'); $('#age7 .dessin').innerHTML = D.vignette('figures');
  $('#accueil .chef').innerHTML = D.perroquet(false); $('#tete').innerHTML = D.tete();
  majSon(); accueil();

  // pour les essais automatiques (?essai) : où en est le jeu, et à quels instants il attend une frappe
  if (ESSAI) window.Carnaval = {
    etat: function () {
      var d = jeu.d, S = jeu.S || {}, e = { ecran: ecran(), age: age, act: jeu.act && jeu.act.id, k: jeu.k, n: jeu.defis.length, bloque: jeu.bloque, rates: jeu.rates, fautes: jeu.fautes, visuel: visuel(), audio: !!(ctx && ctx.state === 'running') };
      if (!d || e.ecran !== 'jeu') return e;
      e.t = d.t; e.genre = d.genre || ''; e.rep = d.rep; e.phase = S.phase || ''; e.joue = !!S.joue; e.dernier = S.dernier || null; e.maintenant = performance.now();
      if (d.t === 'pulsation' && S.piste) { e.per = S.per * 1000; e.temps0 = S.piste.ms(d.contre ? S.per / 2 : 0); e.compte = S.n; e.but = d.but; }
      if (d.t === 'echo') { e.coups = d.coups; e.per = S.per * 1000; }
      if (d.t === 'frappe') { e.att = S.att; e.per = S.per * 1000; if (S.piste) e.temps0 = S.piste.ms((d.compte || 4) * S.per); }
      if (d.t === 'ecrire') { e.mesure = d.mesure; e.ids = d.ids || null; e.trou = d.trou; e.cartes = d.cartes; e.mis = S.mis; e.verifie = !!S.verifie; }
      if (d.t === 'grille') { e.regle = d.regle; e.rang = d.rang; e.cases = d.cases; e.solution = d.solution; e.grille = jeu.grille; }
      return e;
    }
  };
})();
