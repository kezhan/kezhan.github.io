// Les olympiades des animaux : le jeu. Les épreuves sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit moteur par sorte de manche
// (T.choix, T.tri, T.ordre, T.suite, T.pouls, T.moment, T.lancer, T.sprint, T.depart, T.chrono, T.parcours, T.lacets).
// Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Olympiades, D = window.Dessins, X = window.Terrains, K = D.K, G = D.G;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : toutes les épreuves ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'olympiades-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, etoiles: { 4: {}, 7: {}, 9: {} }, paquets: {}, muet: false };
  function connus(t, a) { var vus = {}; return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && M.MISSIONS[a].some(function (m) { return m.id === id; }); vus[id] = 1; return bon; }); }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      [4, 7, 9].forEach(function (a) { var e = lu.etoiles && lu.etoiles[a]; memo.fait[a].forEach(function (id) { var v = e && +e[id]; memo.etoiles[a][id] = v >= 1 && v <= 3 ? Math.round(v) : 1; }); });
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
  var ctx = null;
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
  }
  function note(f, quand, dur, type, vol, vers) {
    if (memo.muet || !ctx) return;
    var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + 0.05);
  }
  function souffle(quand, dur, freq, vol) {
    if (memo.muet || !ctx) return;
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.2; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    pas: function () { note(180, 0, 0.07, 'triangle', 0.14, 120); souffle(0, 0.04, 1500, 0.06); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    saut: function () { note(260, 0, 0.32, 'sine', 0.16, 900); },
    lance: function () { souffle(0, 0.3, 1200, 0.12); note(500, 0, 0.3, 'sine', 0.06, 240); },
    boum: function () { note(70, 0, 0.16, 'sine', 0.3, 45); note(60, 0.16, 0.14, 'sine', 0.2, 40); },
    pan: function () { souffle(0, 0.18, 900, 0.3); note(140, 0, 0.12, 'square', 0.1, 60); },
    bip: function () { note(880, 0, 0.18, 'square', 0.06); },
    sifflet: function () { note(2300, 0, 0.3, 'square', 0.04); note(2380, 0, 0.3, 'sine', 0.08); },
    geste: function (i) { cloche([523.3, 659.3, 784, 987.8][i % 4], 0, 0.4, 0.1); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    bravo: function () {
      var air = [[523.3, 1], [523.3, 1], [523.3, 1], [784, 3], [698.5, 1], [659.3, 1], [587.3, 1], [1046.5, 4]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function pourVoix(t) { return String(t).replace(/<[^>]+>/g, '').replace(/[«»]/g, '').replace(/(\d),(\d{1,2})\u00a0s\b/g, '$1 secondes $2').replace(/(\d),(\d{1,2})\u00a0m\b/g, '$1 mètres $2').replace(/−/g, ' moins '); }
  function dire(txt) {
    jeu.parle = txt || '';
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, pourVoix(txt)) : pourVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 200) : ms); minuteries.push(id); return id; }
  function toutArreter() {
    tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel();
    if (jeu.T && jeu.T.fin) jeu.T.fin(); jeu.T = null; jeu.S = null; jeu.bloque = false;
  }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function secoue(elt) { if (!elt || !elt.classList) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt || !elt.classList) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function attr(s) { return String(s).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function maintenant() { return performance.now(); }
  function place(elt, x, y) { if (elt) elt.setAttribute('transform', 'translate(' + (Math.round(x * 10) / 10) + ' ' + (Math.round(y * 10) / 10) + ')'); }
  function bouton(mot) { return '<button type="button" class="action">' + mot + '</button>'; }

  /* ───────── les écrans ───────── */
  var age = 4, missions = M.MISSIONS[4];
  var jeu = { m: null, k: -1, i: 0, d: null, T: null, S: null, erreurs: 0, gagnee: false, bloque: false, vus: {}, rnd: Math.random, parle: '' };
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte'), btnSuite = $('#suite');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'stade', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && nom !== 'accueil' && age !== 4;   // l'accueil se réécoute, et à 4 ans la carte et la fête aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function grade() { var nb = memo.fait[age].length, r = Math.floor(nb / missions.length * 4); return { rang: r, nom: M.GRADES[r] }; }

  var BONJOUR = 'Bonjour\u00a0! Je suis Bondi, la grenouille championne. Viens sur la pelouse, ou sur la ligne de départ.';
  function accueil() {
    toutArreter(); jeu.d = null; hors = BONJOUR;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + M.MISSIONS[a].length; });
    montrer('accueil');
  }
  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= M.MISSIONS[a].length; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; missions = M.MISSIONS[a]; document.body.dataset.age = a; document.body.dataset.serie = a;
    $('#plusFacile').hidden = a === 4; $('#plusDifficile').hidden = a === 9 || a === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    stade(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis une épreuve.') : 'Bienvenue aux olympiades des animaux\u00a0! Je suis Bondi, la grenouille. Touche la première épreuve.');
  }
  function stade(nouveau, muet) {
    toutArreter(); jeu.d = null;
    var prochain = -1, g = grade();
    missions.forEach(function (m, i) { if (prochain < 0 && !estFait(m)) prochain = i; });
    $('#epreuves').innerHTML = missions.map(function (m, i) {
      var fait = estFait(m), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme', e = memo.etoiles[age][m.id] || 0;
      return '<button type="button" class="mission ' + etat + (nouveau === m.id ? ' nouveau' : '') + (e ? ' e' + e : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') + ' style="--teinte:' + m.teinte + '"' +
        ' aria-label="' + (i + 1) + '. ' + attr(m.nom) + (fait ? ' (réussie, ' + e + ' étoile' + (e > 1 ? 's' : '') + ')' : etat === 'ferme' ? ' (pas encore ouverte)' : '') + '">' +
        '<span class="image">' + D.un(m.ico) + '</span><span class="nom">' + m.nom + '</span>' +
        (fait ? '<span class="etoiles3" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? ' class="or"' : '') + '>★</i>'; }).join('') + '</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"><svg viewBox="0 0 24 24"><path d="M7 11V8a5 5 0 0 1 10 0v3" fill="none"/><rect x="5" y="11" width="14" height="10" rx="2.5"/></svg></span>' : '') + '</button>';
    }).join('');
    $('#epreuves').dataset.n = missions.length;
    $('#grade').innerHTML = '<b>' + g.nom + '</b> · ' + memo.fait[age].length + ' / ' + missions.length;
    montrer('stade');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis une épreuve pour rejouer.' : 'Touche l’épreuve entourée de jaune.'; if (age === 4 && !muet) dire(hors);
    var b = $('#epreuves .prochain') || $('#epreuves .mission'); if (b) b.focus({ preventScroll: true });
  }

  function majPts() { $('#pts').innerHTML = jeu.m.manches.map(function (x, i) { return '<i class="' + (i < jeu.i ? 'ok' : i === jeu.i ? 'ici' : '') + '"></i>'; }).join(''); }
  function humeur(h) { $('#tete').innerHTML = D.svg(D.tete('grenouille', h)); }
  // ce que dit Bondi : classe '' (la consigne), 'aide' (on s'est trompé), 'su' (la manche est réussie)
  function poser(txt, cls, parle) { texte.textContent = txt; texte.className = cls || ''; if (parle !== false) dire(parle || txt); else jeu.parle = txt; }
  function lancer(k) {
    toutArreter();
    jeu.m = missions[k]; jeu.k = k; jeu.i = 0; jeu.erreurs = 0; jeu.vus = {};
    jeu.rnd = GRAINE ? M.alea(+GRAINE * 1000 + age * 100 + k) : Math.random;
    $('#titre').textContent = jeu.m.nom;
    montrer('jeu'); manche();
  }
  function manche() {
    toutArreter();
    var d = M.concret(jeu.m.manches[jeu.i], jeu.rnd, jeu.vus);
    jeu.d = d; jeu.gagnee = false; jeu.S = null; jeu.T = T[d.t];
    btnSuite.hidden = true; scene.innerHTML = ''; bas.innerHTML = ''; scene.className = 't-' + d.t; bas.className = 't-' + d.t; scene.removeAttribute('data-vide');
    majPts(); humeur('');
    var plus = jeu.T.debut(d) || '';
    poser(d.txt, '', d.txt + (plus ? ' ' + plus : ''));
    var a = $('.action', bas); if (a) a.focus({ preventScroll: true });
  }
  function faute(aide, elt) {
    jeu.erreurs++; sons.oups(); secoue(elt); humeur('oups');
    poser(aide || 'Pas tout à fait. Essaie encore\u00a0!', 'aide');
    plusTard(function () { if (!jeu.gagnee) humeur(''); }, 1400);
  }
  function gagne(elt, mot) {
    if (jeu.gagnee) return;
    jeu.gagnee = true; jeu.bloque = false; sons.oui(); humeur('joie');
    if (elt && elt.getBoundingClientRect) { var r = elt.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14); }
    poser(mot || jeu.d.savoir, 'su', (mot || jeu.d.savoir) + (age === 4 ? ' Touche la flèche pour continuer.' : ''));
    $$('.action', bas).forEach(function (b) { b.disabled = true; });
    btnSuite.hidden = false; btnSuite.focus({ preventScroll: true });
  }
  function suite() { if (!jeu.gagnee) return; jeu.i++; if (jeu.i >= jeu.m.manches.length) feter(); else manche(); }

  var T = {};
  /* ───────── choix : une question, deux à quatre réponses ───────── */
  function tableau(d) {
    var t = d.table, col = [['or', 'or'], ['ar', 'argent'], ['br', 'bronze']];
    return '<table class="medailles"><thead><tr><th></th>' + col.map(function (c) { return '<th><span class="dessin" role="img" aria-label="' + c[1] + '">' + D.un(c[1]) + '</span></th>'; }).join('') + (t.total ? '<th class="tot">Total</th>' : '') + '</tr></thead><tbody>' +
      t.eq.map(function (e, i) {
        return '<tr' + (d.cible === e.a ? ' class="cible"' : '') + '><th><span class="dessin">' + D.un(e.a) + '</span><span class="eq">' + e.nom + '</span></th>' +
          col.map(function (c) { var trou = t.trou && t.trou[0] === i && t.trou[1] === c[0]; return '<td' + (trou ? ' class="trou">?' : '>' + e[c[0]]) + '</td>'; }).join('') + (t.total ? '<td class="tot">' + M.total(e) + '</td>' : '') + '</tr>';
      }).join('') + '</tbody></table>';
  }
  // une grille de nombres : une ligne par animal, par équipe ou par épreuve
  function grilleHtml(t) {
    return '<table class="medailles grille"><thead><tr><th></th>' + t.tetes.map(function (x) { return '<th>' + x + '</th>'; }).join('') + '</tr></thead><tbody>' + t.lignes.map(function (l) {
      return '<tr><th><span class="dessin">' + D.un(l[0]) + '</span><span class="eq">' + l[1] + '</span></th>' + l.slice(2).map(function (c) { return '<td' + (c === '?' ? ' class="trou"' : '') + '>' + c + '</td>'; }).join('') + '</tr>'; }).join('') + '</tbody></table>';
  }
  T.choix = {
    debut: function (d) {
      scene.innerHTML = d.vue ? '<div class="vue">' + D.vue(d.vue) + '</div>' : d.table ? tableau(d) : d.grille ? grilleHtml(d.grille) : d.img ? '<div class="vue image">' + D.un(d.img) + '</div>' : '<div class="vue image">' + D.svg(D.bondi(''), '0 0 100 150') + '</div>';
      var imgs = d.rep.every(function (r) { return r.img; });
      var courts = d.rep.every(function (r) { return r.mot.length <= 8; });
      bas.innerHTML = '<div class="reps ' + (imgs ? 'tuiles' : courts ? 'courts' : 'textes') + '" data-n="' + d.rep.length + '">' + d.rep.map(function (r, k) {
        return '<button type="button" class="option" data-k="' + k + '">' + (r.img ? '<span class="dessin">' + D.un(r.img) + '</span>' : '') + '<span class="mot">' + r.mot + '</span></button>';
      }).join('') + '</div>';
    },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('option')) return;
      var r = d.rep[+b.dataset.k];
      if (r.ok) { b.classList.add('bon'); $$('.option', bas).forEach(function (x) { if (x !== b) x.disabled = true; }); gagne(b); }
      else { b.classList.add('faux'); b.disabled = true; faute(r.aide, b); }
    },
    solution: function (d) { var bon = [], faux = []; d.rep.forEach(function (r, k) { (r.ok ? bon : faux).push(k); }); return { sorte: 'choix', bon: bon, faux: faux }; }
  };

  /* ───────── tri : une carte à la fois, deux cases ───────── */
  T.tri = {
    debut: function (d) {
      jeu.S = { i: 0 };
      scene.innerHTML = '<div class="pile"><div class="carte" id="carte"></div><div class="reste" id="reste"></div></div>';
      bas.innerHTML = '<div class="bacs">' + d.bacs.map(function (b) { return '<button type="button" class="bac" data-b="' + b.id + '"><span class="dessin">' + D.un(b.img) + '</span><span class="mot">' + b.mot + '</span></button>'; }).join('') + '</div>';
      this.carte(d, true);
      return d.cartes[0].mot + '.';
    },
    carte: function (d, premier) {
      var c = d.cartes[jeu.S.i], e = $('#carte');
      e.innerHTML = (c.img ? '<span class="dessin">' + D.un(c.img) + '</span>' : '') + '<span class="mot">' + c.mot + '</span>'; e.className = 'carte' + (c.img ? '' : ' ecrite'); pop(e);
      $('#reste').innerHTML = d.cartes.map(function (x, k) { return '<i class="' + (k < jeu.S.i ? 'ok' : k === jeu.S.i ? 'ici' : '') + '"></i>'; }).join('');
      if (!premier) { poser(d.txt, '', false); dire(c.mot + '.'); jeu.parle = d.txt + ' ' + c.mot + '.'; }
    },
    clic: function (b, d) {
      if (jeu.gagnee || jeu.bloque || !b.classList.contains('bac')) return;
      var S = jeu.S, c = d.cartes[S.i], moi = this;
      if (b.dataset.b !== c.bac) { faute(d.aide, $('#carte')); return; }
      sons.pose(); pop(b); S.i++;
      if (S.i >= d.cartes.length) { $('#reste').innerHTML = d.cartes.map(function () { return '<i class="ok"></i>'; }).join(''); $('#carte').classList.add('rangee'); gagne(b); return; }
      jeu.bloque = true; $('#carte').classList.add('rangee');
      plusTard(function () { jeu.bloque = false; moi.carte(d); }, 380);
    },
    solution: function (d) { var c = d.cartes[Math.min(jeu.S.i, d.cartes.length - 1)]; return { sorte: 'tri', bon: c.bac, faux: d.bacs.filter(function (b) { return b.id !== c.bac; }).map(function (b) { return b.id; }) }; }
  };

  /* ───────── ordre : poser chaque carte à sa place (classement, podium, relais, étapes) ───────── */
  T.ordre = {
    debut: function (d) {
      jeu.S = { pose: d.places.map(function () { return null; }), fixe: {} };
      scene.innerHTML = d.vue ? '<div class="vue">' + D.vue(d.vue) + '</div>' : d.indices ? '<ul class="indices">' + d.indices.map(function (x) { return '<li>' + x.mot + '</li>'; }).join('') + '</ul>' : '';
      if (!scene.innerHTML) scene.dataset.vide = '1';
      this.rendre(d);
    },
    carte: function (c) { return '<span class="dessin">' + D.un(c.img) + '</span><span class="mot">' + c.mot + '</span>' + (c.val ? '<span class="val">' + c.val + '</span>' : ''); },
    rendre: function (d, garde) {
      var S = jeu.S, moi = this, ordre = d.forme === 'podium' ? [1, 0, 2] : d.places.map(function (x, i) { return i; });
      var parId = {}; d.cartes.forEach(function (c) { parId[c.id] = c; });
      bas.innerHTML = '<div class="places ' + (d.forme || 'ligne') + '" data-n="' + d.places.length + '">' + ordre.map(function (p) {
        var id = S.pose[p];
        return '<button type="button" class="place' + (id ? ' pleine' : '') + (id && S.fixe[p] ? ' fixe' : '') + '" data-p="' + p + '" aria-label="Place ' + d.places[p] + (id ? ' : ' + attr(parId[id].mot) : ', vide') + '"' + (id && S.fixe[p] ? ' disabled' : '') + '>' +
          '<span class="dessus">' + (id ? moi.carte(parId[id]) : '') + '</span><span class="rang">' + d.places[p] + '</span></button>';
      }).join('') + '</div><div class="pioche" data-n="' + d.cartes.length + '">' + d.cartes.map(function (c) {
        var prise = S.pose.indexOf(c.id) >= 0;
        return '<button type="button" class="carte' + (prise ? ' prise' : '') + '" data-id="' + c.id + '"' + (prise ? ' disabled aria-hidden="true"' : '') + '>' + moi.carte(c) + '</button>';
      }).join('') + '</div>';
      if (garde) { var f = $(garde, bas); if (f && !f.disabled) f.focus({ preventScroll: true }); }
    },
    clic: function (b, d) {
      if (jeu.gagnee || jeu.bloque) return;
      var S = jeu.S, moi = this, p;
      if (b.classList.contains('carte')) {
        p = S.pose.indexOf(null); if (p < 0) return;
        S.pose[p] = b.dataset.id; sons.pose(); this.rendre(d);
        var reste = $('.pioche .carte:not(.prise)', bas); if (reste) reste.focus({ preventScroll: true });
        if (S.pose.indexOf(null) < 0) { jeu.bloque = true; plusTard(function () { moi.verifier(d); }, 420); }
      } else if (b.classList.contains('place')) {
        p = +b.dataset.p; if (!S.pose[p] || S.fixe[p]) return;
        S.pose[p] = null; sons.tic(); this.rendre(d, '.place[data-p="' + p + '"]');
      }
    },
    verifier: function (d) {
      var S = jeu.S, faux = 0;
      jeu.bloque = false;
      S.pose.forEach(function (id, p) { if (id === d.bon[p]) S.fixe[p] = 1; else { S.pose[p] = null; faux++; } });
      this.rendre(d);
      if (!faux) { $$('.place', bas).forEach(pop); gagne($('.places', bas)); }
      else { faute(d.aide, $('.places', bas)); var c = $('.pioche .carte:not(.prise)', bas); if (c) c.focus({ preventScroll: true }); }
    },
    solution: function (d) { return { sorte: 'ordre', bon: d.bon, pose: jeu.S.pose.slice() }; }
  };

  /* ───────── suite : l'échauffement, refaire les gestes dans l'ordre montré ───────── */
  T.suite = {
    debut: function (d) {
      var g = Object.keys(M.GESTES), moi = this;
      jeu.S = { k: 0, pret: false };
      scene.innerHTML = '<div class="demo"><div class="ecran" id="ecran"></div><div class="fil" id="fil"></div></div>';
      bas.innerHTML = '<div class="gestes">' + g.map(function (x, i) { return '<button type="button" class="geste" data-g="' + x + '" data-i="' + i + '" aria-label="' + attr(M.GESTES[x]) + '"><span class="dessin">' + D.svg(G[x]) + '</span></button>'; }).join('') +
        '</div><button type="button" class="btn clair petit" id="revoir">Revoir</button>';
      this.fil(d); this.attente();
      plusTard(function () { moi.montre(d); }, 2600);
    },
    attente: function () { $('#ecran').innerHTML = D.svg(D.bondi(''), '0 0 100 150'); },
    fil: function (d) { $('#fil').innerHTML = d.gestes.map(function (x, i) { return '<i class="' + (i < jeu.S.k ? 'ok' : '') + '"></i>'; }).join(''); },
    montre: function (d) {
      var S = jeu.S, moi = this, g = Object.keys(M.GESTES), pas = 1050;
      S.pret = false; S.k = 0; S.tour = (S.tour || 0) + 1; var t = S.tour; this.fil(d); bas.classList.add('regarde');
      d.gestes.forEach(function (x, i) {
        plusTard(function () { if (jeu.S !== S || S.tour !== t || jeu.gagnee) return; var e = $('#ecran'); e.innerHTML = D.svg(G[x]); pop(e); sons.geste(g.indexOf(x)); $$('#fil i').forEach(function (z, k) { z.className = k === i ? 'ici' : ''; }); }, i * pas);
      });
      plusTard(function () { if (jeu.S !== S || S.tour !== t || jeu.gagnee) return; moi.attente(); moi.fil(d); S.pret = true; bas.classList.remove('regarde'); if (texte.className !== 'aide') poser('À toi\u00a0! Touche les gestes dans le même ordre.', '', age === 4 ? undefined : false); }, d.gestes.length * pas);
    },
    clic: function (b, d) {
      var S = jeu.S, moi = this;
      if (jeu.gagnee) return;
      if (b.id === 'revoir') { if (S.pret) { sons.tic(); this.montre(d); } return; }
      if (!b.classList.contains('geste') || !S.pret) return;
      var x = b.dataset.g;
      if (x === d.gestes[S.k]) {
        S.k++; sons.geste(+b.dataset.i); pop(b); var e = $('#ecran'); e.innerHTML = D.svg(G[x]); pop(e); this.fil(d);
        if (S.k >= d.gestes.length) gagne(e);
      } else { S.pret = false; faute(d.aide, b); plusTard(function () { moi.montre(d); }, 1500); }
    },
    solution: function (d) { return { sorte: 'suite', gestes: d.gestes, k: jeu.S.k, pret: jeu.S.pret }; }
  };

  /* ───────── pouls : compter les battements du cœur ───────── */
  T.pouls = {
    debut: function (d) {
      var moi = this, n = d.n, ch = [d.de, d.de + 1, d.de + 2];
      jeu.S = { pret: false, tour: 0 };
      scene.innerHTML = '<div class="coeur" id="coeur">' + D.un('coeur') + '</div>';
      bas.innerHTML = '<div class="reps nombres" data-n="3">' + ch.map(function (v) { return '<button type="button" class="option" data-v="' + v + '" disabled><span class="mot">' + v + '</span></button>'; }).join('') + '</div><button type="button" class="btn clair petit" id="revoir" disabled>Réécouter</button>';
      plusTard(function () { moi.bat(d); }, 2800);
    },
    bat: function (d) {
      var S = jeu.S, t = ++S.tour, i, c = $('#coeur');
      S.pret = false; $$('button', bas).forEach(function (b) { b.disabled = true; });
      for (i = 0; i < d.n; i++) plusTard(function () { if (jeu.S !== S || S.tour !== t) return; sons.boum(); c.classList.remove('bat'); void c.getBoundingClientRect(); c.classList.add('bat'); }, i * d.tempo);
      plusTard(function () { if (jeu.S !== S || S.tour !== t || jeu.gagnee) return; S.pret = true; $$('button', bas).forEach(function (b) { if (!b.classList.contains('faux')) b.disabled = false; }); var o = $('.option:not(:disabled)', bas); if (o) o.focus({ preventScroll: true }); }, d.n * d.tempo + 200);
    },
    clic: function (b, d) {
      if (jeu.gagnee || !jeu.S.pret) return;
      if (b.id === 'revoir') { this.bat(d); return; }
      if (!b.classList.contains('option')) return;
      if (+b.dataset.v === d.n) { b.classList.add('bon'); $$('button', bas).forEach(function (x) { if (x !== b) x.disabled = true; }); gagne(b, d.n + ' battements. ' + d.savoir); }
      else { b.classList.add('faux'); b.disabled = true; faute('Ce n’est pas ' + b.dataset.v + '. Touche « Réécouter » et compte encore.', b); }
    },
    solution: function (d) { return { sorte: 'pouls', bon: d.n, faux: d.n === d.de ? d.n + 1 : d.n - 1, pret: jeu.S.pret }; }
  };

  /* ───────── les épreuves d'adresse : une boucle d'animation commune ───────── */
  function boucle(S, f) { (function tourne() { S.raf = requestAnimationFrame(function () { if (jeu.S !== S) return; f(maintenant()); tourne(); }); })(); }
  function finBoucle() { if (jeu.S && jeu.S.raf) cancelAnimationFrame(jeu.S.raf); }
  function espace(ev) { return (ev.key === ' ' || ev.key === 'Enter') && !(ev.target.closest && ev.target.closest('button, a')); }

  /* ───────── moment : appuyer quand le coureur est dans la zone (saut en longueur, en hauteur, passage du témoin) ───────── */
  T.moment = {
    debut: function (d) {
      var S = jeu.S = { large: 1, duree: d.duree, t0: maintenant() + 900, x: -10, fini: false, zc: d.mode === 'relais' ? 112 : d.mode === 'hauteur' ? 86 : 110 }, moi = this;
      var s = d.mode === 'relais' ? X.piste({ mur: 40, a: 86, b: 110, n: 4 }) : X.elan(d.mode);
      if (d.mode === 'longueur') s += '<rect id="sable" y="84" height="28" fill="url(#t-sable)" stroke="' + K.bois2 + '"/><rect id="zone" y="86" height="24" fill="' + K.blanc + '" stroke="#fffdf6" stroke-width="1.4"/><rect id="limite" y="86" height="24" width="4" fill="' + K.rouge + '" stroke="none"/>';
      if (d.mode === 'hauteur') s += '<rect id="zone" y="86" height="24" fill="' + K.vert + '" stroke="#fffdf6" stroke-width="1.4"/><g id="barre">' + X.sautoir() + '</g>';
      if (d.mode === 'relais') s += '<rect id="zone" y="86" height="24" fill="' + K.jaune + '" stroke="#fffdf6" stroke-width="1.4"/><g id="ami">' + X.ombre(19, 52, 13) + D.ici(0, 0, 0.38, D.athlete('lapin')) + '</g>';
      s += '<g id="ombre">' + X.ombre(0, 100, 13) + '</g><g id="coureur">' + (d.mode === 'relais' ? D.ici(0, 0, 0.38, D.athlete('renard', { temoin: true })) : D.ici(0, 0, 0.36, D.bondi(''))) + '</g>';
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 200 120') + '</div>';
      bas.innerHTML = bouton(d.mode === 'relais' ? 'Donne\u00a0!' : 'Saute\u00a0!');
      this.zone(d);
      boucle(S, function (t) { moi.image(d, t); });
    },
    bornes: function (d) { var S = jeu.S, w = d.zone * 200 * S.large; return [S.zc - w / 2, S.zc + w / 2]; },
    zone: function (d) {
      var z = this.bornes(d), e = $('#zone', scene);
      e.setAttribute('x', z[0]); e.setAttribute('width', z[1] - z[0]);
      if (d.mode === 'longueur') { $('#limite', scene).setAttribute('x', z[1]); $('#sable', scene).setAttribute('x', z[1] + 4); $('#sable', scene).setAttribute('width', Math.max(0, 196 - z[1])); }
      if (d.mode === 'hauteur') place($('#barre', scene), z[1] + 12, 0);
      if (d.mode === 'relais') place($('#ami', scene), z[1] - 12, 100 - 53);
    },
    image: function (d, t) {
      var S = jeu.S, k, h = d.mode === 'relais' ? 53 : 54;
      if (S.anim) {
        k = borne((t - S.anim.t) / 750, 0, 1);
        if (d.mode === 'relais') { place($('#ami', scene), S.anim.ami + k * 80, 100 - 53); place($('#coureur', scene), S.anim.x + k * 10 - 19, 100 - h); }
        else place($('#coureur', scene), S.anim.x + k * (S.anim.vers - S.anim.x) - 18, 100 - h - Math.sin(k * Math.PI) * (d.mode === 'hauteur' ? 56 : 36) - (d.mode === 'hauteur' ? k * 12 : 0));
        place($('#ombre', scene), d.mode === 'relais' ? S.anim.x + k * 10 : S.anim.x + k * (S.anim.vers - S.anim.x), d.mode === 'hauteur' ? -k * 10 : 0);
        if (k >= 1) { S.anim = null; S.arret = true; gagne($('#coureur', scene)); }
        return;
      }
      if (S.arret) return;
      var cycle = S.duree + 700, ph = (t - S.t0) % cycle; if (t < S.t0) ph = 0;
      S.x = -10 + Math.min(1, ph / S.duree) * 215;
      place($('#coureur', scene), S.x - 18, 100 - h - Math.abs(Math.sin(ph / 110)) * 3); place($('#ombre', scene), S.x, 0);
    },
    bon: function (d) { var S = jeu.S, z = this.bornes(d); return !S.fini && S.x >= z[0] + 1 && S.x <= z[1] - 1; },
    dedans: function (d) { var S = jeu.S, z = this.bornes(d); return S.x >= z[0] && S.x <= z[1]; },
    appui: function (d) {
      var S = jeu.S, z = this.bornes(d);
      if (jeu.gagnee || S.fini) return;
      if (this.dedans(d)) {
        S.fini = true; if (d.mode === 'relais') { sons.pose(); $('#ami', scene).innerHTML = X.ombre(19, 52, 13) + D.ici(0, 0, 0.38, D.athlete('lapin', { temoin: true, h: 'joie' })); $('#coureur', scene).innerHTML = D.ici(0, 0, 0.38, D.athlete('renard', { h: 'joie' })); } else sons.saut();
        S.anim = { t: maintenant(), x: S.x, ami: z[1] - 12, vers: d.mode === 'hauteur' ? z[1] + 64 : Math.min(186, z[1] + 34 + (z[1] - S.x)) };
        return;
      }
      var tot = S.x < z[0], quoi = d.mode === 'relais' ? 'Roux n’était pas encore dans la zone jaune.' : d.mode === 'hauteur' ? 'Bondi n’était pas encore sur la marque verte.' : 'Bondi n’était pas encore sur la planche blanche.';
      faute(tot ? 'Trop tôt\u00a0! ' + quoi + ' On recommence.' : 'Trop tard\u00a0! ' + (d.mode === 'relais' ? 'Roux a dépassé la zone jaune.' : d.mode === 'hauteur' ? 'Bondi a dépassé la marque verte.' : 'Bondi a dépassé la planche\u00a0: le saut est mordu.') + ' On recommence.', $('.action', bas));
      S.large = Math.min(2, S.large + 0.25); S.duree *= 1.12; S.t0 = maintenant() + 700; this.zone(d);
    },
    touche: function (ev, d) { if (espace(ev)) { this.appui(d); return true; } return false; },
    fin: finBoucle,
    solution: function (d) { var S = jeu.S; return { sorte: 'adresse', bon: this.bon(d), mauvais: !S.fini && !S.anim && !S.arret && !this.dedans(d) && maintenant() > S.t0 }; }
  };

  /* ───────── lancer : doser sa force, appuyer quand la flèche est dans le vert ───────── */
  T.lancer = {
    debut: function (d) {
      var S = jeu.S = { tol: d.tol, periode: d.periode, t0: maintenant(), g: 0, vol: null }, moi = this, xT = this.x(d.cible);
      var seau = d.decor === 'seau' ? X.seau(xT) : null, s = X.lancer(this.x) + D.ici(4, 46, 0.36, D.bondi('')) + (seau ? seau.derriere : X.cible(xT)) +
        '<g id="balle">' + D.C(0, 0, 5, K.jaune, D.S(K.noir, 2)) + '</g>' + (seau ? seau.devant : '');
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 200 120') + '</div>';
      bas.innerHTML = '<div class="jauge" aria-hidden="true"><i class="doux">doucement</i><i class="fort">fort</i><i class="vert" id="vert"></i><i class="curseur" id="curseur"></i></div>' + bouton('Lance\u00a0!');
      place($('#balle', scene), 34, 66); this.vert(d);
      boucle(S, function (t) { moi.image(d, t); });
    },
    x: function (g) { return 62 + g * 124; },
    vert: function (d) { var S = jeu.S, a = borne(d.cible - S.tol, 0, 1), b = borne(d.cible + S.tol, 0, 1), v = $('#vert'); v.style.left = a * 100 + '%'; v.style.width = (b - a) * 100 + '%'; },
    image: function (d, t) {
      var S = jeu.S, k, x1;
      if (S.vol) {
        k = borne((t - S.vol.t) / 650, 0, 1); x1 = this.x(S.vol.g);
        place($('#balle', scene), 34 + (x1 - 34) * k, 66 + (S.vol.ok && d.decor === 'seau' ? 16 : 31) * k - Math.sin(k * Math.PI) * 46);
        if (k >= 1) {
          var v = S.vol; S.vol = null;
          if (v.ok) { S.arret = true; gagne($('#balle', scene)); }
          else {
            faute(v.g < d.cible ? 'Pas assez fort\u00a0! La balle tombe avant. Vise le vert.' : 'Trop fort\u00a0! La balle va trop loin. Vise le vert.', $('.jauge', bas));
            S.tol = Math.min(0.3, S.tol + 0.04); S.periode *= 1.1; S.t0 = maintenant(); this.vert(d);
            var moi = this; plusTard(function () { if (jeu.S === S && !S.vol && !jeu.gagnee) place($('#balle', scene), 34, 66); }, 700);
          }
        }
        return;
      }
      if (S.arret) return;
      var f = ((t - S.t0) / S.periode) % 1; S.g = 1 - Math.abs(2 * f - 1);
      $('#curseur').style.left = S.g * 100 + '%';
    },
    bon: function (d) { var S = jeu.S; return !S.vol && !S.arret && Math.abs(S.g - d.cible) <= S.tol * 0.75; },
    appui: function (d) {
      var S = jeu.S; if (jeu.gagnee || S.vol || S.arret) return;
      sons.lance(); S.vol = { t: maintenant(), g: S.g, ok: Math.abs(S.g - d.cible) <= S.tol };
      if (S.vol.ok) S.vol.g = S.vol.g * 0.3 + d.cible * 0.7;
    },
    touche: function (ev, d) { if (espace(ev)) { this.appui(d); return true; } return false; },
    fin: finBoucle,
    solution: function (d) { var S = jeu.S; return { sorte: 'adresse', bon: this.bon(d), mauvais: !S.vol && !S.arret && Math.abs(S.g - d.cible) > S.tol + 0.04 }; }
  };

  /* ───────── sprint : appuyer vite pour courir, ou doucement pour traverser la poutre ───────── */
  T.sprint = {
    debut: function (d) {
      var S = jeu.S = { n: 0, dernier: 0, presse: 0 }, lent = d.mode === 'lent';
      var s = lent ? X.poutre()
        : X.piste({ mur: 26, a: 99.6, b: 120.6, n: 6, depart: 40, chiffres: 58, arrivee: 176 }) + '<g id="rival" class="glisse">' + X.ombre(17, 46, 12) + D.ici(0, 0, 0.34, D.athlete('tortue')) + '</g>';
      s += '<g id="coureur" class="glisse">' + (lent ? '' : X.ombre(18, 53, 13)) + '<g id="tangue">' + D.ici(0, 0, 0.36, D.bondi('')) + '</g></g>';
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 200 120') + '</div>';
      bas.innerHTML = bouton(lent ? 'Un pas' : 'Cours\u00a0!');
      this.image(d);
      if (!lent) { var r = $('#rival', scene); r.style.transform = 'translate(4px, 16px)'; plusTard(function () { r.style.transitionDuration = d.pas * 0.55 + 's'; r.style.transform = 'translate(128px, 16px)'; }, 400); }
    },
    image: function (d) { var p = jeu.S.n / d.pas, c = $('#coureur', scene); c.style.transform = d.mode === 'lent' ? 'translate(' + (10 + p * 150) + 'px, 31px)' : 'translate(' + (4 + p * 166) + 'px, 58px)'; },
    appui: function (d) {
      var S = jeu.S, t = maintenant(), tg = $('#tangue', scene);
      if (jeu.gagnee) return;
      if (d.mode === 'lent' && S.dernier && t - S.dernier < 400) {
        S.dernier = t; S.presse++; tg.classList.remove('tangue'); void tg.getBoundingClientRect(); tg.classList.add('tangue'); sons.tic();
        if (S.presse >= 2) { S.presse = 0; faute(d.aide, $('.action', bas)); }
        return;
      }
      S.dernier = t; S.n++; sons.pas(); this.image(d);
      if (S.n >= d.pas) gagne($('#coureur', scene));
    },
    touche: function (ev, d) { if (espace(ev)) { this.appui(d); return true; } return false; },
    solution: function (d) { return { sorte: 'sprint', mode: d.mode, reste: d.pas - jeu.S.n }; }
  };

  /* ───────── depart : attendre le feu vert ───────── */
  T.depart = {
    debut: function (d) {
      jeu.S = { vert: false, id: 0 };
      var s = X.piste({ mur: 38, a: 92, b: 113, n: 4, depart: 52, chiffres: 72 }) + X.starter(D, 92, 52, 0.29) + X.feu(118, 6, 64, 38, 53) + X.blocs(20, 103) + '<circle id="feuR" cx="138" cy="25" r="12" stroke="none"/><circle id="feuV" cx="162" cy="25" r="12" stroke="none"/>' +
        '<g id="coureur" class="glisse">' + X.ombre(18, 53, 13) + D.ici(0, 0, 0.36, D.bondi('')) + '</g>';
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 200 120') + '</div>';
      bas.innerHTML = bouton('Pars\u00a0!');
      $('#coureur', scene).style.transform = 'translate(12px, 50px)';
      this.attente();
    },
    feu: function () { var v = jeu.S.vert; $('#feuR', scene).setAttribute('fill', v ? '#5b5566' : K.rouge); $('#feuV', scene).setAttribute('fill', v ? K.vert : '#5b5566'); $('#drapeau', scene).classList.toggle('leve', v); },
    attente: function () {
      var S = jeu.S, moi = this;
      S.vert = false; this.feu(); clearTimeout(S.id);
      S.id = plusTard(function () { if (jeu.S !== S || jeu.gagnee) return; S.vert = true; moi.feu(); sons.pan(); }, 1800 + Math.random() * 1800);
    },
    appui: function (d) {
      var S = jeu.S; if (jeu.gagnee) return;
      if (!S.vert) { faute(d.aide, $('.action', bas)); this.attente(); return; }
      var c = $('#coureur', scene); c.style.transitionDuration = '.7s'; c.style.transform = 'translate(150px, 50px)'; sons.pas();
      gagne(c);
    },
    touche: function (ev, d) { if (espace(ev)) { this.appui(d); return true; } return false; },
    solution: function () { return { sorte: 'adresse', bon: jeu.S.vert, mauvais: !jeu.S.vert }; }
  };

  /* ───────── chrono : arrêter le chronomètre quand le coureur passe la ligne ───────── */
  T.chrono = {
    debut: function (d) {
      var S = jeu.S = { tol: d.tol, etat: 'attente', t0: 0, t: 0 }, moi = this;
      var s = X.piste({ mur: 36, a: 94, b: 116, n: 5, depart: 24, arrivee: 168 }) + '<g id="coureur">' + X.ombre(18, 52, 13) + D.ici(0, 0, 0.36, D.athlete('lapin')) + '</g>';
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 200 120') + '</div><div class="cadran" id="cadran">0,0 s</div>';
      bas.innerHTML = bouton('Stop\u00a0!');
      boucle(S, function (t) { moi.image(d, t); });
      this.pret(d, 2400);
    },
    pret: function (d, ms) {
      var S = jeu.S; S.etat = 'attente'; S.t = 0; $('#cadran').textContent = '0,0\u00a0s'; place($('#coureur', scene), 2, 52);
      plusTard(function () { if (jeu.S !== S || jeu.gagnee) return; S.etat = 'course'; S.t0 = maintenant(); sons.bip(); }, ms);
    },
    image: function (d, t) {
      var S = jeu.S; if (S.etat !== 'course') return;
      S.t = (t - S.t0) / 1000;
      $('#cadran').textContent = M.dix(Math.floor(S.t * 10)) + '\u00a0s';
      place($('#coureur', scene), 2 + S.t / d.duree * 150, 52 - Math.abs(Math.sin(S.t * 9)) * 3);
      if (S.t > d.duree + 2.5) this.rate(d, 1);
    },
    rate: function (d, sens) {
      var S = jeu.S; S.etat = 'pause';
      faute(sens < 0 ? 'Trop tôt\u00a0! Flèche n’avait pas encore passé la ligne. On recommence.' : 'Trop tard\u00a0! Flèche avait déjà passé la ligne. On recommence.', $('#cadran'));
      S.tol = Math.min(1.2, S.tol + 0.15); this.pret(d, 1600);
    },
    bon: function (d) { var S = jeu.S; return S.etat === 'course' && Math.abs(S.t - d.duree) <= S.tol * 0.5; },
    appui: function (d) {
      var S = jeu.S; if (jeu.gagnee || S.etat !== 'course') return;
      var e = S.t - d.duree;
      if (Math.abs(e) <= S.tol) { S.etat = 'fini'; sons.bip(); gagne($('#cadran'), 'Chrono arrêté à ' + M.dix(Math.floor(S.t * 10)) + '\u00a0s. ' + d.savoir); }
      else this.rate(d, e < 0 ? -1 : 1);
    },
    touche: function (ev, d) { if (espace(ev)) { this.appui(d); return true; } return false; },
    fin: finBoucle,
    solution: function (d) { var S = jeu.S; return { sorte: 'adresse', bon: this.bon(d), mauvais: S.etat === 'course' && S.t < d.duree - S.tol - 0.4 }; }
  };

  /* ───────── parcours : dessus, dessous, autour, entre ───────── */
  T.parcours = {
    debut: function (d) { this.rendre(d); return jeu.i ? '' : 'Touche le rond sur le bon chemin.'; },
    rendre: function (d, choisi) {
      scene.innerHTML = '<div class="vue">' + D.parcours(d.sc, choisi) + '</div>';
      $$('.pastille', scene).forEach(function (g) { g.setAttribute('aria-label', 'Passer ' + M.OU[g.dataset.r]); if (choisi) { g.removeAttribute('tabindex'); g.removeAttribute('role'); g.classList.add('finie'); } });
    },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('pastille')) return;
      var r = b.dataset.r;
      if (r === d.ou) { sons.saut(); this.rendre(d, r); gagne($('.vue', scene)); }
      else faute('Ce chemin-là passe ' + M.OU[r] + '. Écoute encore\u00a0: ' + d.txt, b);
    },
    solution: function (d) { return { sorte: 'parcours', bon: d.ou, faux: Object.keys(D.CHEMINS[d.sc]).filter(function (k) { return k !== d.ou; }) }; }
  };

  /* ───────── lacets : passer le lacet de trou en trou ───────── */
  var TROUS = [[42, 38], [42, 74], [72, 38], [72, 74], [102, 38], [102, 74]];
  T.lacets = {
    debut: function (d) { jeu.S = { k: 0 }; this.rendre(d); },
    rendre: function () {
      var k = jeu.S.k, i, s = X.banc() + '<g transform="translate(3 6)" opacity=".28">' + D.P('M9 56Q9 11 60 13L113 17Q156 21 156 56Q156 91 113 95L60 99Q9 101 9 56Z', '#3a1d0c', D.T) + '</g>' + D.P('M9 56Q9 11 60 13L113 17Q156 21 156 56Q156 91 113 95L60 99Q9 101 9 56Z', K.creme) + D.P('M14 56Q14 16 60 18L112 22Q150 26 150 56Q150 86 112 90L60 94Q14 96 14 56Z', K.rouge) + D.L('M22 40Q30 24 60 24L108 28M22 72Q30 88 60 88L108 84', '#ff9a90', 1.6 + '" stroke-dasharray="4 4') + D.P('M118 24Q150 28 150 56Q150 84 118 88Q132 56 118 24Z', K.blanc) + D.L('M134 38Q141 56 134 74', K.gris, 2) + D.P('M30 56Q30 36 50 34L108 38Q116 56 108 74L50 78Q30 76 30 56Z', K.creme) + D.P('M58 45H106Q111 56 106 67H58Q50 56 58 45Z', '#ffe1ad', D.S(K.bois, 1.5));
      for (i = 1; i < k && i < 6; i++) s += D.L('M' + TROUS[i - 1].join(' ') + 'L' + TROUS[i].join(' '), K.blanc, 6) + D.L('M' + TROUS[i - 1].join(' ') + 'L' + TROUS[i].join(' '), K.bleu, 3.5);
      if (k > 6) s += D.P('M114 56q-14-24-22-8q-4 10 22 8q-26 2-22 10q8 14 22-10z', K.bleu) + D.L('M114 56l12-10M114 56l12 10', K.bleu, 4);
      TROUS.forEach(function (t, j) {
        var fait = j < k;
        s += '<g' + (fait || k > 6 ? '' : ' role="button" tabindex="0"') + ' class="oeillet' + (j === k ? ' brille' : '') + (fait ? ' fait' : '') + '" data-k="' + j + '" aria-label="Trou ' + (j + 1) + '">' + D.C(t[0], t[1], 14, 'rgba(255,255,255,0)', D.T) + D.C(t[0], t[1], 7, fait ? K.bleu : K.blanc) + D.C(t[0], t[1], 2.5, K.noir, D.T) + '</g>';
      });
      if (k === 6) s += '<g role="button" tabindex="0" class="oeillet brille noeud" data-k="6" aria-label="Faire le nœud">' + D.C(128, 56, 15, K.jaune) + D.L('M120 56q8-12 8 0t8 0', K.noir, 3) + '</g>';
      scene.innerHTML = '<div class="vue">' + D.svg(s, '0 0 164 112') + '</div>';
    },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('oeillet')) return;
      var S = jeu.S, j = +b.dataset.k;
      if (j < S.k) return;
      if (j !== S.k) { faute(d.aide, b); return; }
      S.k++; sons.plop();
      if (S.k === 6) poser('Et maintenant, le nœud\u00a0! Touche le rond jaune.', '');
      if (S.k > 6) { this.rendre(d); gagne($('.vue', scene)); return; }
      this.rendre(d); var f = $('.oeillet.brille', scene); if (f && document.activeElement === document.body) f.focus({ preventScroll: true });
    },
    solution: function () { var k = jeu.S.k; return { sorte: 'lacets', bon: k, faux: k < 5 ? k + 1 : -1 }; }
  };

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var m = jeu.m, deja = estFait(m), paquet = '', offert = false, nb, raison, suivant = -1, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang;
    if (!deja) { try { if (joueur()) JR.resultat(jeu.erreurs <= (age === 9 ? 3 : 2)); } catch (err) { /* sans joueur */ } }     // avant noter() : la sauvegarde ferait compter la réussite deux fois
    if (!deja) memo.fait[age].push(m.id);
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0);
    nb = memo.fait[age].length;
    // toutes les trois épreuves réussies : un paquet de cartes, une seule fois par palier et par âge
    raison = 'olympiades-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (err) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    missions.forEach(function (x, i) { if (suivant < 0 && !estFait(x) && ouvert(i)) suivant = i; });
    var tout = nb === missions.length && !deja, g = grade(), promu = !deja && g.rang > avant;
    var titre = tout ? 'Tout le stade t’applaudit\u00a0!' : 'Épreuve réussie\u00a0!';
    var med = e === 3 ? 'or' : e === 2 ? 'argent' : 'bronze';
    $('#fete').innerHTML = '<div class="carton' + (offert ? ' garni' : '') + '"><div class="haut"><div class="chef">' + D.svg(D.bondi('joie'), '0 0 100 150') + '</div><div class="recompense" role="img" aria-label="Médaille ' + (med === 'or' ? 'd’or' : med === 'argent' ? 'd’argent' : 'de bronze') + '">' + D.un(med) + '</div></div>' +
      '<h2>' + titre + '</h2>' + (promu ? '<p class="promu">Tu deviens <b>' + g.nom + '</b>\u00a0!</p>' : '') + '<p class="retenir"><b>À retenir\u00a0:</b> ' + m.retenir + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' épreuves réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Épreuve suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versStade">Le stade</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + titre + ' Tu gagnes la médaille ' + (med === 'or' ? 'd’or' : med === 'argent' ? 'd’argent' : 'de bronze') + '.' + (promu ? ' Tu deviens ' + g.nom + '\u00a0!' : '') + ' À retenir\u00a0: ' + m.retenir + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.k); });
    $('#versStade').addEventListener('click', function () { audio(); stade(m.id); });
    var b = $('#suivant') || $('#versStade'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#epreuves').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); lancer(+b.getAttribute('data-i')); });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'stade') accueil(); else stade(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) dire(jeu.parle || texte.textContent);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  btnSuite.addEventListener('click', function () { audio(); suite(); });
  function clic(ev) {
    if (!jeu.T || !jeu.d || !ev.target.closest) return;
    var b = ev.target.closest('button, [role="button"]'); if (!b || b.disabled) return;
    audio();
    if (b.classList.contains('action')) { if (ev.detail === 0 && jeu.T.appui) jeu.T.appui(jeu.d); return; }   // au clavier ; au doigt, c'est pointerdown qui compte
    if (jeu.T.clic) jeu.T.clic(b, jeu.d);
  }
  scene.addEventListener('click', clic); bas.addEventListener('click', clic);
  // les boutons d'adresse réagissent dès que le doigt se pose, sans attendre qu'il se relève
  bas.addEventListener('pointerdown', function (ev) {
    var b = ev.target.closest && ev.target.closest('.action'); if (!b || b.disabled || !jeu.T || !jeu.d || !jeu.T.appui) return;
    audio(); pop(b); jeu.T.appui(jeu.d);
  });
  document.addEventListener('keydown', function (ev) {
    var ecran = document.body.dataset.ecran;
    if (ev.key === 'Escape' && ecran !== 'accueil') { if (ecran === 'stade') accueil(); else stade(); return; }
    if (ecran !== 'jeu' || !jeu.T || !jeu.d) return;
    if (ev.repeat && (ev.key === ' ' || ev.key === 'Enter')) { if (ev.target.closest && ev.target.closest('.action')) ev.preventDefault(); return; }
    if (jeu.T.touche && !jeu.gagnee && jeu.T.touche(ev, jeu.d)) { audio(); ev.preventDefault(); return; }
    // dans un dessin, Entrée ou Espace valent un clic
    var g = ev.target.closest && ev.target.closest('svg [role="button"]');
    if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); audio(); if (jeu.T.clic) jeu.T.clic(g, jeu.d); }
  });
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  $('#stade .chef').innerHTML = D.svg(D.tete('grenouille', 'joie'));
  majSon();
  AccueilOlympiades({ sons: sons, note: note, audio: audio, dire: dire, bonjour: function () { direHors(BONJOUR); } });
  M.jeu = jeu; M.solution = function () { return jeu.T && jeu.T.solution ? jeu.T.solution(jeu.d) : null; };
  accueil();
})();
