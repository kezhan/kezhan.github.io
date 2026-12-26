// La caserne des pompiers : le jeu. Les missions sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit moteur par sorte de manche
// (T.choix, T.tri, T.ordre, T.piece, T.lance, T.echelle, T.plan). Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Pompiers, D = window.Dessins, K = D.K, G = D.G;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : toutes les missions ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'pompiers-v1';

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

  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= M.MISSIONS[a].length; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }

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
  function souffle(quand, dur, freq, vol) {            // un bruit filtré : l'eau de la lance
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
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    cran: function () { note(520, 0, 0.06, 'triangle', 0.1); note(780, 0.05, 0.06, 'triangle', 0.08); },
    roule: function () { for (var i = 0; i < 4; i++) note(110 + i * 12, i * 0.07, 0.09, 'sawtooth', 0.05); },
    eau: function () { souffle(0, 0.22, 2600, 0.1); },
    pschitt: function () { souffle(0, 0.3, 4200, 0.14); note(900, 0, 0.12, 'sine', 0.05, 400); },
    miaou: function () { note(620, 0, 0.22, 'triangle', 0.12, 980); note(980, 0.2, 0.32, 'triangle', 0.12, 560); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 1.1, 0.12); },
    // les bruits à reconnaître : la sirène à deux tons des pompiers, une sonnette, un oiseau
    pinpon: function () { for (var i = 0; i < 3; i++) { note(435, i * 1.1, 0.52, 'square', 0.045); note(435, i * 1.1, 0.52, 'sine', 0.09); note(488, i * 1.1 + 0.55, 0.52, 'square', 0.045); note(488, i * 1.1 + 0.55, 0.52, 'sine', 0.09); } },
    sonnette: function () { for (var i = 0; i < 2; i++) { cloche(2100, i * 0.5, 0.45, 0.12); cloche(2100, i * 0.5 + 0.12, 0.4, 0.1); } },
    cuicui: function () { for (var i = 0; i < 4; i++) note(2600 + (i % 2) * 500, i * 0.22 + (i > 1 ? 0.2 : 0), 0.12, 'sine', 0.1, 3600 - (i % 2) * 700); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function pourVoix(t) { return String(t).replace(/<[^>]+>/g, '').replace(/[«»]/g, '').replace(/\b112\b/g, 'cent douze').replace(/\b114\b/g, 'cent quatorze'); }
  function dire(txt) {
    jeu.parle = txt || '';
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(pourVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 200) : ms); minuteries.push(id); return id; }
  function toutArreter() {
    tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel();
    if (jeu.T && jeu.T.fin) jeu.T.fin(); jeu.T = null; jeu.bloque = false;
  }
  function n(x) { return Math.round(x * 10) / 10; }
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
  var FLECHE = { h: 'M12 19V6M6 11.5l6-6 6 6', b: 'M12 5v13M6 12.5l6 6 6-6', g: 'M19 12H6M11.5 6l-6 6 6 6', d: 'M5 12h13M12.5 6l6 6-6 6' };
  function fleche(s) { return '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + FLECHE[s] + '" fill="none"/></svg>'; }

  /* ───────── les écrans ───────── */
  var age = 4, missions = M.MISSIONS[4];
  var jeu = { m: null, k: -1, i: 0, d: null, T: null, S: null, erreurs: 0, gagnee: false, bloque: false, vus: {}, rnd: Math.random, parle: '' };
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte'), btnSuite = $('#suite');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'caserne', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && (age !== 4 || nom === 'accueil');   // à 4 ans, la carte et la fête se réécoutent aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert(i) { return TOUT || estFait(missions[i]) || i <= memo.fait[age].length + 1; }
  function grade() { var nb = memo.fait[age].length, r = Math.floor(nb / missions.length * 4); return { rang: r, nom: M.GRADES[r][1] }; }

  function accueil() {
    toutArreter(); jeu.d = null;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + M.MISSIONS[a].length; });
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; missions = M.MISSIONS[a]; document.body.dataset.age = a; document.body.dataset.serie = a;
    $('#plusFacile').hidden = a === 4;
    caserne(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis une mission.') : 'Bienvenue à la caserne\u00a0! Je suis Pimpon. Touche la première mission.');
  }
  function caserne(nouveau, muet) {
    toutArreter(); jeu.d = null;
    var prochain = -1, g = grade();
    missions.forEach(function (m, i) { if (prochain < 0 && !estFait(m)) prochain = i; });
    $('#missions').innerHTML = missions.map(function (m, i) {
      var fait = estFait(m), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme', e = memo.etoiles[age][m.id] || 0;
      return '<button type="button" class="mission ' + etat + (nouveau === m.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') + ' style="--teinte:' + m.teinte + '"' +
        ' aria-label="' + (i + 1) + '. ' + attr(m.nom) + (fait ? ' (réussie, ' + e + ' étoile' + (e > 1 ? 's' : '') + ')' : etat === 'ferme' ? ' (pas encore ouverte)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span><span class="image">' + D.un(m.ico) + '</span><span class="nom">' + m.nom + '</span>' +
        (fait ? '<span class="etoiles3" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? ' class="or"' : '') + '>★</i>'; }).join('') + '</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"></span>' : '') + '</button>';
    }).join('');
    $('#missions').dataset.n = missions.length;
    $('#grade').innerHTML = '<span class="galons" aria-hidden="true">' + [0, 1, 2, 3].map(function (x) { return '<i' + (x < g.rang ? ' class="or"' : '') + '></i>'; }).join('') + '</span><b>' + g.nom + '</b> · ' + memo.fait[age].length + ' / ' + missions.length;
    $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    montrer('caserne');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis une mission pour rejouer.' : 'Touche la mission qui bouge.'; if (age === 4 && !muet) dire(hors);
    var b = $('#missions .prochain') || $('#missions .mission'); if (b) b.focus({ preventScroll: true });
  }

  function majPts() { $('#pts').innerHTML = jeu.m.manches.map(function (x, i) { return '<i class="' + (i < jeu.i ? 'ok' : i === jeu.i ? 'ici' : '') + '"></i>'; }).join(''); }
  function humeur(h) { $('#tete').innerHTML = D.svg(D.tete(h)); }
  // ce que dit Pimpon : classe '' (la consigne), 'aide' (on s'est trompé), 'info' (une explication), 'su' (la manche est réussie)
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
    bas.dataset.vide = bas.innerHTML ? '' : '1';
    poser(d.txt, '', (d.dire || d.txt) + (plus ? ' ' + plus : ''));
    if (jeu.T.dessine) jeu.T.dessine(d);
  }
  function faute(aide, elt) {
    jeu.erreurs++; sons.oups(); secoue(elt); humeur('oups');
    poser(aide || 'Pas tout à fait. Essaie encore\u00a0!', 'aide');
    plusTard(function () { if (!jeu.gagnee) humeur(''); }, 1400);
  }
  function gagne(elt) {
    if (jeu.gagnee) return;
    jeu.gagnee = true; jeu.bloque = false; sons.oui(); humeur('joie');
    if (elt && elt.getBoundingClientRect) { var r = elt.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14); }
    poser(jeu.d.savoir, 'su', jeu.d.savoir + (age === 4 ? ' Touche la flèche pour continuer.' : ''));
    btnSuite.hidden = false; btnSuite.focus({ preventScroll: true });
  }
  function suite() { if (!jeu.gagnee) return; jeu.i++; if (jeu.i >= jeu.m.manches.length) feter(); else manche(); }

  var T = {};
  // un plan qu'on lit sans le toucher : « vous êtes ici » en rouge, les sorties numérotées
  function vuePlan(id) {
    var p = M.lirePlan(id), nu = {}, dit = [], s = '', murs = '', x, y, IM = { F: 'fumee', R: 'rassemblement' };
    M.sorties(id).forEach(function (e, i) { nu[e.x + ',' + e.y] = i + 1; dit.push('sortie ' + (i + 1)); });
    for (y = 0; y < p.h; y++) for (x = 0; x < p.w; x++) {
      var t = p.cases[y][x], X = x * 100, Y = y * 100, no = nu[x + ',' + y];
      s += D.R(X, Y, 100, 100, t === 'o' || t === 'R' ? '#bfe3a4' : t === 'F' ? '#dfe3e6' : no ? '#d3f0d8' : '#fff8ea', 0, D.T) + D.L('M' + X + ' ' + Y + 'h100v100', 'rgba(0,0,0,.09)', 2);
      if (IM[t]) s += '<g transform="translate(' + (X + 12) + ' ' + (Y + 12) + ') scale(.76)">' + D.TRAIT + G[IM[t]] + '</g></g>';
      if (t === 'D') s += D.C(X + 50, Y + 50, 27, '#fff', D.T) + D.C(X + 50, Y + 50, 20, K.rouge, D.T);
      if (no) s += D.C(X + 50, Y + 50, 38, K.vert2, D.T) + '<text x="' + (X + 50) + '" y="' + (Y + 69) + '" text-anchor="middle" font-size="54" font-weight="800" fill="#fff" stroke="none">' + no + '</text>';
      if (!p.ouvert(x, y, 1, 0)) murs += 'M' + (X + 100) + ' ' + Y + 'v100'; if (!p.ouvert(x, y, 0, 1)) murs += 'M' + X + ' ' + (Y + 100) + 'h100';
      if (!x) murs += 'M0 ' + Y + 'v100'; if (!y) murs += 'M' + X + ' 0h100';
    }
    return '<div class="vueplan"><svg viewBox="-6 -6 ' + (p.w * 100 + 12) + ' ' + (p.h * 100 + 12) + '" role="img" aria-label="Plan de l’étage : ' + dit.join(', ') + '">' + s + D.L(murs, K.noir, 9) + '</svg></div>';
  }
  /* ───────── choix : une question, deux à quatre réponses ───────── */
  T.choix = {
    debut: function (d) {
      var tuiles = age === 4 || d.tuiles;
      scene.innerHTML = (d.plan ? vuePlan(d.plan) : d.img ? '<div class="image">' + D.un(d.img) + '</div>' : '') +
        (d.son ? '<button type="button" class="hp" aria-label="Réécouter le bruit"><svg viewBox="0 0 24 24" aria-hidden="true"><path class="plein" d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12" fill="none"/></svg><span>' + M.SONS[d.son] + '</span></button>' : '');
      if (!scene.innerHTML) scene.dataset.vide = '1';
      bas.innerHTML = '<div class="options ' + (tuiles ? 'tuiles' : 'lignes') + '" data-n="' + d.options.length + '">' + d.options.map(function (o, k) {
        return '<button type="button" class="option" data-k="' + k + '"' + (o.mot ? '' : ' aria-label="' + attr(o.nom) + '"') + '>' + (o.img ? '<span class="im">' + D.un(o.img) + '</span>' : '') + (o.mot ? '<span class="mot">' + o.mot + '</span>' : '') + '</button>';
      }).join('') + '</div>';
      if (d.son) plusTard(function () { sons[d.son](); }, 2200);
      // à 4 ans, on ne sait pas lire : quand les images ne suffisent pas, les réponses sont dites aussi
      return age === 4 && d.img ? d.options.map(function (o) { return o.mot + '\u00a0?'; }).join(' Ou bien\u00a0: ') : '';
    },
    clic: function (b, d) {
      if (b.classList.contains('hp')) { sons[d.son](); pop(b); return; }
      if (!b.classList.contains('option') || jeu.gagnee) return;
      var o = d.options[+b.dataset.k];
      if (o.ok) {
        b.classList.add('ok'); $$('.option', bas).forEach(function (x) { if (x !== b) x.disabled = true; });
        if (d.apres) { $('.image', scene).innerHTML = D.un(d.apres); pop($('.image', scene)); }
        gagne(b);
      } else { b.classList.add('faux'); b.disabled = true; faute(o.aide, b); }
    },
    solution: function (d) { var r = { sorte: 'choix', bon: [], faux: [] }; d.options.forEach(function (o, k) { (o.ok ? r.bon : r.faux).push(k); }); return r; }
  };

  /* ───────── tri : une carte après l'autre, à ranger dans la bonne case ───────── */
  T.tri = {
    debut: function (d) {
      jeu.S = { k: 0 };
      bas.innerHTML = '<div class="bacs" data-n="' + d.bacs.length + '">' + d.bacs.map(function (b) {
        return '<button type="button" class="bac" data-b="' + b.id + '">' + (b.gros ? '<b class="gros">' + b.gros + '</b>' : '<span class="im">' + D.un(b.img) + '</span>') + '<span class="mot">' + b.mot + '</span></button>';
      }).join('') + '</div>';
      this.carte(d);
      return age === 4 ? d.items[0].mot + '.' : '';
    },
    carte: function (d) {
      var it = d.items[jeu.S.k];
      scene.innerHTML = '<div class="carte' + (it.img ? '' : ' ecrit') + '">' + (it.img ? '<span class="im">' + D.un(it.img) + '</span>' : '') + '<span class="mot">' + it.mot + '</span><span class="reste">' + (jeu.S.k + 1) + ' / ' + d.items.length + '</span></div>';
      pop($('.carte', scene));
    },
    clic: function (b, d) {
      if (!b.classList.contains('bac') || jeu.gagnee || jeu.bloque) return;
      var S = jeu.S, it = d.items[S.k], id = b.dataset.b, remarque = it.aussi && it.aussi[id], moi = this;
      if (id !== it.bac && !remarque) { faute(it.aide, b); return; }
      sons.plop(); pop(b); S.k++;
      var c = $('.carte', scene); if (c) c.classList.add('part');
      if (remarque) poser(remarque, 'info'); else if (texte.className) poser(d.txt, '', false);
      jeu.bloque = true;
      plusTard(function () {
        jeu.bloque = false;
        if (S.k >= d.items.length) { scene.innerHTML = '<div class="carte finie"><span class="im">' + D.un('oui') + '</span></div>'; gagne(scene.firstChild); return; }
        moi.carte(d);
        if (remarque) { /* on laisse lire la remarque */ } else if (age === 4) dire(d.items[S.k].mot);
      }, remarque ? 3200 : 450);
    },
    solution: function (d) {
      var it = d.items[jeu.S.k] || {}, ok = it.aussi ? Object.keys(it.aussi) : [];
      return { sorte: 'tri', bon: it.bac, aussi: ok, faux: d.bacs.map(function (b) { return b.id; }).filter(function (id) { return id !== it.bac && ok.indexOf(id) < 0; }) };
    }
  };

  /* ───────── ordre : toucher les cartes dans le bon ordre (la tenue du pompier, l'appel aux secours) ───────── */
  T.ordre = {
    debut: function (d) {
      jeu.S = { k: 0 };
      scene.innerHTML = d.habille ? '<div class="pompier">' + D.svg(D.pimpon('', {}), '0 0 100 150') + '</div>' : d.img ? '<div class="image">' + D.un(d.img) + '</div>' : '';
      if (!scene.innerHTML) scene.dataset.vide = '1';
      bas.innerHTML = '<div class="etapes ' + (d.habille ? 'tuiles' : 'lignes') + '" data-n="' + d.etapes.length + '">' + d.melange.map(function (k) {
        var e = d.etapes[k];
        return '<button type="button" class="etape" data-k="' + k + '"><i class="num"></i>' + (e.img ? '<span class="im">' + D.un(e.img) + '</span>' : '') + '<span class="mot">' + e.mot + '</span></button>';
      }).join('') + '</div>';
    },
    clic: function (b, d) {
      if (!b.classList.contains('etape') || b.classList.contains('fait') || jeu.gagnee) return;
      var S = jeu.S, k = +b.dataset.k;
      if (k !== S.k) {
        faute(d.etapes[S.k].indice || (S.k === 0 ? 'Pas encore. Cherche ce qui vient en tout premier.' : 'Pas encore. Que fait-on juste après l’étape ' + S.k + '\u00a0?'), b); return;
      }
      b.classList.add('fait'); $('.num', b).textContent = k + 1; if (!d.habille) b.style.order = k - 10;
      S.k++; sons.pose();
      if (d.habille) { var t = {}; d.etapes.slice(0, S.k).forEach(function (e) { t[e.id] = 1; }); $('.pompier', scene).innerHTML = D.svg(D.pimpon(S.k === d.etapes.length ? 'joie' : '', t), '0 0 100 150'); pop($('.pompier', scene)); }
      if (texte.className) poser(d.txt, '', false);
      if (S.k === d.etapes.length) gagne(d.habille ? $('.pompier', scene) : b); else if (d.habille && age === 4) dire(d.etapes[k].mot);
    },
    solution: function (d) { var k = jeu.S.k, autres = d.etapes.map(function (e, i) { return i; }).filter(function (i) { return i > k; }); return { sorte: 'ordre', bon: k, faux: autres }; }
  };

  /* ───────── piece : montrer ce qui est dangereux dans une pièce (à ranger à 4 ans, à repérer à 7 ans) ───────── */
  T.piece = {
    debut: function (d) {
      var p = M.PIECES[d.piece], objs = M.objetsDe(d.piece, d.mode), nb = objs.filter(function (o) { return o.d; }).length;
      jeu.S = { faits: {}, nb: nb, k: 0, objs: objs };
      scene.innerHTML = '<svg class="piece" viewBox="0 0 120 100" role="group" aria-label="' + attr(p.nom) + '">' + D.TRAIT.replace('"3"', '"1.1"') + D.FOND[d.piece] + (d.mode === 'ranger' ? D.etagere(p.haut[0], p.haut[1]) : '') + '</g>' +
        '<g class="ranges"></g>' + objs.map(function (o) {
          return '<g class="objet" data-id="' + o.id + '" tabindex="0" role="button" aria-label="' + attr(o.mot) + '" transform="translate(' + o.x + ' ' + o.y + ')"><rect class="zone" x="-.7" y="-.7" width="' + (o.s + 1.4) + '" height="' + (o.s + 1.4) + '" rx="3"/>' +
            '<g transform="scale(' + o.s / 100 + ')">' + D.TRAIT + G[o.img] + '</g></g></g>';
        }).join('') + '</svg>';
      bas.innerHTML = '<div class="compte"><span class="points"></span><b></b></div>';
      this.compte();
    },
    compte: function () {
      var S = jeu.S, s = ''; for (var i = 0; i < S.nb; i++) s += '<i' + (i < S.k ? ' class="ok"' : '') + '></i>';
      $('.points', bas).innerHTML = s; $('.compte b', bas).textContent = S.k + ' / ' + S.nb;
    },
    clic: function (b, d) {
      var g = b.closest('.objet'); if (!g || jeu.gagnee) return;
      var S = jeu.S, id = g.getAttribute('data-id'), o = S.objs.filter(function (x) { return x.id === id; })[0], p = M.PIECES[d.piece];
      if (S.faits[id]) return;
      if (!o.d) { faute(o.dit, g); return; }
      S.faits[id] = 1; S.k++; sons.pose(); humeur('');
      if (d.mode === 'ranger') {
        g.remove();
        $('.ranges', scene).insertAdjacentHTML('beforeend', '<g class="range" transform="translate(' + (p.haut[0] + 1.5 + (S.k - 1) * 11) + ' ' + (p.haut[1] + 4.5) + ') scale(.105)">' + D.TRAIT + G[{ bougie: 'bougieEteinte', briquet: 'briquetEteint' }[o.img] || o.img] + '</g></g>');
      } else {
        g.classList.add('trouve'); g.removeAttribute('tabindex');
        g.insertAdjacentHTML('beforeend', '<rect class="cerne" x="-1" y="-1" width="' + (o.s + 2) + '" height="' + (o.s + 2) + '" rx="4"/><g transform="translate(' + (o.s - 5) + ' -2) scale(.08)">' + D.TRAIT + G.oui + '</g></g>');
      }
      poser(o.dit, 'info'); this.compte();
      if (S.k === S.nb) { jeu.bloque = true; plusTard(function () { gagne($('.compte', bas)); }, 3400); }
    },
    solution: function () {
      var S = jeu.S;
      return { sorte: 'piece', bon: S.objs.filter(function (o) { return o.d && !S.faits[o.id]; }).map(function (o) { return o.id; }), faux: S.objs.filter(function (o) { return !o.d; }).map(function (o) { return o.id; }), attend: !!jeu.bloque };
    }
  };

  /* ───────── lance : viser les flammes en carton et les arroser (jeu d'adresse doux : rien ne presse, rien ne se perd) ───────── */
  T.lance = {
    debut: function (d) {
      var S = jeu.S = { cibles: [], tenu: false, x: 0, y: 0, w: 0, h: 0, raf: 0, pas: 0, t0: Date.now() };
      var debout = scene.clientHeight > scene.clientWidth;
      var places = debout ? [[0.24, 0.13], [0.74, 0.11], [0.5, 0.29], [0.22, 0.46], [0.78, 0.44]] : [[0.4, 0.2], [0.62, 0.16], [0.86, 0.22], [0.52, 0.54], [0.8, 0.58]];
      M.melange(places, jeu.rnd).slice(0, d.cibles).forEach(function (p, i) { S.cibles.push({ fx: p[0], fy: p[1], vie: 3, ph: jeu.rnd() * 6.28, dx: 0, i: i }); });
      scene.innerHTML = '<svg class="plein" role="group" aria-label="Le terrain d’entraînement"></svg>';
      var sv = $('svg', scene), moi = this;
      function point(ev) { var r = sv.getBoundingClientRect(); S.x = ev.clientX - r.left; S.y = ev.clientY - r.top; }
      sv.addEventListener('pointerdown', function (ev) {
        if (jeu.gagnee) return; audio(); ev.preventDefault(); point(ev); S.tenu = true;
        try { sv.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
        moi.arrose(d); clearInterval(S.pas); S.pas = setInterval(function () { if (S.tenu && !jeu.gagnee) moi.arrose(d); }, 230);
      });
      sv.addEventListener('pointermove', function (ev) { if (S.tenu) { point(ev); moi.vise(); } });
      ['pointerup', 'pointercancel'].forEach(function (e) { sv.addEventListener(e, function () { S.tenu = false; clearInterval(S.pas); var j = $('.jet', sv); if (j) j.setAttribute('opacity', '0'); }); });
      if (d.bouge && !CALME.matches) {
        var boucle = function () {
          var t = (Date.now() - S.t0) / 1000;
          S.cibles.forEach(function (c) { c.dx = Math.sin(t * 1.1 + c.ph) * 0.05 * S.w; var g = $('.cible[data-i="' + c.i + '"]', sv); if (g) g.setAttribute('transform', 'translate(' + n(c.fx * S.w + c.dx) + ' ' + n(c.fy * S.h) + ')'); });
          S.raf = requestAnimationFrame(boucle);
        };
        S.raf = requestAnimationFrame(boucle);
      }
    },
    fin: function () { var S = jeu.S; if (S) { cancelAnimationFrame(S.raf); clearInterval(S.pas); } },
    dessine: function () {
      var S = jeu.S, sv = $('svg', scene); if (!sv) return;
      var w = S.w = scene.clientWidth, h = S.h = scene.clientHeight, t = S.t = borne(Math.min(w, h) * 0.27, 66, 130), sol = h * 0.86, ph = Math.min(h * 0.48, w * 0.5), e = ph / 150;
      S.px = w * 0.03; S.py = h - ph - 4; S.mx = S.px + 75 * e; S.my = S.py + 104 * e; S.lg = ph * 0.34;
      sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
      var s = D.R(0, 0, w, n(sol), '#d7eefb', 0, D.T) + D.R(0, n(sol), w, n(h - sol), '#c9cfd4', 0, D.T) + D.L('M0 ' + n(sol) + 'H' + w, 'rgba(0,0,0,.15)', 2);
      s += D.R(n(w * 0.3), n(sol - h * 0.52), n(w * 0.72), n(h * 0.52), '#f0c9b0', 0, D.T) + D.R(n(w * 0.3), n(sol - h * 0.52), n(w * 0.72), n(h * 0.035), K.rouge2, 0, D.T);
      [0.4, 0.68].forEach(function (f) { s += D.R(n(w * f), n(sol - h * 0.36), n(w * 0.22), n(h * 0.36), '#d9453c', 4, D.T) + D.L('M' + n(w * f) + ' ' + n(sol - h * 0.24) + 'h' + n(w * 0.22) + 'M' + n(w * f) + ' ' + n(sol - h * 0.12) + 'h' + n(w * 0.22), 'rgba(255,255,255,.35)', 2); });
      s += D.nuage(w * 0.05, h * 0.02, Math.min(w, h) / 420, '#fff');
      S.cibles.forEach(function (c) {
        s += '<g class="cible' + (c.vie ? '' : ' eteinte') + '" data-i="' + c.i + '" transform="translate(' + n(c.fx * w + c.dx) + ' ' + n(c.fy * h) + ')"' + (c.vie ? ' tabindex="0" role="button" aria-label="Flamme en carton"' : '') + '>' + T.lance.flamme(c, t) + '</g>';
      });
      s += '<path class="jet" d="" fill="none" stroke="' + K.bleu + '" stroke-width="' + n(t * 0.13) + '" stroke-linecap="round" opacity="0"/><g class="gouttes"></g>';
      s += '<g transform="translate(' + n(S.px) + ' ' + n(S.py) + ') scale(' + n(e * 100) / 100 + ')">' + D.TRAIT + D.pimpon('joie') + '</g></g>';
      s += '<g class="tube" transform="translate(' + n(S.mx) + ' ' + n(S.my) + ') rotate(-35)">' + D.TRAIT + D.R(-6, -7 * e * 1.4, n(S.lg), n(14 * e * 1.4), K.rouge, 3) + D.R(n(S.lg - 2), n(-9 * e * 1.4), n(S.lg * 0.22), n(18 * e * 1.4), K.gris, 2) + '</g></g>';
      sv.innerHTML = s;
    },
    flamme: function (c, t) {
      if (!c.vie) return '<g opacity=".9">' + D.nuage(-t * 0.4, -t * 0.45, t / 125, '#fff') + '</g>' + D.L('M' + n(-t * 0.16) + ' 0l' + n(t * 0.12) + ' ' + n(t * 0.12) + 'l' + n(t * 0.22) + ' ' + n(-t * 0.26), K.vert, Math.max(4, t * 0.07));
      var k = (0.5 + c.vie / 6) * t / 100, zone = '<circle class="zone" r="' + n(Math.max(26, t * 0.55)) + '"/>';
      return zone + D.L('M0 ' + n(t * 0.3) + 'V' + n(t * 0.62), K.bois2, Math.max(4, t * 0.07)) + D.R(n(-t * 0.22), n(t * 0.6), n(t * 0.44), n(t * 0.08), K.bois2, 3, D.T) +
        '<g transform="translate(' + n(-50 * k) + ' ' + n(-56 * k) + ') scale(' + n(k * 100) / 100 + ')">' + D.TRAIT + D.P(D.FLAMME, K.orange) + D.P(D.COEUR, K.jaune, D.T) + D.C(42, 66, 3.2, K.noir, D.T) + D.C(58, 66, 3.2, K.noir, D.T) + D.L('M44 74q6 5 12 0', K.noir, 2.5) + '</g></g>';
    },
    vise: function () {
      var S = jeu.S, sv = $('svg', scene), a = Math.atan2(S.y - S.my, S.x - S.mx), bx = S.mx + Math.cos(a) * S.lg * 1.2, by = S.my + Math.sin(a) * S.lg * 1.2;
      var tube = $('.tube', sv), jet = $('.jet', sv); if (!tube) return;
      tube.setAttribute('transform', 'translate(' + n(S.mx) + ' ' + n(S.my) + ') rotate(' + n(a * 180 / Math.PI) + ')');
      jet.setAttribute('d', 'M' + n(bx) + ' ' + n(by) + 'Q' + n((bx + S.x) / 2) + ' ' + n(Math.min(by, S.y) - Math.abs(S.x - bx) * 0.18) + ' ' + n(S.x) + ' ' + n(S.y)); jet.setAttribute('opacity', '.85');
    },
    arrose: function (d, direct) {
      var S = jeu.S, sv = $('svg', scene), rayon = Math.max(30, S.t * 0.6), pres = null, dm = 1e9;
      this.vise();
      S.cibles.forEach(function (c) { if (!c.vie) return; var dist = Math.hypot(c.fx * S.w + c.dx - S.x, c.fy * S.h - S.y); if (dist < rayon && dist < dm) { dm = dist; pres = c; } });
      if (direct) pres = direct;
      if (!pres) { sons.eau(); return; }
      pres.vie--; sons.pschitt();
      var g = $('.cible[data-i="' + pres.i + '"]', sv);
      g.innerHTML = this.flamme(pres, S.t);
      if (!pres.vie) { g.classList.add('eteinte'); g.removeAttribute('tabindex'); g.removeAttribute('role'); sons.ding(); var r = g.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 8); }
      if (S.cibles.every(function (c) { return !c.vie; })) { S.tenu = false; clearInterval(S.pas); cancelAnimationFrame(S.raf); $('.jet', sv).setAttribute('opacity', '0'); gagne(); }
    },
    touche: function (ev, d) {
      var g = ev.target.closest && ev.target.closest('.cible'); if (!g || (ev.key !== 'Enter' && ev.key !== ' ')) return false;
      var S = jeu.S, c = S.cibles[+g.getAttribute('data-i')]; if (!c || !c.vie) return true;
      S.x = c.fx * S.w + c.dx; S.y = c.fy * S.h; this.arrose(d, c);
      plusTard(function () { var j = $('.jet', scene); if (j && !S.tenu) j.setAttribute('opacity', '0'); }, 300);
      return true;
    },
    solution: function () {
      var S = jeu.S, r = $('svg', scene).getBoundingClientRect();
      return { sorte: 'lance', cibles: S.cibles.filter(function (c) { return c.vie; }).map(function (c) { return { x: r.left + c.fx * S.w + c.dx, y: r.top + c.fy * S.h, vie: c.vie }; }), vide: { x: r.left + S.w * 0.5, y: r.top + S.h * 0.8 } };
    }
  };

  /* ───────── echelle : garer le camion sous le bon arbre, monter la grande échelle jusqu'au chat ───────── */
  var HAUT = 4;                                                        // le nombre de crans de la grande échelle
  T.echelle = {
    debut: function (d) {
      var arbres = M.melange(d.arbres === 1 ? [0] : [0, 1, 2], jeu.rnd), S = jeu.S = { n: d.arbres, pos: 0, L: 0, chats: [], cible: 0, anim: false };
      for (var i = 0; i < d.chats; i++) S.chats.push({ a: arbres[i], h: 2 + Math.floor(jeu.rnd() * (HAUT - 1)), etat: 'haut' });
      S.pos = d.arbres === 1 ? 0 : arbres[d.arbres - 1];             // le camion part sous un arbre sans chat
      scene.innerHTML = '<svg class="plein" role="img" aria-label="Le chat dans l’arbre"></svg>';
      function b(a, nom) { return '<button type="button" class="rond manette" data-a="' + a + '" aria-label="' + nom + '">' + fleche(a) + '</button>'; }
      bas.innerHTML = '<div class="manettes' + (d.arbres > 1 ? ' quatre' : '') + '">' + (d.arbres > 1 ? b('g', 'Avancer le camion à gauche') : '') + b('b', 'Descendre l’échelle') + b('h', 'Monter l’échelle') + (d.arbres > 1 ? b('d', 'Avancer le camion à droite') : '') + '</div>';
      var sv = $('svg', scene), moi = this;
      sv.addEventListener('click', function (ev) { var z = ev.target.closest('.arbre'); if (z && !S.anim && !jeu.gagnee) { var i = +z.getAttribute('data-i'); if (i !== S.pos) { S.pos = i; S.L = 0; sons.roule(); moi.dessine(d); } } });
    },
    dessine: function () {
      var S = jeu.S, sv = $('svg', scene); if (!sv) return;
      var w = scene.clientWidth, h = scene.clientHeight, sol = h * 0.9, u = Math.min((sol - h * 0.04) / (HAUT + 1.55), w / (S.n === 1 ? 4.4 : 8.6)), s;
      sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
      function ax(i) { return S.n === 1 ? w * 0.62 : w * (0.31 + 0.27 * i); }
      s = D.R(0, 0, w, n(sol), '#d7eefb', 0, D.T) + D.R(0, n(sol), w, n(h - sol), '#a9db8c', 0, D.T) + D.C(n(w * 0.08), n(h * 0.12), n(u * 0.42), K.jaune, D.T) + D.nuage(w * 0.2, h * 0.02, u / 90, '#fff');
      for (var i = 0; i < S.n; i++) {
        var x = ax(i), haut = sol - (HAUT + 0.75) * u;
        s += '<g class="arbre" data-i="' + i + '"><rect class="zone" x="' + n(x - 1.65 * u) + '" y="0" width="' + n(2.5 * u) + '" height="' + n(h) + '"/>' + D.R(n(x - u * 0.22), n(haut), n(u * 0.44), n(sol - haut), K.bois2, 4);
        for (var l = 2; l <= HAUT; l++) s += D.L('M' + n(x) + ' ' + n(sol - l * u + u * 0.14) + 'L' + n(x - u * 1.45) + ' ' + n(sol - l * u), K.bois2, n(Math.max(4, u * 0.16))) + D.C(n(x + u * 0.45), n(sol - l * u - u * 0.1), n(u * 0.4), K.vert, D.T);
        s += D.C(n(x), n(haut - u * 0.05), n(u * 0.8), K.vert) + D.C(n(x - u * 0.6), n(haut + u * 0.35), n(u * 0.5), K.vert) + D.C(n(x + u * 0.62), n(haut + u * 0.3), n(u * 0.52), K.vert) + '</g>';
      }
      // le camion et sa grande échelle, garés juste sous la branche
      var e = u * 0.019, lx = ax(S.pos) - u * 1.1, ty = sol - 48 * e, top = sol - (S.L ? S.L + 0.02 : 1.3) * u;
      s += D.L('M' + n(lx - u * 0.2) + ' ' + n(ty) + 'V' + n(top) + 'M' + n(lx + u * 0.2) + ' ' + n(ty) + 'V' + n(top), K.gris2, n(Math.max(3, u * 0.08)));
      for (var y = ty - u * 0.2; y > top + 2; y -= u * 0.3) s += D.L('M' + n(lx - u * 0.2) + ' ' + n(y) + 'h' + n(u * 0.4), K.gris2, n(Math.max(2.5, u * 0.06)));
      s += '<g transform="translate(' + n(lx - 38 * e) + ' ' + n(sol - 88 * e) + ') scale(' + n(e * 1000) / 1000 + ')">' + D.TRAIT + D.R(6, 40, 64, 36, K.rouge, 4) + D.R(66, 30, 28, 46, K.rouge, 6) + D.R(74, 37, 15, 15, K.ciel, 3) + D.R(74, 20, 10, 10, K.bleu, 4) +
        D.R(6, 60, 88, 6, K.jaune, 0, D.T) + D.C(26, 78, 10, K.noir) + D.C(26, 78, 4, K.gris, D.T) + D.C(74, 78, 10, K.noir) + D.C(74, 78, 4, K.gris, D.T) + '</g></g>';
      S.chats.forEach(function (c, k) {
        var cx, cy, t = u * 1.15;
        if (c.etat === 'haut') { cx = ax(c.a) - u * 1.1; cy = sol - c.h * u; } else if (c.etat === 'pris') { cx = lx; cy = top; } else { cx = u * (0.75 + k * 1.2); cy = sol + u * 0.12; }
        s += '<g transform="translate(' + n(cx - t / 2) + ' ' + n(cy - t * 0.93) + ') scale(' + n(t) / 100 + ')"><g class="minou' + (c.etat === 'haut' && k === S.cible ? ' appelle' : '') + '">' + D.TRAIT + G.chat + '</g></g></g>';
      });
      sv.innerHTML = s;
    },
    clic: function (b, d) { var m = b.closest('.manette'); if (m) this.action(m.dataset.a, d, m); },
    action: function (a, d, bouton) {
      var S = jeu.S, c = S.chats[S.cible], moi = this; if (S.anim || jeu.gagnee || !c) return;
      if (a === 'g' || a === 'd') {
        var p = borne(S.pos + (a === 'g' ? -1 : 1), 0, S.n - 1);
        if (p === S.pos || S.n === 1) { sons.tic(); secoue(bouton); return; }
        S.pos = p; S.L = 0; sons.roule();
      } else if (a === 'h') {
        if (S.L >= HAUT) {
          if (S.pos !== c.a) faute('Le chat n’est pas dans cet arbre. Avance le camion sous le bon arbre.', bouton); else sons.tic();
          return;
        }
        S.L++; sons.cran();
      } else if (a === 'b') { if (S.L <= 0) { sons.tic(); return; } S.L--; sons.cran(); }
      if (texte.className === 'aide') poser(d.txt, '', false);
      if (S.pos === c.a && S.L === c.h) {
        S.anim = true; c.etat = 'pris'; sons.miaou(); this.dessine(d);
        var descend = function () {
          if (S.L > 0) { S.L--; sons.cran(); moi.dessine(d); plusTard(descend, 170); return; }
          c.etat = 'sauve'; S.cible++; S.anim = false; moi.dessine(d);
          if (S.cible >= S.chats.length) gagne($('.manettes', bas)); else { sons.ding(); poser('Bravo\u00a0! Encore un chat à sauver.', 'info'); }
        };
        plusTard(descend, 500);
      } else this.dessine(d);
    },
    touche: function (ev, d) {
      var a = { ArrowUp: 'h', ArrowDown: 'b', ArrowLeft: 'g', ArrowRight: 'd' }[ev.key]; if (!a || ev.target === btnSuite) return false;
      this.action(a, d, $('.manette[data-a="' + a + '"]', bas)); return true;
    },
    solution: function () { var S = jeu.S, c = S.chats[S.cible] || {}; return { sorte: 'echelle', arbres: S.n, pos: S.pos, L: S.L, vaA: c.a, vaL: c.h, anim: S.anim, haut: HAUT }; }
  };

  /* ───────── plan : tracer le chemin d'évacuation, case par case, sans traverser la fumée ───────── */
  T.plan = {
    debut: function (d) {
      var p = M.lirePlan(d.plan), S = jeu.S = { p: p, chemin: [p.depart.slice()], refus: '', tenu: false }, moi = this;
      scene.innerHTML = '<svg class="plein" tabindex="0" role="application" aria-label="Le plan de ' + attr(M.PLANS[d.plan].nom) + '. Avance avec les flèches du clavier, reviens en arrière avec la touche Retour."></svg>';
      bas.innerHTML = '<div class="legende"><span>' + D.un('enfant') + 'Toi</span><span>' + D.un('fumee') + 'Fumée</span><span>' + D.un('rassemblement') + 'Rassemblement</span>' + (d.court ? '<span class="pas"><b>0</b> cases</span>' : '') +
        '<button type="button" class="btn clair petit" data-a="efface">Recommencer</button></div>';
      var sv = $('svg', scene);
      function caseDe(ev) { var g = document.elementFromPoint(ev.clientX, ev.clientY); g = g && g.closest && g.closest('.case'); return g ? g.getAttribute('data-c').split(',').map(Number) : null; }
      sv.addEventListener('pointerdown', function (ev) { audio(); S.tenu = true; var c = caseDe(ev); if (c) moi.vers(c[0], c[1], false, d); });
      sv.addEventListener('pointermove', function (ev) { if (!S.tenu) return; var c = caseDe(ev); if (c) moi.vers(c[0], c[1], true, d); });
      ['pointerup', 'pointercancel', 'pointerleave'].forEach(function (e) { sv.addEventListener(e, function () { S.tenu = false; S.refus = ''; }); });
    },
    dessine: function () {
      var S = jeu.S, sv = $('svg', scene), p = S.p; if (!sv) return;
      var w = scene.clientWidth, h = scene.clientHeight, tr = S.tr = h > w, cols = tr ? p.h : p.w, rangs = tr ? p.w : p.h, c = S.c = Math.floor(Math.min((w - 10) / cols, (h - 10) / rangs, 104));
      var ox = S.ox = (w - cols * c) / 2, oy = S.oy = (h - rangs * c) / 2, s = '', x, y, murs = '';
      function pos(x, y) { return tr ? [ox + y * c, oy + x * c] : [ox + x * c, oy + y * c]; }
      S.pos = pos;
      sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
      var IM = { F: 'fumee', A: 'ascenseur', E: 'escalier', S: 'sortir', R: 'rassemblement' }, NOM = { F: 'fumée', A: 'ascenseur', E: 'escalier', S: 'sortie', R: 'point de rassemblement', o: 'dehors', D: 'ta chambre' };
      for (y = 0; y < p.h; y++) for (x = 0; x < p.w; x++) {
        var t = p.cases[y][x], q = pos(x, y), dehors = t === 'o' || t === 'R';
        s += '<g class="case' + (t === 'F' ? ' fumee' : '') + '" data-c="' + x + ',' + y + '" aria-label="' + (NOM[t] || 'pièce') + '"><rect x="' + n(q[0]) + '" y="' + n(q[1]) + '" width="' + c + '" height="' + c + '" fill="' + (dehors ? '#bfe3a4' : t === 'F' ? '#dfe3e6' : '#fff8ea') + '" stroke="rgba(0,0,0,.07)" stroke-width="1"/>' +
          (IM[t] ? '<g transform="translate(' + n(q[0] + c * 0.14) + ' ' + n(q[1] + c * 0.14) + ') scale(' + n(c * 0.72) / 100 + ')">' + D.TRAIT + G[IM[t]] + '</g></g>' : '') + '</g>';
        [[1, 0], [0, 1], [-1, 0], [0, -1]].forEach(function (v) {
          if (p.ouvert(x, y, v[0], v[1]) || ((v[0] < 0 || v[1] < 0) && x + v[0] >= 0 && y + v[1] >= 0)) return;        // chaque mur une seule fois
          var a = pos(x + (v[0] > 0 ? 1 : 0), y + (v[1] > 0 ? 1 : 0)), b = pos(x + (v[0] !== 0 ? (v[0] > 0 ? 1 : 0) : 1), y + (v[1] !== 0 ? (v[1] > 0 ? 1 : 0) : 1));
          murs += 'M' + n(a[0]) + ' ' + n(a[1]) + 'L' + n(b[0]) + ' ' + n(b[1]);
        });
      }
      s += '<path class="murs" d="' + murs + '" fill="none" stroke="' + K.noir + '" stroke-width="' + Math.max(4, Math.round(c * 0.08)) + '" stroke-linecap="round"/><g class="trace"></g>';
      sv.innerHTML = s; this.trace();
    },
    trace: function () {
      var S = jeu.S, g = $('.trace', scene), c = S.c; if (!g) return;
      var pts = S.chemin.map(function (q) { var a = S.pos(q[0], q[1]); return [n(a[0] + c / 2), n(a[1] + c / 2)]; }), t = pts[pts.length - 1];
      if ($('.pas b', bas)) $('.pas b', bas).textContent = S.chemin.length - 1;
      g.innerHTML = '<path d="M' + pts.map(function (a) { return a.join(' '); }).join('L') + '" fill="none" stroke="' + K.vert2 + '" stroke-width="' + n(c * 0.16) + '" stroke-linecap="round" stroke-linejoin="round" opacity=".85"/>' +
        '<g transform="translate(' + n(t[0] - c * 0.33) + ' ' + n(t[1] - c * 0.33) + ') scale(' + n(c * 0.66) / 100 + ')">' + D.TRAIT + G.enfant + '</g></g>';
    },
    vers: function (x, y, glisse, d) {
      var S = jeu.S, p = S.p, ch = S.chemin, tete = ch[ch.length - 1], i, cle = x + ',' + y; if (jeu.gagnee) return;
      if (x < 0 || y < 0 || x >= p.w || y >= p.h) return;
      for (i = 0; i < ch.length; i++) if (ch[i][0] === x && ch[i][1] === y) { if (i < ch.length - 1) { ch.length = i + 1; sons.tic(); S.refus = ''; this.trace(); } return; }
      var dx = x - tete[0], dy = y - tete[1], voisin = Math.abs(dx) + Math.abs(dy) === 1;
      if (!voisin || !p.ouvert(tete[0], tete[1], dx, dy)) {
        if (!glisse) { sons.tic(); poser(voisin ? 'Il y a un mur. Passe par une ouverture.' : 'Avance case par case, à partir de là où tu es.', 'aide'); }
        return;
      }
      var t = p.cases[y][x];
      if (t === 'F' || t === 'A') {
        if (S.refus === cle) return; S.refus = cle;
        faute(t === 'F' ? 'On ne traverse jamais la fumée. Cherche un autre chemin.' : 'Jamais l’ascenseur pendant un incendie\u00a0: il peut se bloquer. Prends l’escalier.', $('.case[data-c="' + cle + '"]', scene)); return;
      }
      S.refus = ''; ch.push([x, y]); sons.cran(); this.trace();
      if (texte.className === 'aide') poser(d.txt, '', false);
      if (t === 'R' && d.court) {
        var mieux = M.chemin(p, 'FA').length - 1, moi = ch.length - 1;
        if (moi > mieux) { S.tenu = false; ch.pop(); this.trace(); faute('Ton chemin est sûr, mais il a ' + moi + ' cases. Il en existe un de ' + mieux + '\u00a0: reviens en arrière et cherche.', $('.case[data-c="' + cle + '"]', scene)); return; }
      }
      if (t === 'R') { S.tenu = false; gagne($('.case[data-c="' + cle + '"]', scene)); }
    },
    clic: function (b, d) { if (b.dataset.a === 'efface' && !jeu.gagnee) { jeu.S.chemin.length = 1; sons.tic(); this.trace(); poser(d.txt, '', false); } },
    touche: function (ev, d) {
      var S = jeu.S, v = { ArrowUp: [0, -1], ArrowDown: [0, 1], ArrowLeft: [-1, 0], ArrowRight: [1, 0] }[ev.key], t = S.chemin[S.chemin.length - 1];
      if (ev.key === 'Backspace' && S.chemin.length > 1 && !jeu.gagnee) { S.chemin.pop(); this.trace(); return true; }
      if (!v || ev.target === btnSuite) return false;
      if (S.tr) v = [v[1], v[0]];
      S.refus = ''; this.vers(t[0] + v[0], t[1] + v[1], false, d); return true;
    },
    solution: function () {
      var S = jeu.S, p = S.p, r = [], x, y;
      for (y = 0; y < p.h; y++) for (x = 0; x < p.w; x++) if (p.cases[y][x] === 'F' || p.cases[y][x] === 'A') r.push([x, y]);
      return { sorte: 'plan', chemin: M.chemin(p, 'FA'), interdits: r, ici: S.chemin.slice(), plan: p.id };
    }
  };

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var m = jeu.m, deja = estFait(m), paquet = '', offert = false, nb, raison, suivant = -1, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang;
    if (!deja) { try { if (joueur()) JR.resultat(jeu.erreurs <= (age === 9 ? 4 : 3)); } catch (err) { /* sans joueur */ } memo.fait[age].push(m.id); }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0);
    nb = memo.fait[age].length;
    // toutes les trois missions réussies : un paquet de cartes, une seule fois par palier et par âge
    raison = 'pompiers-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (err) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    missions.forEach(function (x, i) { if (suivant < 0 && !estFait(x) && ouvert(i)) suivant = i; });
    var tout = nb === missions.length && !deja, g = grade(), promu = !deja && g.rang > avant;
    var titre = tout ? 'Toute la caserne te dit bravo\u00a0!' : 'Mission réussie\u00a0!';
    $('#fete').innerHTML = '<div class="carton' + (offert ? ' garni' : '') + '"><div class="chef">' + D.svg(D.tete('joie')) + '</div><div class="etoiles" aria-label="' + e + ' étoile' + (e > 1 ? 's' : '') + ' sur 3">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? '' : ' class="vide"') + '>★</i>'; }).join('') + '</div>' +
      '<h2>' + titre + '</h2>' + (promu ? '<p class="promu">Tu deviens <b>' + g.nom + '</b>\u00a0!</p>' : '') + '<p class="retenir"><b>À retenir\u00a0:</b> ' + m.retenir + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' missions réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Mission suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versCaserne">La caserne</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + titre + (promu ? ' Tu deviens ' + g.nom + '\u00a0!' : '') + ' À retenir\u00a0: ' + m.retenir + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.k); });
    $('#versCaserne').addEventListener('click', function () { audio(); caserne(m.id); });
    var b = $('#suivant') || $('#versCaserne'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#missions').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); lancer(+b.getAttribute('data-i')); });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'caserne') accueil(); else caserne(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) dire(jeu.parle || texte.textContent);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  btnSuite.addEventListener('click', function () { audio(); suite(); });
  function clic(ev) {
    if (!jeu.T || !jeu.d || !ev.target.closest) return;
    var b = ev.target.closest('button, [role="button"]'); if (!b || b.disabled) return;
    audio(); if (jeu.T.clic) jeu.T.clic(b, jeu.d);
  }
  scene.addEventListener('click', clic); bas.addEventListener('click', clic);
  document.addEventListener('keydown', function (ev) {
    var ecran = document.body.dataset.ecran;
    if (ev.key === 'Escape' && ecran !== 'accueil') { if (ecran === 'caserne') accueil(); else caserne(); return; }
    if (ecran !== 'jeu' || !jeu.T || !jeu.d) return;
    if (jeu.T.touche && jeu.T.touche(ev, jeu.d)) { audio(); ev.preventDefault(); return; }
    // dans un dessin, Entrée ou Espace valent un clic
    var g = ev.target.closest && ev.target.closest('svg [role="button"]');
    if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); audio(); if (jeu.T.clic) jeu.T.clic(g, jeu.d); }
  });
  var refait = 0;
  function redessine() { clearTimeout(refait); refait = setTimeout(function () { if (document.body.dataset.ecran === 'jeu' && jeu.T && jeu.T.dessine && jeu.d) jeu.T.dessine(jeu.d); }, 60); }
  window.addEventListener('resize', redessine);
  if (window.ResizeObserver) new ResizeObserver(redessine).observe(scene);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  // les portes de l'accueil : un dessin par âge, et Pimpon entre les deux
  $('#age4 .dessin').innerHTML = D.un('camion');
  $('#age7 .dessin').innerHTML = D.un('triangle');
  $('#accueil .chef').innerHTML = D.svg(D.pimpon('joie'), '0 0 100 150');
  $('#caserne .chef').innerHTML = D.svg(D.tete('joie'));
  majSon();
  M.jeu = jeu; M.solution = function () { return jeu.T && jeu.T.solution ? jeu.T.solution(jeu.d) : null; };
  accueil();
})();
