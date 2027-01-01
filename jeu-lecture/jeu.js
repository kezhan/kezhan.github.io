// La fabrique des syllabes : le moteur. Les exercices viennent de donnees.js (Lecture), les dessins de dessins.js (Dessins).
// Une étape = une machine. Elle est réussie quand « but » pièces sont fabriquées du premier coup ; une pièce ratée est réparée
// avec l'aide de Rivette, ne compte pas, et reviendra plus tard : taper au hasard ne fait pas avancer.
(function () {
  'use strict';
  var L = window.Lecture, D = window.Dessins;
  function $(s, r) { return (r || document).querySelector(s); }
  function tous(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var VITE = /[?&]rapide/.test(location.search) ? 0.1 : 1;   // ?rapide : les attentes raccourcies, pour les essais automatiques
  var CLE = 'fabrique-syllabes';

  /* ───────────── mémoire ───────────── */
  var SERIES = [4, 7, 9];
  var mem = { son: true, fait: { 4: [], 7: [], 9: [] }, vus: {} };
  // une sauvegarde abîmée (autre version, bricolage, disque plein) ne doit ni planter le jeu ni ouvrir des machines : on ne reprend que ce qui a la bonne forme
  function relire(lu) {
    if (!lu || typeof lu !== 'object') return;
    mem.son = lu.son !== false;
    SERIES.forEach(function (a) {
      var f = lu.fait && lu.fait[a], i;
      if (Array.isArray(f)) for (i = 0; i < L.ETAPES[a].length; i++) if (f[i] === true) mem.fait[a][i] = true;
    });
    if (lu.vus && typeof lu.vus === 'object' && !Array.isArray(lu.vus)) Object.keys(lu.vus).forEach(function (k) {
      if (/^[479]-\d{1,2}$/.test(k) && Array.isArray(lu.vus[k])) mem.vus[k] = lu.vus[k].filter(function (x) { return typeof x === 'string'; }).slice(-120);
    });
  }
  try { relire(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { /* navigation privée ou sauvegarde illisible : on joue sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  var etat = { ecran: 'accueil', age: null, n: 0, but: 0, score: 0, file: [], exo: null, premier: true, essai: 0, serie: 0, gele: false };
  var minuteries = [];
  // un doigt qui tape deux fois, ou qui tapote encore quand l'écran change, ne doit pas toucher le bouton qui vient d'apparaître dessous
  var verrou = 0;
  function verrouiller(ms) { verrou = Date.now() + ms * (VITE < 1 ? 0.1 : 1); }
  function tropTot() { return Date.now() < verrou; }
  var leconDepuis = 0;
  function plusTard(f, ms) { var t = setTimeout(function () { minuteries.splice(minuteries.indexOf(t), 1); f(); }, ms * VITE); minuteries.push(t); return t; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; jeton++; try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  /* ───────────── sons ───────────── */
  var ctx = null;
  function audio() {
    if (!mem.son) return null;
    try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; }
    return ctx;
  }
  function note(f, quand, duree, forme, vol, glisse) {
    var a = audio(); if (!a) return;
    try {
      var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
      o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
      if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* pas de son */ }
  }
  function souffle(quand, duree, vol, f) {
    var a = audio(); if (!a) return;
    try {
      var n = Math.floor(a.sampleRate * duree), b = a.createBuffer(1, n, a.sampleRate), d = b.getChannelData(0), i;
      for (i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
      var s = a.createBufferSource(), g = a.createGain(), filtre = a.createBiquadFilter();
      s.buffer = b; filtre.type = 'bandpass'; filtre.frequency.value = f || 3000; g.gain.value = vol || 0.12;
      s.connect(filtre); filtre.connect(g); g.connect(a.destination); s.start(a.currentTime + (quand || 0));
    } catch (e) { /* pas de son */ }
  }
  var son = {
    clic: function () { note(660, 0, 0.07, 'triangle', 0.1); },
    pose: function (k) { note([392, 494, 587, 659, 784, 880][k % 6], 0, 0.14, 'triangle', 0.14); souffle(0, 0.05, 0.05, 1200); },
    retire: function () { note(330, 0, 0.1, 'triangle', 0.09, 240); },
    roule: function () { for (var i = 0; i < 4; i++) souffle(i * 0.09, 0.05, 0.035, 500); },
    tambour: function () { note(150, 0, 0.18, 'sine', 0.3, 70); souffle(0, 0.06, 0.1, 900); },
    soude: function () { souffle(0, 0.28, 0.1, 4200); note(523, 0.1, 0.16, 'triangle', 0.15); note(784, 0.22, 0.2, 'triangle', 0.15); note(1047, 0.36, 0.34, 'triangle', 0.14); },
    repare: function () { note(440, 0, 0.14, 'triangle', 0.13); note(554, 0.13, 0.22, 'triangle', 0.13); },
    oups: function () { note(392, 0, 0.18, 'triangle', 0.13); note(330, 0.16, 0.26, 'triangle', 0.13); },
    fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.17); }); }
  };

  /* ───────────── la voix ───────────── */
  var voix = null, jeton = 0, dernier = '', enPanne = false;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = [];
    try { v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); } catch (e) { /* rien */ }
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
    majVoix();
  }
  function parlant() { return !!(voix && mem.son && !enPanne); }
  function majVoix() {
    document.body.dataset.voix = parlant() ? 'oui' : 'non';
    $('#sansVoix').hidden = parlant();
    if (etat.ecran === 'atelier' && etat.exo && $('#bulle').dataset.ton === 'consigne') ecrire(consigneDe(etat.exo), 'consigne');
  }
  // dit un texte ; « fin » est appelé quand la voix a fini, ou après le temps de le lire s'il n'y a pas de voix
  function dire(t, fin) {
    var texte = L.parle(t), moi = ++jeton, fait = false;
    dernier = t;
    function suite() { if (fait || moi !== jeton) return; fait = true; fin(); }
    if (mem.son && window.speechSynthesis) {
      try {
        speechSynthesis.cancel();
        var u = new SpeechSynthesisUtterance(texte);
        u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.1; if (voix) u.voice = voix;
        // Une voix annoncée ne sort pas toujours (synthèse en panne, voix pas encore téléchargée) : si la phrase n'a pas démarré au bout de trois secondes,
        // on fait comme s'il n'y avait pas de voix, et tout ce qu'il faut pour répondre s'écrit. Dès qu'une phrase démarre, la voix revient.
        var partie = false;
        var entendue = function () { partie = true; if (enPanne) { enPanne = false; majVoix(); } };
        u.onstart = entendue;
        u.onend = function () { if (!partie && moi === jeton) entendue(); if (fin && voix) setTimeout(suite, 350 * VITE); };
        if (voix) setTimeout(function () { if (!partie && moi === jeton && !document.hidden && !enPanne) { enPanne = true; majVoix(); } }, 3000 * VITE);
        speechSynthesis.speak(u);
      } catch (e) { if (voix && !enPanne) { enPanne = true; majVoix(); } /* pas de voix : le texte est écrit dans la bulle */ }
    }
    if (fin) setTimeout(suite, (parlant() ? Math.min(2200 + texte.length * 95, 11000) : Math.min(1500 + texte.length * 48, 5200)) * VITE);
  }

  /* ───────────── la fête : étincelles de soudure et confettis ───────────── */
  var fete = (function () {
    var c = $('#fete'), g = c.getContext('2d'), ps = [], tourne = false, dernier = 0;
    function taille() { c.width = window.innerWidth; c.height = window.innerHeight; }
    window.addEventListener('resize', taille); taille();
    function boucle(t) {
      // le pas suit le temps écoulé, pas le nombre d'images : sur une tablette lente la fête dure aussi longtemps (1,5 s), elle n'avance pas au ralenti
      var d = dernier ? Math.min(4, Math.max(0.2, (t - dernier) / 16.67)) : 1; dernier = t;
      g.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.vie > 0; });
      ps.forEach(function (p) {
        p.vy += p.g * d; p.x += p.vx * d; p.y += p.vy * d; p.vie -= d; p.a += p.va * d;
        g.globalAlpha = Math.min(1, p.vie / 18); g.fillStyle = p.c;
        g.save(); g.translate(p.x, p.y); g.rotate(p.a); g.fillRect(-p.t / 2, -p.t / 2, p.t, p.l); g.restore();
      });
      g.globalAlpha = 1;
      if (ps.length) requestAnimationFrame(boucle); else { tourne = false; g.clearRect(0, 0, c.width, c.height); c.classList.remove('tourne'); }
    }
    return {
      gerbe: function (x, y, couleurs, n, force, confetti) {
        if (CALME.matches) return;
        for (var i = 0; i < n; i++) {
          var a = Math.random() * Math.PI * 2, v = (0.4 + Math.random()) * (force || 7);
          ps.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - (confetti ? 5 : 2), g: confetti ? 0.22 : 0.3, vie: 34 + Math.random() * (confetti ? 60 : 22), a: a, va: (Math.random() - 0.5) * 0.4,
            c: couleurs[i % couleurs.length], t: confetti ? 7 + Math.random() * 6 : 3 + Math.random() * 4, l: confetti ? 5 + Math.random() * 5 : 3 + Math.random() * 8 });
        }
        if (!tourne) { tourne = true; dernier = 0; c.classList.add('tourne'); requestAnimationFrame(boucle); }
      }
    };
  })();
  function etincelles(el) {
    var r = (el || $('#vitrine')).getBoundingClientRect();
    fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, ['#ffc93c', '#fff', '#ff9f1c', '#ffe27a'], 34, 8);
  }

  /* ───────────── petits dessins d'interface ───────────── */
  var I_SON = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12" fill="none"/></svg>';
  var I_OK = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 13l5 5 9-12"/></svg>';
  var I_RETOUR = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6v5h5M6.5 11a7 7 0 1 1 1.6 6"/></svg>';
  var I_BAGUETTES = '<svg viewBox="0 0 48 48" aria-hidden="true"><g fill="none" stroke="#2b2140" stroke-width="5" stroke-linecap="round"><path d="M10 8l18 24M38 8L20 32"/></g><circle cx="9" cy="7" r="5" fill="#ffc93c" stroke="#2b2140" stroke-width="3"/><circle cx="39" cy="7" r="5" fill="#ffc93c" stroke="#2b2140" stroke-width="3"/></svg>';
  var I_ETOILE = '<svg viewBox="0 0 100 100" aria-hidden="true"><path fill="#ffc93c" stroke="#2b2140" stroke-width="7" stroke-linejoin="round" d="M50 10L61 38L91 40L68 59L76 88L50 72L24 88L32 59L9 40L39 38Z"/></svg>';
  var I_CADENAS = '<svg viewBox="0 0 100 100" aria-hidden="true"><path fill="none" stroke="#8a849a" stroke-width="9" d="M32 46V32a18 18 0 0 1 36 0v14"/><rect x="20" y="44" width="60" height="44" rx="10" fill="#8a849a"/></svg>';
  // deux grandes icônes pour les vitrines qui n'ont qu'une pancarte : l'oreille qui n'entend rien (lettre muette), la loupe (mot ou pas mot ?)
  var I_MUET = '<svg class="v-icone" viewBox="0 0 100 100" aria-hidden="true"><g stroke="#2b2140" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"><path fill="#ffc93c" d="M14 38v24h17l22 18V20L31 38H14z"/><path fill="none" stroke="#ff6b5e" stroke-width="8" d="M66 38l22 24M88 38L66 62"/></g></svg>';
  var I_LOUPE = '<svg class="v-icone" viewBox="0 0 100 100" aria-hidden="true"><g stroke="#2b2140" stroke-linecap="round"><path fill="none" stroke-width="12" d="M62 62L88 88"/><circle cx="42" cy="42" r="27" fill="#dff3ff" stroke-width="7"/><path fill="none" stroke="#fff" stroke-width="6" d="M27 40a16 16 0 0 1 13-13"/></g></svg>';
  function roue(dents, couleur) {
    var p = '', i, pas = Math.PI * 2 / dents;
    for (i = 0; i < dents; i++) {
      [[-0.3, 37], [-0.16, 47], [0.16, 47], [0.3, 37]].forEach(function (q, k) {
        var a = i * pas + q[0] * pas;
        p += (i || k ? 'L' : 'M') + (Math.cos(a) * q[1]).toFixed(1) + ' ' + (Math.sin(a) * q[1]).toFixed(1);
      });
    }
    return '<svg viewBox="-50 -50 100 100"><path d="' + p + 'Z" fill="' + couleur + '" stroke="#2b2140" stroke-width="2.4" stroke-linejoin="round"/><circle r="15" fill="#cfeeee" stroke="#2b2140" stroke-width="2.4"/></svg>';
  }
  function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }   // pas de « ! » tout seul à la ligne
  function echappe(t) { return typo(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }

  /* ───────────── écrans ───────────── */
  function montrer(ecran) {
    toutArreter(); verrouiller(380);
    etat.ecran = ecran; document.body.dataset.ecran = ecran;
    ['accueil', 'plan', 'atelier'].forEach(function (id) { $('#' + id).hidden = id !== ecran; });
    $('#lecon').hidden = true; $('#fin').hidden = true;
    $('#maison').hidden = ecran === 'accueil';
    $('#maison').setAttribute('aria-label', ecran === 'atelier' ? 'Revenir au plan de la fabrique' : 'Revenir à l’accueil');
    $('#progres').hidden = ecran !== 'atelier'; $('#redire').hidden = ecran !== 'atelier' && !(ecran === 'plan' && etat.age === 4);
    if (ecran !== 'atelier') etat.exo = null;
  }
  function majSon() { $('#son').setAttribute('aria-pressed', String(!mem.son)); $('#son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }

  function memo(age, n) { return L.ETAPES[age][n].memo; }   // la case de la machine n dans la sauvegarde (voir ORDRE dans donnees.js)
  function reparee(age, n) { return !!mem.fait[age][memo(age, n)]; }
  /* le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) : trois ateliers, 4, 7 et 9. Le dernier s'ouvre derrière la porte des plus grands,
     dès qu'il est à la portée du joueur ou que l'atelier 7 est fini ; les machines faciles pour lui sont ouvertes d'avance. */
  var JR = window.Joueurs, ouvertes = {}, NOMS = { 4: 'Les lettres et les syllabes', 7: 'Les sons, les mots, les phrases', 9: 'Lire et tout comprendre' };
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  var NIVEAUX = { 4: [3.4, 4, 4.3, 4.6, 4.9, 5.1, 5.3, 5.5, 5.7, 5.8, 5.9, 6], 7: [6, 6.3, 6.5, 6.7, 6.9, 7, 7.2, 7.4, 7.6, 7.8, 8, 8.4], 9: [8.8, 9.2, 9.5, 9.8, 10.2, 10.6, 11, 11.4, 11.8, 12.2, 12.6, 13] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(s) { return L.ETAPES[s].every(function (e) { return mem.fait[s][e.memo]; }); }
  function commencee(s) { return mem.fait[s].some(Boolean); }
  function choisirPorte(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && commencee(9)) ? 9 : p; }
  function dAvance(age) {
    if (!joueur()) return 0;
    var porte = age === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) ouvertes[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(NIVEAUX[age].length - 1, (ouvertes[porte] || 0) - (age === 9 ? NIVEAUX[7].length : 0)));
  }
  function propose(age) { var a = dAvance(age), nb = L.ETAPES[age].length, k; for (k = 0; k < nb; k++) if (!reparee(age, (a + k) % nb)) return (a + k) % nb; return -1; }
  function majSeries() {
    var i = SERIES.indexOf(etat.age); $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || commencee(9) || cran() >= 8.8);
  }
  function ouverte() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function dessinerPlan() {
    var age = etat.age, liste = L.ETAPES[age], prochaine = propose(age);
    $('#planSur').textContent = NOMS[age]; majSeries();
    $('#machines').innerHTML = liste.map(function (e, n) {
      var faite = reparee(age, n), libre = ouverte(age, n);
      return '<li><button type="button" class="machine' + (faite ? ' faite' : '') + (n === prochaine ? ' prochaine' : '') + '" data-etape="' + n + '"' + (libre ? '' : ' disabled') +
        ' aria-label="Machine ' + (n + 1) + ' : ' + echappe(e.titre) + (faite ? ', réussie' : libre ? '' : ', fermée : réussis d’abord la machine ' + n) + '">' +
        '<span class="num">' + (n + 1) + '</span><span class="etat">' + (faite ? I_ETOILE : libre ? '' : I_CADENAS) + '</span>' +
        '<span class="signe" lang="fr">' + echappe(e.signe) + '</span><span class="nom">' + echappe(e.titre) + '</span></button></li>';
    }).join('');
    var p = $('#machines .prochaine'); if (p && p.scrollIntoView) p.scrollIntoView({ block: 'nearest' });
  }
  function versPlan(parle) {
    montrer('plan'); dessinerPlan();
    var age = etat.age, reste = L.ETAPES[age].filter(function (e, n) { return !reparee(age, n); }).length;
    if (parle) dire(reste ? (age === 4 ? 'Touche la machine qui bouge.' : 'Choisis une machine.') : 'Toutes les machines tournent. Tu peux rejouer celle que tu veux !');
  }

  function PUIS() { return etat.age === 4 ? ' Puis touche le gros bouton pour commencer.' : ''; }   // « C’est parti » ne se lit pas à 4 ans
  function ouvrirLecon(n) {
    var e = L.ETAPES[etat.age][n];
    etat.n = n;
    verrouiller(380); leconDepuis = Date.now();
    $('#leconNum').textContent = 'Machine ' + (n + 1); $('#leconTitre').textContent = typo(e.titre); $('#leconSigne').textContent = e.signe;
    $('#leconTexte').textContent = typo(L.affiche(e.lecon)); $('#partir span').textContent = 'C’est parti';
    $('#lecon').hidden = false; $('#partir').focus();
    dire(e.lecon + PUIS());
  }

  /* ───────────── une étape ───────────── */
  function famille(e) { return e.id.split('-').slice(0, 2).join('-'); }
  function tirer() {
    var e = L.ETAPES[etat.age][etat.n], cle = etat.age + '-' + memo(etat.age, etat.n), vus = mem.vus[cle] || [];
    var r = L.melange(e.reserve(Math.random), Math.random);
    var neufs = r.filter(function (x) { return vus.indexOf(x.id) < 0; }), vieux = r.filter(function (x) { return vus.indexOf(x.id) >= 0; });
    if (neufs.length < e.but) { mem.vus[cle] = []; neufs = r; vieux = []; }
    // quand la réponse se devine sans regarder (« toujours deux syllabes », « toujours la dernière lettre »), on mêle les cas à parts égales
    function meler(liste) {
      var tas = {}, cles = [], sortie = [];
      liste.forEach(function (x) { if (!tas[x.groupe]) { tas[x.groupe] = []; cles.push(x.groupe); } tas[x.groupe].push(x); });
      while (sortie.length < liste.length) L.melange(cles, Math.random).forEach(function (c) { if (tas[c].length) sortie.push(tas[c].shift()); });
      return sortie;
    }
    if (r.length && r[0].groupe !== undefined && r.every(function (x) { return x.groupe !== undefined; })) { neufs = meler(neufs.concat(vieux)); vieux = []; }   // dans chaque cas, les pièces pas encore vues passent d'abord
    var file = neufs.concat(vieux), i, j, x;
    for (i = 1; i < file.length; i++) {   // pas deux fois de suite la même lettre ou le même genre de pièce
      if (famille(file[i]) !== famille(file[i - 1])) continue;
      for (j = i + 1; j < file.length; j++) if (famille(file[j]) !== famille(file[i - 1])) { x = file[i]; file[i] = file[j]; file[j] = x; break; }
    }
    return file;
  }
  function demarrer(n) {
    var e = L.ETAPES[etat.age][n];
    montrer('atelier');
    etat.doux = etat.chauffe === etat.age + '-' + n;   // la machine vient de chauffer : on reprend avec un choix de moins
    etat.n = n; etat.but = e.but; etat.score = 0; etat.serie = 0; etat.ratees = 0; etat.doubles = 0; etat.file = tirer();
    $('#progres').innerHTML = new Array(e.but + 1).join('<li></li>');
    $('#rivette').innerHTML = D.rivette(); $('#etiquette').innerHTML = '<span>Machine ' + (n + 1) + ' · </span>' + echappe(e.titre);
    suivant();
  }
  function suivant() {
    if (!etat.file.length) etat.file = tirer();
    afficher(etat.file.shift());
  }
  function humeur(h) { $('#consigne').dataset.humeur = h; }
  function consigneDe(exo) { return L.affiche(parlant() ? exo.court : exo.ecrit || exo.dit); }
  function ecrire(t, ton) { $('#texte').textContent = typo(t); $('#bulle').dataset.ton = ton; }
  function geler(ms) { etat.gele = true; $('#atelier').classList.add('gele'); if (ms) plusTard(degeler, ms); }
  function degeler() { etat.gele = false; $('#atelier').classList.remove('gele'); }

  function vitrine(exo) {
    var m = exo.montre || {}, h = '';
    if (exo.k === 'muette') return '<div class="v-affiche">' + I_MUET + '<div class="pancarte">Une lettre ne s’entend pas</div></div>';
    if (m.son || m.ecoute) h += '<button type="button" class="ecoute" data-redire aria-label="Réécouter">' + I_SON + '</button>';
    if (m.recit) return recit(m.recit);
    if (m.ecoute) h += '<p class="repli" lang="fr">' + echappe(m.cible) + '</p>';
    if (m.son && !m.image) h += '<p class="repli">' + echappe(L.affiche('[' + m.son + ']')) + '</p>';
    if (m.image) h += '<figure class="v-image' + (m.indice || m.trou ? ' petit' : '') + '">' + D.image(m.image) + (m.legende ? '<figcaption class="legende" lang="fr">' + echappe(m.legende) + '</figcaption>' : '') + '</figure>';
    var t = '';
    if (m.trou) t += '<p class="v-mot" lang="fr">' + echappe(m.trou[0]) + '<span class="trou"></span>' + echappe(m.trou[1]) + '</p>';
    if (m.phrase) t += '<p class="v-phrase" lang="fr">' + echappe(m.phrase) + '</p>';
    if (m.pancarte && !exo.tuiles) return '<div class="v-affiche">' + I_LOUPE + '<div class="pancarte">' + echappe(m.pancarte) + '</div></div>';
    if (m.pancarte) t += '<div class="pancarte">' + echappe(m.pancarte) + '</div>';
    if (m.indice) t += '<p class="indice">' + echappe(m.indice) + '</p>';
    return h + (t ? '<div class="v-textes">' + t + '</div>' : '');
  }
  // un petit texte à lire : *mot* en rouge, ___ pour le mot qui manque
  function recit(t) { return '<p class="v-recit" lang="fr">' + echappe(t).replace(/\*([^*]+)\*/g, '<b class="fort">$1</b>').replace('___', '<span class="trou"></span>') + '</p>'; }
  function vitrineFin(f) {
    var h = '', t = f.recit ? recit(f.recit) : '';
    if (f.scene) h += '<figure class="v-scene">' + D.scene(f.scene) + '</figure>';
    if (f.image) h += '<figure class="v-image">' + D.image(f.image) + '</figure>';
    if (f.texte) t += '<p class="v-texte' + (f.barre ? ' barre' : '') + '" lang="fr">' + echappe(f.texte) + '</p>';
    if (f.mot) t += '<p class="v-mot" lang="fr">' + echappe(f.mot[0]) + '<b class="' + (f.muet ? 'muet' : 'fort') + '">' + echappe(f.mot[1]) + '</b>' + echappe(f.mot[2]) + '</p>';
    if (f.syllabes) t += '<p class="v-syll" lang="fr">' + f.syllabes.map(function (s) { return '<span>' + echappe(s) + '</span>'; }).join('') + '</p>';
    if (f.phrase) t += '<p class="v-phrase"' + (f.recit ? '' : ' lang="fr"') + '>' + echappe(f.phrase) + '</p>';
    if (f.legende && !f.syllabes) t += '<p class="v-legende" lang="fr">' + echappe(f.legende) + '</p>';
    if (f.note) t += '<p class="indice">' + echappe(f.note) + '</p>';
    return h + (t ? '<div class="v-textes">' + t + '</div>' : '');
  }

  // filet de sécurité : un mot ou une phrase plus large que la vitrine (petit écran, grande police) est rétréci jusqu'à tenir, jamais coupé
  function ajuster() {
    var v = $('#vitrine'), large = v.clientWidth;
    tous('.v-mot, .v-phrase, .v-texte, .repli, .v-syll', v).forEach(function (el) {
      var t = parseFloat(getComputedStyle(el).fontSize), n = 0;
      el.style.fontSize = '';
      while ((el.scrollWidth > large || el.getBoundingClientRect().width > large) && t > 16 && n++ < 12) { t *= 0.9; el.style.fontSize = t + 'px'; }
    });
    // … et pas plus haut non plus (phrase sur deux lignes sous une image, tablette debout)
    var img = $('.v-image', v), haut = 0, coups = 0;
    if (img) { img.style.height = ''; haut = img.getBoundingClientRect().height; }
    while (img && v.scrollHeight > v.clientHeight + 1 && haut > 70 && coups++ < 8) { haut *= 0.88; img.style.height = haut + 'px'; }   // l'image cède la place avant le texte
    var textes = tous('.v-phrase, .v-mot, .v-texte, .v-recit', v), tours = 0;
    while (textes.length && v.scrollHeight > v.clientHeight + 1 && tours++ < 10) {
      textes.forEach(function (el) { var t = parseFloat(getComputedStyle(el).fontSize); if (t > 16) el.style.fontSize = (t * 0.9) + 'px'; });
    }
  }
  function afficher(exo) {
    if (etat.doux && exo.options && exo.options.length > 2 && !exo.allege) {   // une mauvaise réponse de moins
      exo.allege = true; exo.options.splice(exo.options.indexOf(exo.options.filter(function (o) { return !o.ok; })[0]), 1);
    }
    etat.exo = exo; etat.debut = Date.now(); etat.premier = true; etat.essai = 0; etat.tour = (etat.tour || 0) + 1;
    var a = $('#atelier'), v = $('#vitrine'), c = $('#caisses');
    a.dataset.genre = exo.k; a.dataset.tuiles = exo.genre || ''; a.dataset.forme = exo.options ? exo.options[0].k : '';
    v.classList.remove('fin'); v.innerHTML = vitrine(exo);
    $('#casiers').className = ''; $('#casiers').innerHTML = ''; c.className = ''; c.innerHTML = '';
    ({ choix: poseChoix, compte: poseCompte, assemble: poseAssemble, muette: poseMuette, tri: poseTri })[exo.k](exo, c);
    ecrire(consigneDe(exo), 'consigne'); humeur('parle'); $('#poste').dataset.voyant = ''; ajuster();
    son.roule(); geler(650);
    dire(exo.dit);
  }
  // lang="fr" : les mots et les textes à lire restent en français quand la page est traduite (joueurs/langues.js) ; les consignes, les indices et le sens passent dans la langue choisie
  function caisse(genre, contenu, attributs, i) {
    return '<button type="button" class="caisse k-' + genre + ' arrive" style="--i:' + i + '" ' + attributs + '>' + contenu + '</button>';
  }

  /* un choix parmi trois ou quatre caisses */
  function poseChoix(exo, c) {
    if (exo.options[0].k === 'mot' || exo.options[0].k === 'idee') c.className = 'mot';
    c.innerHTML = exo.options.map(function (o, i) {
      var dedans = o.k === 'image' ? D.image(o.v) + '<em lang="fr">' + echappe(L.mot(o.v)) + '</em>' : o.k === 'scene' ? D.scene(o.v) : '<span' + (o.k === 'idee' && !/^lien/.test(exo.id) ? '' : ' lang="fr"') + '>' + echappe(o.v) + '</span>';
      var nom = o.k === 'image' ? L.mot(o.v) : o.k === 'scene' ? 'image ' + (i + 1) : o.v;
      return caisse(o.k, dedans, 'data-opt="' + i + '"' + (o.k === 'scene' || o.k === 'idee' && !/^lien/.test(exo.id) ? '' : ' lang="fr"') + ' aria-label="' + echappe(nom) + '"', i);
    }).join('');
  }
  function toucheChoix(el) {
    var exo = etat.exo, o = exo.options[+el.dataset.opt];
    el.classList.remove('arrive');
    if (o.ok) { el.classList.add('bon'); reussi(el); }
    else { el.classList.add('non'); el.disabled = true; rate(exo.aide(o.v, o)); }
  }

  /* compter les syllabes en tapant sur le tambour */
  function poseCompte(exo, c) {
    etat.taps = 0;
    c.innerHTML = '<div class="frappe"><button type="button" id="efface" class="action gris" aria-label="Recommencer à zéro" disabled>' + I_RETOUR + '</button>' +
      '<button type="button" id="tambour" aria-label="Taper une syllabe">' + I_BAGUETTES + '</button><div id="ecrous" aria-live="polite"></div>' +
      '<button type="button" id="ok" class="action" aria-label="J’ai fini de taper" disabled>' + I_OK + '</button></div>';
  }
  function majCompte() { $('#ok').disabled = !etat.taps; $('#efface').disabled = !etat.taps; }
  function tape() {
    if (etat.taps >= 6) return;
    etat.taps++; son.tambour();
    var t = $('#tambour'); t.classList.add('tape'); setTimeout(function () { t.classList.remove('tape'); }, 110);
    $('#ecrous').insertAdjacentHTML('beforeend', '<i>' + etat.taps + '</i>'); majCompte();
  }
  function videCompte() { etat.taps = 0; $('#ecrous').innerHTML = ''; majCompte(); }
  function verifieCompte() {
    var exo = etat.exo;
    if (etat.taps === exo.n) { reussi($('#tambour')); return; }
    var s = exo.syllabes, pas = 720;
    rate(exo.aide(), 1700 + s.length * pas);
    $('#ecrous').innerHTML = ''; $('#ok').disabled = true; $('#efface').disabled = true;
    s.forEach(function (x, i) {   // Rivette montre : une frappe par syllabe
      plusTard(function () { son.tambour(); $('#ecrous').insertAdjacentHTML('beforeend', '<i style="width:auto;border-radius:12px;padding:6px 10px 2px" lang="fr">' + echappe(x) + '</i>'); }, 900 + i * pas);
    });
    plusTard(videCompte, 1500 + s.length * pas);
  }

  /* souder des caisses dans l'ordre : deux lettres, des syllabes, les mots d'une phrase */
  function poseAssemble(exo, c) {
    etat.places = exo.solution.map(function () { return -1; });
    if (exo.genre === 'mot') c.className = 'mot';
    $('#casiers').innerHTML = exo.solution.map(function (s, k) { return '<button type="button" class="casier" data-casier="' + k + '" aria-label="Casier ' + (k + 1) + ', vide"></button>'; }).join('');
    c.innerHTML = exo.tuiles.map(function (t, i) { return caisse(exo.genre === 'lettre' ? 'lettre' : exo.genre, '<span lang="fr">' + echappe(t) + '</span>', 'data-tuile="' + i + '"', i); }).join('');
  }
  function majCasier(k) {
    var exo = etat.exo, el = $('[data-casier="' + k + '"]'), i = etat.places[k];
    el.innerHTML = i < 0 ? '' : '<span lang="fr">' + echappe(exo.tuiles[i]) + '</span>'; el.classList.toggle('plein', i >= 0);
    el.setAttribute('aria-label', 'Casier ' + (k + 1) + (i < 0 ? ', vide' : ' : ' + exo.tuiles[i]));
  }
  function toucheTuile(el) {
    var exo = etat.exo, i = +el.dataset.tuile, k = etat.places.indexOf(-1);
    if (k < 0 || etat.places.indexOf(i) >= 0) return;
    etat.places[k] = i; el.classList.remove('arrive', 'hesite'); el.classList.add('partie'); el.tabIndex = -1; majCasier(k); son.pose(k);
    if (etat.age === 4 && exo.genre !== 'mot') dire(exo.genre === 'lettre' ? '[' + exo.tuiles[i] + ']' : L.prononce(exo.tuiles[i]));
    if (etat.places.indexOf(-1) < 0) { geler(); plusTard(verifieAssemble, 600); }
  }
  function libere(k, hesite) {
    var i = etat.places[k]; if (i < 0) return;
    var t = $('[data-tuile="' + i + '"]');
    etat.places[k] = -1; majCasier(k); t.classList.remove('partie'); t.tabIndex = 0; if (hesite) t.classList.add('hesite');
  }
  function verifieAssemble() {
    var exo = etat.exo, propose = etat.places.map(function (i) { return exo.tuiles[i]; }), rang = -1, k;
    for (k = 0; k < propose.length; k++) if (propose[k] !== exo.solution[k]) { rang = k; break; }
    if (rang < 0) { if (exo.genre !== 'mot') $('#casiers').classList.add('soude'); reussi($('#casiers')); return; }
    for (k = 0; k < propose.length; k++) { if (k < rang) $('[data-casier="' + k + '"]').classList.add('cale'); else libere(k, true); }
    rate(exo.aide(etat.essai + 1, rang));
  }

  /* la lettre muette : on touche une lettre du mot */
  function poseMuette(exo, c) {
    c.className = 'lettres';
    c.innerHTML = exo.mot.split('').map(function (x, j) { return caisse('lettreMot', '<span lang="fr">' + echappe(x) + '</span>', 'data-lettre="' + j + '" aria-label="lettre ' + echappe(x) + ', numéro ' + (j + 1) + '"', j); }).join('');
  }
  function toucheLettre(el) {
    var exo = etat.exo, j = +el.dataset.lettre;
    el.classList.remove('arrive');
    if (j === exo.rang) { el.classList.add('bon'); reussi(el); }
    else { el.classList.add('hesite'); setTimeout(function () { el.classList.remove('hesite'); }, 500); rate(exo.aide(j, etat.essai + 1)); }
  }

  /* trier trois mots : le s fait sss ou zzz */
  function poseTri(exo, c) {
    etat.bacs = exo.cartes.map(function () { return ''; });
    c.innerHTML = '<button type="button" id="ok" class="action" disabled>Vérifier</button>';
    var bacs = exo.bacs || [['s', 'sss', 'le s fait sss'], ['z', 'zzz', 'le s fait zzz']];
    $('#vitrine').innerHTML = exo.cartes.map(function (ca, k) {
      return '<div class="carte arrive" style="--i:' + k + '" data-carte="' + k + '"><b lang="fr">' + (ca.vu ? echappe(ca.vu[0]) + '<u>' + ca.vu[1] + '</u>' + echappe(ca.vu[2]) : echappe(ca.mot).replace(/s+/, '<u>$&</u>')) + '</b><div>' +
        bacs.map(function (b) { return '<button type="button" data-bac="' + b[0] + '"' + (exo.bacs ? ' lang="fr"' : '') + ' aria-pressed="false" aria-label="' + echappe(ca.mot) + ' : ' + (b[2] || b[1]) + '">' + b[1] + '</button>'; }).join('') + '</div></div>';
    }).join('');
  }
  function toucheBac(el) {
    var carte = el.closest('.carte'), k = +carte.dataset.carte;
    if (carte.classList.contains('juste')) return;
    etat.bacs[k] = el.dataset.bac; carte.classList.remove('fausse'); son.clic();
    tous('[data-bac]', carte).forEach(function (b) { b.setAttribute('aria-pressed', String(b === el)); });
    $('#ok').disabled = etat.bacs.indexOf('') >= 0;
  }
  function verifieTri() {
    var exo = etat.exo, fautes = [];
    exo.cartes.forEach(function (ca, k) {
      var carte = $('[data-carte="' + k + '"]');
      carte.classList.remove('arrive');
      if (etat.bacs[k] === ca.bac) carte.classList.add('juste');
      else { fautes.push(ca.mot); carte.classList.add('fausse'); etat.bacs[k] = ''; tous('[data-bac]', carte).forEach(function (b) { b.setAttribute('aria-pressed', 'false'); }); }
    });
    if (!fautes.length) { reussi($('#vitrine')); return; }
    $('#ok').disabled = true; rate(exo.aide(fautes));
  }

  /* ───────────── réussi, raté ───────────── */
  var BRAVOS = ['Soudé !', 'Bravo !', 'Pièce réussie !', 'Parfait !', 'Bien joué !', 'Ça tourne rond !'];
  function marquerVu(id) {
    var cle = etat.age + '-' + memo(etat.age, etat.n), v = mem.vus[cle] = mem.vus[cle] || [];
    if (v.indexOf(id) < 0) v.push(id);
    if (v.length > 120) v.splice(0, v.length - 120);
    noter();
  }
  // ce que la pièce fait travailler (joueurs/francais.js), d'après le début de son nom. Une seule déclaration par pièce, au premier essai ; une pièce qui revient après une erreur ne compte plus.
  var SAVOIRS = { debut: 'premier', initiale: 'consonnes', compte: 'syllo', soude: 'syllabe', syllabe: 'syllabe', attaque: 'syllabe', mot2: 'ecrire', ou: 'ouonoi', an: 'anin', ch: 'chgnill', eau: 'graphies', muette: 'muettes', mot3: 'ecrire', racine: 'prefixe', vrai: 'motsimple', intrus: 'motsimple', mbp: 'mbp', tri: 'valeurs', scene: 'phrase', ordre: 'ordre' };
  function declarer(juste) {
    var exo = etat.exo, p = exo.id.split('-'), s = p[0] === 'lettre' ? (/^[aeiouyéèê]/i.test(p[1]) ? 'voyelles' : 'consonnes') : SAVOIRS[p[0]]; if (exo.declare) return;
    if (!s && etat.age === 9 && joueur()) { exo.declare = true; JR.resultat(juste); return; }      // comprendre un texte : pas encore de savoir à part, mais le niveau suit
    if (!s || !window.Francais) return;
    exo.declare = true; Francais.dit(s, juste, Date.now() - etat.debut, 'lecture ' + exo.id, exo.options ? exo.options.length : 6);
  }
  function reussi(origine) {
    var exo = etat.exo, compte = etat.premier, v = $('#vitrine'), f = vitrineFin(exo.fin);
    geler(); marquerVu(exo.id); if (compte) declarer(true);
    if (compte) { etat.score++; etat.serie = 0; son.soude(); etincelles(origine); }
    else {
      son.repare(); etat.file.splice(Math.min(2, etat.file.length), 0, exo);
      // elle reviendra avec ses caisses dans un autre ordre : on ne retient pas une place, on relit
      if (exo.options) exo.options = L.melange(exo.options, Math.random);
      if (exo.tuiles && exo.genre !== 'mot') exo.tuiles = L.melange(exo.tuiles, Math.random);
      if (etat.essai >= 2 && (exo.k === 'choix' || exo.k === 'muette')) etat.doubles++;   // encore raté après l'aide : la pièce n'a pas été regardée
      // une pièce ratée demande un peu plus d'entraînement : une pièce de plus à fabriquer (deux au maximum)
      if (!etat.doux && etat.but < L.ETAPES[etat.age][etat.n].but + 2) { etat.but++; var plus = document.createElement('li'); plus.className = 'plus pop'; $('#progres').appendChild(plus); }
    }
    if (f) { v.innerHTML = f; v.classList.remove('fin'); ajuster(); v.classList.add('fin'); }
    humeur('content'); $('#poste').dataset.voyant = 'vert';
    if (compte) { var li = tous('#progres li')[etat.score - 1]; if (li) li.classList.add('fait', 'pop'); }
    ecrire(compte ? BRAVOS[Math.floor(Math.random() * BRAVOS.length)] : 'Réparé ! Cette pièce reviendra tout à l’heure.', 'bravo');
    dire(exo.fin.dit, function () { if (etat.score >= etat.but) finir(); else if (etat.serie >= 3 || (etat.ratees >= 5 && etat.ratees >= etat.score) || etat.doubles >= 2) surchauffe(); else suivant(); });
  }
  function rate(aide, gel) {
    if (etat.premier) { etat.serie++; etat.ratees++; declarer(false); }   // on compte les pièces ratées (de suite, et en tout : cinq dans une machine, et plus que de réussies, c'est qu'on devine), pas les doigts
    etat.premier = false; etat.essai++;
    son.oups(); humeur('pense'); $('#poste').dataset.voyant = 'jaune';
    ecrire(L.affiche(aide), 'aide');
    geler((gel || 1500) + Math.min(etat.essai - 1, 3) * 700);   // chaque nouvelle erreur laisse un peu plus de temps pour écouter
    dire(aide);
  }
  // trois pièces ratées de suite, ou deux pièces ratées même après l'aide : on n'avance pas au hasard. La machine s'arrête, Rivette relit la leçon, et l'étape reprend à zéro.
  var CHAUFFE = 'La machine a chauffé : trop de pièces ratées. Rien de grave ! On respire, on relit la leçon, et on reprend la machine depuis le début. ';
  function surchauffe() {
    var e = L.ETAPES[etat.age][etat.n];
    toutArreter(); geler(); etat.serie = 0; verrouiller(700);
    etat.chauffe = etat.age + '-' + etat.n;
    $('#leconNum').textContent = 'Machine ' + (etat.n + 1) + ' · petite pause'; $('#leconTitre').textContent = typo('On souffle un peu !'); $('#leconSigne').textContent = e.signe;
    $('#leconTexte').textContent = typo(L.affiche(CHAUFFE + e.lecon)); $('#partir span').textContent = 'On reprend';
    $('#lecon').hidden = false; $('#partir').focus();
    dire(CHAUFFE + e.lecon + PUIS());
  }

  /* ───────────── fin d'une étape : le paquet de cartes ───────────── */
  function finir() {
    var age = etat.age, n = etat.n, liste = L.ETAPES[age], derniere = n === liste.length - 1;
    mem.fait[age][memo(age, n)] = true; noter();
    var toutes = liste.every(function (e, i) { return reparee(age, i); });
    var adresse = '';
    try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'fabrique-syllabes-' + age + '-' + (memo(age, n) + 1)) || ''; } catch (e) { adresse = ''; }
    toutArreter(); geler(); verrouiller(700);
    $('#finRivette').innerHTML = D.rivette(); $('#fin').dataset.humeur = 'content';
    $('#finSur').textContent = typo('Machine ' + (n + 1) + ' réparée !');
    $('#finRetiens').textContent = typo(L.affiche(liste[n].retiens));
    $('#finTitre').textContent = typo(toutes && derniere ? 'Toute la fabrique tourne !' : 'Bravo !');
    var texte = (toutes && derniere ? 'Tu as fait tourner les ' + liste.length + ' machines de l’atelier.' : 'Tu as fabriqué ' + etat.but + ' pièces du premier coup.') + (adresse ? ' Tu gagnes un paquet de cartes !' : '');
    $('#finTexte').textContent = typo(texte);
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    $('#suivante').hidden = derniere;
    $('#fin').hidden = false; (derniere ? $('#versPlan') : $('#suivante')).focus();
    son.fanfare();
    var cs = ['#ffc93c', '#ff6b5e', '#3dbb7d', '#3aa7e8', '#fffaf0'];
    fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.5, cs, 46, 9, true); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.5, cs, 46, 9, true);
    dire($('#finTitre').textContent + ' ' + texte + ' À retenir : ' + liste[n].retiens + (age === 4 && !derniere ? ' Touche le gros bouton pour continuer.' : ''));
  }

  /* ───────────── branchements ───────────── */
  function choisirAge(a) { etat.age = a; document.body.dataset.age = a === 4 ? 4 : 7; document.body.dataset.serie = a; son.clic(); versPlan(true); }
  function brancher() {
    tous('#decor .roue').forEach(function (r, i) { r.innerHTML = roue([12, 9, 11][i], ['#ffc93c', '#ff6b5e', '#9be0c5'][i]); });
    $('#hRivette').innerHTML = D.rivette(); $('#pRivette').innerHTML = D.rivette();
    var syllabes = ['ma', 'li', 'to', 'ru', 'pé', 'so', 'fa', 'ni'], tour = 0;
    $('.h-caisse.c1').addEventListener('animationiteration', function () {
      var s = syllabes[++tour % syllabes.length];
      $('.h-caisse.c1').textContent = s.charAt(0); $('.h-caisse.c2').textContent = s.charAt(1); $('.h-caisse.c3').textContent = s;
    });
    tous('.age').forEach(function (b) { b.addEventListener('click', function () { if (!tropTot()) choisirAge(choisirPorte(+b.dataset.age)); }); });
    [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (s && !tropTot()) choisirAge(s); }); });
    $('#machines').addEventListener('click', function (ev) {
      var b = ev.target.closest('.machine'); if (!b || b.disabled || tropTot()) return;
      son.clic(); ouvrirLecon(+b.dataset.etape);
    });
    $('#partir').addEventListener('click', function () { if (tropTot()) return; son.clic(); demarrer(etat.n); });
    // une leçon ouverte par erreur se referme en touchant à côté du carton (pas pendant la pause « la machine a chauffé »)
    $('#lecon').addEventListener('click', function (ev) { if (ev.target !== this || etat.ecran !== 'plan' || tropTot() || Date.now() - leconDepuis < 1200) return; toutArreter(); this.hidden = true; });   // pas dans la seconde qui suit l'ouverture : un double toucher un peu lent ne doit pas la refermer
    $('#maison').addEventListener('click', function () { if (tropTot()) return; son.clic(); if (etat.ecran === 'atelier') versPlan(etat.age === 4); else montrer('accueil'); });
    $('#redire').addEventListener('click', function () { if (etat.ecran === 'plan') dire(dernier); else if (etat.exo && $('#bulle').dataset.ton !== 'bravo') dire($('#bulle').dataset.ton === 'aide' ? dernier : etat.exo.dit); });
    tous('.ecoute.petite').forEach(function (b) { b.innerHTML = I_SON; b.addEventListener('click', function () { dire(dernier); }); });   // la leçon, le bravo
    $('#rivette').addEventListener('click', function () { if (etat.exo && $('#bulle').dataset.ton !== 'bravo') dire($('#bulle').dataset.ton === 'aide' ? dernier : etat.exo.dit); });
    $('#son').addEventListener('click', function () {
      mem.son = !mem.son; noter(); majSon(); majVoix();
      if (!mem.son) { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } } else son.clic();
    });
    // une caisse arrivée ne doit pas « ré-arriver » : sans cela, après la secousse d'une erreur, l'animation d'entrée repartait du bord de l'écran
    $('#atelier').addEventListener('animationend', function (ev) { if (ev.animationName === 'arrive' || ev.animationName === 'sortie') ev.target.classList.remove('arrive'); });
    $('#atelier').addEventListener('click', function (ev) {
      var el = ev.target.closest('button'); if (!el || !etat.exo) return;
      if (el.hasAttribute('data-redire')) { dire(etat.exo.dit); return; }
      if (etat.gele) return;
      if (el.dataset.opt !== undefined) toucheChoix(el);
      else if (el.dataset.tuile !== undefined) toucheTuile(el);
      else if (el.dataset.casier !== undefined) { if (!el.classList.contains('cale') && etat.places[+el.dataset.casier] >= 0) { libere(+el.dataset.casier); son.retire(); } }
      else if (el.dataset.lettre !== undefined) toucheLettre(el);
      else if (el.dataset.bac) toucheBac(el);
      else if (el.id === 'tambour') tape();
      else if (el.id === 'efface') { videCompte(); son.retire(); }
      else if (el.id === 'ok') { if (etat.exo.k === 'compte') verifieCompte(); else verifieTri(); }
    });
    $('#suivante').addEventListener('click', function () { if (tropTot()) return; son.clic(); $('#fin').hidden = true; versPlan(false); ouvrirLecon(etat.n + 1); });
    $('#rejouer').addEventListener('click', function () { if (tropTot()) return; son.clic(); demarrer(etat.n); });
    $('#versPlan').addEventListener('click', function () { if (tropTot()) return; son.clic(); versPlan(true); });
    $('#paquet').addEventListener('click', function (ev) { if (tropTot()) ev.preventDefault(); });
    window.addEventListener('resize', function () { if (etat.ecran === 'atelier' && etat.exo) ajuster(); });
    window.addEventListener('pagehide', function () { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } });
    // onglet caché ou tablette en veille : plus un mot, plus un son ; les animations et la boucle des confettis s'arrêtent d'elles-mêmes
    document.addEventListener('visibilitychange', function () {
      document.body.classList.toggle('cache', document.hidden);
      try { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ }
      try { if (ctx && document.hidden) ctx.suspend(); else if (ctx && mem.son) ctx.resume(); } catch (e) { /* rien */ }
    });
    if (window.speechSynthesis) {
      choisirVoix();
      if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix);
      setTimeout(choisirVoix, 600); setTimeout(choisirVoix, 2000);   // certains navigateurs livrent leurs voix en retard, sans prévenir
    } else majVoix();
    majSon();
  }
  brancher();
  window.Fabrique = { etat: etat, mem: mem };   // pour les essais automatiques
})();
