// La chasse aux mots : le jeu. Les mots et les explications sont dans mots.js, les dessins dans images.js.
// Rien n'est envoyé nulle part : la progression et le réglage du son restent dans localStorage.
(function () {
  'use strict';
  var Mots = window.Mots, Images = window.Images, LEX = Mots.LEX;
  var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  function $(id) { return document.getElementById(id); }
  function el(tag, classe, texte) { var e = document.createElement(tag); if (classe) e.className = classe; if (texte !== undefined) e.textContent = texte; return e; }
  function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function lettres(mot) { return Array.from(mot); }
  function majuscule(s) { return s.charAt(0).toUpperCase() + s.slice(1); }

  /* ───────────── le joueur ─────────────
   * Avec un joueur, son niveau (joueurs.js) choisit la série : les premières missions sous 4 (petits.js), les grandes dès 8,8 ou quand la série difficile est finie (grands.js).
   * Une série porte le nom de son âge de départ : 3, 4, 7, 9. Sans joueur, il n'y a que 4 et 7, comme avant. */
  var JR = window.Joueurs, SERIES = [3, 4, 7, 9];
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return etat.age === 3 || etat.age === 4; }                 // on ne lit pas encore : tout est dit
  function ecoute() { var j = petit() ? null : joueur(); return petit() || !!j && +j.age < 6; }      // un enfant de moins de 6 ans peut jouer aux missions difficiles sans savoir lire : on lui dit aussi les consignes
  function toutFait(a) { return nbFaits(a) === Mots.M[a].length; }
  function grands() { return !!joueur() && (cran() >= 8.8 || nbFaits(9) > 0 || toutFait(7)); }
  function serieDe(porte) { return porte === 4 && joueur() && cran() < 4 && !toutFait(3) ? 3 : porte === 7 && grands() ? 9 : porte; }
  function autreSerie(a) { return a === 3 ? 4 : a === 4 && joueur() ? 3 : a === 9 ? 7 : a === 7 && grands() ? 9 : 0; }
  // combien de missions sont ouvertes d'avance. Les deux séries d'une même porte se suivent dans une seule liste : Joueurs.avance n'en retient qu'une par porte.
  function avance(a) {
    if (!joueur()) return 0; var bas = a < 5 ? 3 : 7, haut = a < 5 ? 4 : 9, n = JR.avance(Mots.AGES[bas].concat(Mots.AGES[haut])), l = Mots.M[bas].length;
    if (a === bas) return Math.min(n, l - 1);
    return Math.max(0, n - l);
  }

  // espaces insécables : ni « ? » ni « ! » tout seul au début d'une ligne
  function typo(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/( )-(?=[a-zé])/g, '$1-\u2060'); }

  /* ───────────── mémoire ───────────── */
  var CLE = 'chasse-aux-mots', mem = { son: true, p: { 3: {}, 4: {}, 7: {}, 9: {} } };
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); 
    // une sauvegarde abîmée ne doit ni planter ni bloquer : on ne reprend que des étoiles valables
    if (lu && typeof lu === 'object') {
      if (lu.son === false) mem.son = false;
      SERIES.forEach(function (a) { var x = lu.p && lu.p[a]; if (x && typeof x === 'object') Mots.M[a].forEach(function (m) { var n = Math.floor(Number(x[m.id])); if (n >= 1) mem.p[a][m.id] = Math.min(3, n); }); });
    }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }
  function nbFaits(age) { return Mots.M[age].filter(function (m) { return mem.p[age][m.id]; }).length; }

  /* ───────────── sons (Web Audio) et voix ───────────── */
  var ac = null, voix = null, dernierDit = '';
  function audio() {
    if (!mem.son) return null;
    try { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; if (!ac) ac = new A(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol, glisse) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  function souffle(quand, duree, vol) {
    var a = audio(); if (!a) return;
    var n = Math.floor(a.sampleRate * duree), b = a.createBuffer(1, n, a.sampleRate), d = b.getChannelData(0);
    for (var i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    var s = a.createBufferSource(), g = a.createGain(); s.buffer = b; g.gain.value = vol; s.connect(g); g.connect(a.destination); s.start(a.currentTime + (quand || 0));
  }
  var son = {
    clic: function () { note(520, 0, 0.07, 'triangle', 0.12); },
    pose: function (i) { note(440 + 60 * (i || 0), 0, 0.12, 'triangle', 0.18); note(880 + 120 * (i || 0), 0.03, 0.1, 'sine', 0.08); },
    retire: function () { note(360, 0, 0.1, 'triangle', 0.1, 240); },
    tam: function (q) { note(150, q || 0, 0.22, 'sine', 0.5, 55); souffle(q || 0, 0.07, 0.16); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.13); note(330, 0.15, 0.24, 'sine', 0.13); },
    bon: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.085, 0.3, 'triangle', 0.17); }); note(1568, 0.36, 0.4, 'sine', 0.07); },
    fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.32, 'triangle', 0.18); note(f / 2, i * 0.14, 0.3, 'sine', 0.08); }); }
  };
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  // Les mots en capitales sont dits en minuscules : sinon certaines voix les épellent.
  // Une syllabe seule n’est pas toujours lue comme dans le mot (« llon », « bot ») : Mots.ORAL donne ce qu’il faut faire dire.
  function pourLaVoix(t) { return String(t).replace(/[A-ZÀ-Ý]{2,}/g, function (m) { return m.toLowerCase(); }).replace(/[«»]/g, '').replace(/ – /g, ', ').replace(/[^\s,.:;!?]+(?:, [^\s,.:;!?]+)+/g, function (m) { return Mots.ORAL[m.toLowerCase()] || m; }); }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(txt, force) {
    dernierDit = txt;
    if (!mem.son || !window.speechSynthesis || !txt || (!ecoute() && !force)) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(pourLaVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images et le texte suffisent */ }
  }

  /* ───────────── confettis ───────────── */
  var fete = (function () {
    var c = $('fete'), x = c.getContext('2d'), ps = [], tourne = false, COUL = ['#ff6b5e', '#ffcf4a', '#4aa8ff', '#2fbf8a', '#8b6fe8', '#ff9ecb'];
    function taille() { c.width = window.innerWidth; c.height = window.innerHeight; }
    function pas() {
      x.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.v > 0 && p.y < c.height + 30; });
      ps.forEach(function (p) {
        p.vy += 0.25; p.x += p.vx; p.y += p.vy; p.a += p.va; p.v -= 1;
        x.save(); x.translate(p.x, p.y); x.rotate(p.a); x.globalAlpha = Math.min(1, p.v / 25); x.fillStyle = p.c;
        if (p.rond) { x.beginPath(); x.arc(0, 0, p.t / 2, 0, 7); x.fill(); } else x.fillRect(-p.t / 2, -p.t / 3, p.t, p.t / 1.6);
        x.restore();
      });
      if (ps.length) requestAnimationFrame(pas); else { tourne = false; x.clearRect(0, 0, c.width, c.height); }
    }
    window.addEventListener('resize', taille); taille();
    return { vide: function () { ps = []; }, gerbe: function (px, py, n) {
      if (CALME.matches) return;
      for (var i = 0; i < n; i++) { var a = Math.random() * Math.PI * 2, f = 3 + Math.random() * 8;
        ps.push({ x: px, y: py, vx: Math.cos(a) * f, vy: Math.sin(a) * f - 5, a: a, va: (Math.random() - 0.5) * 0.4, t: 8 + Math.random() * 9, c: COUL[i % COUL.length], v: 70 + Math.random() * 40, rond: i % 3 === 0 }); }
      if (!tourne) { tourne = true; requestAnimationFrame(pas); }
    } };
  })();

  /* ───────────── état et écrans ───────────── */
  var etat = { ecran: 'accueil', age: 0, mi: 0, qi: 0, q: [], fautes: 0, fautesQ: 0, fini: false, neuve: false, libre: null };      // libre : l'entraînement (entrainement.js) tient l'écran de jeu
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries = minuteries.filter(function (x) { return x !== id; }); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); }
  function montrer(ecran) {
    toutArreter(); fete.vide();
    etat.ecran = ecran; document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(function (id) { $(id).hidden = id !== ecran; });
    $('bravo').hidden = true;
    $('maison').hidden = ecran === 'accueil';
    $('maison').setAttribute('aria-label', ecran === 'jeu' ? 'Revenir aux missions' : joueur() ? 'Revenir à l’accueil' : 'Changer d’âge');
    $('progres').hidden = ecran !== 'jeu';
    $('redire').hidden = ecran !== 'jeu' && !(ecran === 'carte' && ecoute()) || !window.speechSynthesis;
  }
  function majSon() { $('son').setAttribute('aria-pressed', String(!mem.son)); $('son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }

  function accueil() {
    if (etat.libre) { var l = etat.libre; etat.libre = null; l.quitter(); }
    $('scene').classList.remove('seul'); montrer('accueil'); delete document.body.dataset.age; etat.age = 0;
    [4, 7].forEach(function (porte) { var a = serieDe(porte), n = nbFaits(a), t = Mots.M[a].length; $('fait' + porte).textContent = n ? (n === t ? '★ Tout est fini\u00a0!' : '★ ' + n + ' sur ' + t) : t + ' missions'; });
  }
  function etoilesHtml(n) { return '<span class="etoiles" aria-label="' + n + (n > 1 ? ' étoiles' : ' étoile') + ' sur 3">' + [1, 2, 3].map(function (i) { return '<i' + (i <= n ? ' class="oui"' : '') + '></i>'; }).join('') + '</span>'; }
  function habiller() { document.body.dataset.age = petit() ? 4 : 7; }          // la feuille de style ne connaît que deux présentations
  function carte(age) {
    etat.age = age; habiller(); montrer('carte');
    $('carteSur').textContent = (joueur() ? '' : age + ' ans · ') + nbFaits(age) + ' sur ' + Mots.M[age].length + ' missions réussies';
    var ol = $('missions'); ol.innerHTML = ''; ol.dataset.n = Mots.M[age].length;
    var autre = autreSerie(age), n = avance(age), avant = 1, prochain = null, boutons = [];
    $('autreSerie').hidden = !autre; $('autreSerie').textContent = { 3: 'Premières missions', 4: 'Autres missions', 7: 'Missions d’avant', 9: 'Grandes missions' }[autre] || '';
    Mots.M[age].forEach(function (m, i) {
      // ouverte si elle est déjà réussie ou si la précédente l'est : une mission gagnée ne se referme jamais
      var fait = mem.p[age][m.id] || 0, ouvert = true, li = el('li'), b = el('button', 'mission' + (fait ? ' fait' : '') + (ouvert ? '' : ' ferme'));
      b.type = 'button'; b.dataset.i = i; b.disabled = !ouvert;
      b.innerHTML = '<span class="num">' + (i + 1) + '</span><span class="ico">' + Images.image(m.icone) + '</span><b>' + typo(m.titre) + '</b>' +
        (ouvert ? etoilesHtml(fait) : '<span class="cadenas" aria-label="Mission fermée : réussis d’abord la précédente"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M7 11V8a5 5 0 0 1 10 0v3" fill="none"/><rect x="5" y="11" width="14" height="10" rx="3"/></svg></span>');
      boutons.push({ b: b, libre: ouvert && !fait });
      b.addEventListener('click', function () { son.clic(); lancer(i); });
      li.appendChild(b); ol.appendChild(li);
      avant = fait;
    });
    // celle qui brille : la première pas encore réussie, à partir de celle qui convient au joueur
    prochain = (boutons.slice(n).concat(boutons.slice(0, n)).filter(function (x) { return x.libre; })[0] || {}).b || null; if (prochain) prochain.classList.add('prochain');
    if (ecoute()) dire('Choisis une image pour jouer avec Pépin !');
    if (prochain && prochain.scrollIntoView) prochain.scrollIntoView({ block: 'nearest' });
  }

  /* ───────────── une mission ───────────── */
  var CONSIGNES = {
    o: 'Complète le mot : o, au ou eau ?', an: 'Complète le mot : comment s’écrit le son ?', e: 'Complète : é, er ou ez ?', f: 'Complète le mot : f ou ph ?',
    s: 'Complète le mot : s, ss, c ou ç ?', g: 'Complète : g, gu ou ge ?', m: 'm ou n ? Regarde bien la lettre qui vient après.',
    muettes: 'Quelle lettre muette termine le mot ? Aide-toi du mot de la même famille.'
  };
  function mission(i) { return Mots.M[etat.age][i === undefined ? etat.mi : i]; }
  function aff(s) { return petit() ? s.toUpperCase() : s; }
  function lancer(i) {
    etat.mi = i; etat.qi = 0; etat.fautes = 0; etat.neuve = !mem.p[etat.age][mission(i).id]; etat.q = Mots.tirage(mission());
    montrer('jeu');
    $('pepin').innerHTML = Images.pepin(false);
    var ol = $('progres'); ol.innerHTML = '';
    etat.q.forEach(function () { ol.appendChild(el('li')); });
    poser();
  }
  function majProgres() { Array.prototype.forEach.call($('progres').children, function (li, i) { li.className = i < etat.qi ? 'fait' : i === etat.qi ? 'ici' : ''; }); }
  function bulle(genre, texte, muet) {
    var b = $('bulle'); b.dataset.genre = genre; $('consigne').textContent = typo(texte);
    b.classList.remove('saute'); void b.offsetWidth; b.classList.add('saute');
    if (!muet) dire(texte);
  }
  function humeur(h) { var p = $('pepin'); p.className = ''; void p.offsetWidth; if (h) p.className = h; }
  function etiquette(html) { var e = $('etiquette'); e.hidden = html === null; if (html !== null) e.innerHTML = html; }
  function enLettres(mot, classe) { return lettres(mot).map(function (l, i) { return '<span' + (classe ? ' class="' + classe(l, i) + '"' : '') + '>' + l + '</span>'; }).join(''); }

  function poser() {
    var q = etat.q[etat.qi];
    toutArreter(); etat.fautesQ = 0; etat.debut = Date.now(); etat.fini = false; etat.touche = null; etat.gomme = null; etat.occupe = false;
    majProgres();
    $('suivant').classList.add('cache'); $('suivant').disabled = true;
    $('cadre').className = ''; humeur('');
    var z = $('zone'); z.innerHTML = ''; z.className = 't-' + q.t; $('scene').dataset.t = q.t;
    var cle = q.img || q.mot, seul = !cle || q.t === 'montre';
    $('scene').classList.toggle('seul', seul); $('scene').scrollTop = 0; z.scrollTop = 0;
    $('image').innerHTML = seul ? '' : Images.image(cle, LEX[cle].mot);
    etiquette(null);
    TYPES[q.t](q, z);
  }

  // ce que la question fait travailler (joueurs/francais.js) : une seule déclaration par question, au premier essai
  var SAVOIRS = { lettre: 'lettre', debut: 'premier', pareil: 'motpareil', ou: 'motpareil', syllabes: 'syllo', o: 'graphies', an: 'graphies', e: 'graphies', f: 'graphies', s: 'valeurs', g: 'valeurs', m: 'mbp', muettes: 'muettes', jumeaux: 'homo1', invariables: 'invariables' };
  function declarer(juste) {
    if (!etat.neuve) return;                                                   // une mission déjà réussie ne compte plus pour le niveau
    var q = etat.q[etat.qi], s = q && (q.s !== undefined || mission().s ? q.s || mission().s : q.t === 'ecrire' ? (q.modele ? 'copie' : 'ecrire') : SAVOIRS[q.t] || SAVOIRS[mission().id]);
    // Francais.dit prévient aussi le niveau du jeu ; quand aucun savoir ne correspond, on le prévient directement. Jamais les deux.
    if (!s || !window.Francais) { if (joueur() && JR.resultat) JR.resultat(juste); return; }
    Francais.dit(s, juste, Date.now() - etat.debut, 'chasse ' + q.t + ' ' + (q.texte || q.ecrit || (q.t === 'montre' ? q.dit + q.mot : q.mot) || q.avant + q.bon + q.apres), q.t === 'montre' ? 2 : q.choix ? q.choix.length : 6);
  }
  function reussi(texte) {
    if (!etat.fautesQ) declarer(true);
    etat.fini = true;
    Array.prototype.forEach.call($('zone').querySelectorAll('button'), function (b) { b.disabled = true; });
    son.bon(); humeur('joie'); $('cadre').className = 'joie';
    var r = $('cadre').getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, 34);
    bulle('bravo', texte, ecoute()); if (ecoute()) dire(texte + ' Touche la flèche pour continuer.');
    var li = $('progres').children[etat.qi]; if (li) li.className = 'fait pop';
    var s = $('suivant'); s.classList.remove('cache'); s.disabled = false;
    s.setAttribute('aria-label', etat.qi + 1 < etat.q.length ? 'Question suivante' : 'Finir la mission');
    plusTard(function () { try { s.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 350);
  }
  // Une erreur n'enlève rien : Pépin explique, le mauvais choix s'efface, et on réessaie.
  function rate(texte, bouton) {
    etat.fautes++; etat.fautesQ++; if (etat.fautesQ === 1) declarer(false);
    son.oups(); humeur('pense');
    if (bouton) { bouton.classList.add('non'); bouton.disabled = true; }
    bulle('aide', majuscule(texte));
  }
  function suivant() {
    if (!etat.fini) return;
    son.clic(); if (etat.libre) return etat.libre.suite();
    etat.qi++;
    if (etat.qi < etat.q.length) poser(); else finMission();
  }

  // des boutons de réponse ; `bon` désigne le seul bon
  function choix(z, liste, classe, bon, surChoix) {
    var boite = el('div', 'choix ' + classe);
    melange(liste).forEach(function (c) {
      var b = el('button', 'rep'); b.type = 'button'; b.dataset.v = c.v; b.innerHTML = c.html;
      b.addEventListener('click', function () {
        if (etat.fini || b.disabled) return;
        if (c.v === bon) { b.classList.add('oui'); surChoix(c.v, b, true); }
        else {
          surChoix(c.v, b, false);
          if (etat.fautesQ >= 2 || etat.age === 3) { var juste = boite.querySelector('[data-v="' + bon + '"]'); if (juste) juste.classList.add('indice'); }
        }
      });
      boite.appendChild(b);
    });
    z.appendChild(boite);
    return boite;
  }
  function debutDe(cle) { var s = LEX[cle].son; return s === 'ch' ? 'CH' : LEX[cle].mot.charAt(0).toUpperCase(); }

  var TYPES = {
    lettre: function (q, z) {
      var W = aff(LEX[q.mot].mot), L = W.charAt(0);
      z.style.setProperty('--n', W.length); var m = el('p', 'modele'); m.innerHTML = enLettres(W, function (l, i) { return i ? '' : 'prem'; }); z.appendChild(m);
      choix(z, q.choix.map(function (c) { return { v: c, html: c }; }), 'lettres', L, function (v, b, ok) {
        if (ok) reussi('Bravo ! ' + W + ' commence par la lettre ' + L + '.');
        else rate('Ça, c’est la lettre ' + v + '. Regarde bien le début du mot ' + W + '.', b);
      });
      bulle('', 'Quelle est la première lettre de ' + W + ' ?');
    },
    debut: function (q, z) {
      var W = aff(LEX[q.mot].mot), bon = q.choix.filter(function (c) { return LEX[c].son === LEX[q.mot].son; })[0];
      etiquette(enLettres(W));
      var boite = choix(z, q.choix.map(function (c) { return { v: c, html: Images.image(c, LEX[c].mot) + '<span class="nom">' + aff(LEX[c].mot) + '</span>' }; }), 'images', bon, function (v, b, ok) {
        var X = aff(LEX[v].mot);
        b.classList.add('nomme');
        if (ok) { Array.prototype.forEach.call(boite.children, function (x) { x.classList.add('nomme'); }); reussi('Oui ! ' + W + ' et ' + X + ' commencent pareil : par ' + debutDe(v) + '.'); }
        else rate(X + ' commence par ' + debutDe(v) + '. On cherche une image qui commence par ' + debutDe(q.mot) + ', comme ' + W + '.', b);
      });
      bulle('', 'Quelle image commence comme ' + W + ' ?');
    },
    pareil: function (q, z) {
      var W = aff(LEX[q.mot].mot);
      etiquette(enLettres(W));
      choix(z, q.choix.map(function (c) { return { v: c, html: enLettres(c) }; }), 'mots', W, function (v, b, ok) {
        if (ok) return reussi('Bravo ! C’est le même mot : ' + W + '.');
        Array.prototype.forEach.call(b.children, function (s, i) { if (s.textContent !== W.charAt(i)) s.className = 'diff'; });
        rate('Là, c’est écrit ' + v + '. Compare les lettres une par une avec ' + W + '.', b);
      });
      bulle('', 'Trouve le même mot : ' + W + '.');
    },
    ou: function (q, z) {
      var W = aff(LEX[q.mot].mot);
      choix(z, q.choix.map(function (c) { return { v: c, html: enLettres(c) }; }), 'mots', W, function (v, b, ok) {
        if (ok) { etiquette(enLettres(W)); return reussi('Bravo ! Là, c’est écrit ' + W + '.'); }
        var t = 'Là, c’est écrit ' + v + '. ';
        if (v.charAt(0) !== W.charAt(0)) t += v + ' commence par la lettre ' + v.charAt(0) + '. ' + W + ' commence par la lettre ' + W.charAt(0) + '.';
        else t += 'C’est un mot ' + (v.length > W.length ? 'long' : 'court') + '. ' + W + ' est un mot ' + (v.length > W.length ? 'court' : 'long') + '.';
        if (etat.fautesQ >= 1) etiquette(enLettres(W));
        rate(t, b);
      });
      bulle('', 'Où est écrit ' + W + ' ?');
    },
    syllabes: function (q, z) {
      var W = aff(LEX[q.mot].mot), S = LEX[q.mot].syll.map(aff), n = S.length, tapes = 0, MAX = 5;
      var pts = el('div', 'points'); for (var i = 0; i < MAX; i++) pts.appendChild(el('i'));
      var rang = el('div', 'rang'), tam = el('button', 'tam'), ok = el('button', 'fini');
      tam.type = 'button'; tam.setAttribute('aria-label', 'Taper sur le tambour'); tam.innerHTML = Images.image('tambour');
      ok.type = 'button'; ok.disabled = true; ok.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12.5l5.5 5.5L20 6.5" fill="none"/></svg><span>C’est tout !</span>';
      function maj() { Array.prototype.forEach.call(pts.children, function (p, j) { p.className = j < tapes ? 'on' : ''; }); ok.disabled = !tapes; }
      tam.addEventListener('click', function () {
        if (etat.fini || etat.occupe) return;
        if (tapes >= MAX) tapes = 0;
        tapes++; son.tam(); maj();
        tam.classList.remove('boum'); void tam.offsetWidth; tam.classList.add('boum');
      });
      function decoupe(anime) {
        etiquette(S.map(function (s) { return '<span class="syll">' + s + '</span>'; }).join('<span class="pt">·</span>'));
        if (!anime) return;
        Array.prototype.forEach.call($('etiquette').querySelectorAll('.syll'), function (sp, j) {
          sp.classList.add('attend');
          plusTard(function () { sp.classList.remove('attend'); sp.classList.add('pop'); son.tam(); }, 500 + j * 650);
        });
      }
      ok.addEventListener('click', function () {
        if (etat.fini || etat.occupe) return;
        if (tapes === n) { decoupe(false); return reussi(n > 1 ? 'Bravo ! ' + S.join(' – ') + ' : ' + W + ' a ' + n + ' morceaux.' : 'Bravo ! ' + W + ' se dit d’un seul coup : 1 morceau.'); }
        etat.occupe = true; decoupe(true);
        rate(n > 1 ? 'Écoute bien : ' + S.join(' – ') + '. ' + W + ' a ' + n + ' morceaux. Recommence !' : 'Écoute bien : ' + W + '. Il se dit d’un seul coup : 1 morceau. Recommence !');
        plusTard(function () { etat.occupe = false; tapes = 0; maj(); }, 700 + n * 650);
      });
      rang.appendChild(tam); rang.appendChild(ok); z.appendChild(pts); z.appendChild(rang);
      etat.occupe = false;
      bulle('', 'Tape sur le tambour pour chaque morceau du mot ' + W + '. Puis touche le bouton vert.');
    },
    ecrire: function (q, z) {
      var W = aff(LEX[q.mot].mot), L = lettres(W), n = L.length, guide = !!q.modele, essais = 0;
      var tuiles = L.concat((q.plus || []).map(aff)), ordre;
      do { ordre = melange(tuiles.map(function (l, i) { return i; })); } while (ordre.slice(0, n).every(function (k, i) { return tuiles[k] === L[i]; }));
      var cases = el('div', 'cases'), bac = el('div', 'tuiles'), dans = [], fixe = [], boutons = {};
      z.style.setProperty('--n', n); z.style.setProperty('--m', Math.min(tuiles.length, 7));
      if (guide) etiquette(enLettres(W));
      function libre() { for (var i = 0; i < n; i++) if (dans[i] === undefined) return i; return -1; }
      function mettre(k, i, verrou) {
        dans[i] = k; var c = cases.children[i]; c.textContent = tuiles[k]; c.classList.add('plein'); c.disabled = !!verrou || guide;
        if (verrou) { fixe[i] = true; c.classList.add('ok'); }
        boutons[k].classList.add('partie'); boutons[k].disabled = true;
      }
      function enlever(i) {
        var k = dans[i]; if (k === undefined || fixe[i]) return;
        dans[i] = undefined; var c = cases.children[i]; c.textContent = ''; c.className = 'case'; c.disabled = true;
        boutons[k].classList.remove('partie'); boutons[k].disabled = false;
      }
      function verifier() {
        if (dans.map(function (k) { return tuiles[k]; }).join('') === W) {
          Array.prototype.forEach.call(cases.children, function (c) { c.classList.add('ok'); });
          etiquette(enLettres(W));
          return reussi(guide ? 'Bravo ! Tu as écrit ' + W + '.' : 'Bravo ! Tu as écrit ' + W + ' sans modèle.');
        }
        essais++;
        for (var i = 0; i < n; i++) { if (tuiles[dans[i]] === L[i]) { fixe[i] = true; cases.children[i].classList.add('ok'); cases.children[i].disabled = true; } else enlever(i); }
        // au troisième essai manqué, Pépin pose lui-même une lettre de plus
        if (essais >= 3) { var p = libre(), k = -1; ordre.forEach(function (o) { if (k < 0 && tuiles[o] === L[p] && !boutons[o].disabled) k = o; }); if (p >= 0 && k >= 0) mettre(k, p, true); }
        rate(q.aide + (fixe.some(Boolean) ? ' Les lettres vertes sont à leur place.' : ''));
      }
      for (var i = 0; i < n; i++) (function (i) {
        var c = el('button', 'case'); c.type = 'button'; c.disabled = true; c.setAttribute('aria-label', 'Case ' + (i + 1));
        c.addEventListener('click', function () { if (etat.fini || guide || etat.occupe) return; son.retire(); enlever(i); });
        cases.appendChild(c);
      })(i);
      ordre.forEach(function (k) {
        var b = el('button', 'tuile', tuiles[k]); b.type = 'button'; b.dataset.l = tuiles[k]; boutons[k] = b;
        b.addEventListener('click', function () {
          if (etat.fini || b.disabled) return;
          var i = libre(); if (i < 0) return;
          if (guide) {
            if (tuiles[k] !== L[i]) {
              b.classList.remove('hesite'); void b.offsetWidth; b.classList.add('hesite');
              var m = $('etiquette').children[i]; if (m) { Array.prototype.forEach.call($('etiquette').children, function (s) { s.classList.remove('vise'); }); m.classList.add('vise'); }
              return rate('Regarde le modèle : ' + (i ? 'la lettre d’après' : 'la première lettre') + ', c’est ' + L[i] + '.');
            }
            Array.prototype.forEach.call($('etiquette').children, function (s) { s.classList.remove('vise'); });
            mettre(k, i, true); son.pose(i);
            if (libre() < 0) verifier();
            return;
          }
          mettre(k, i); son.pose(i);
          if (libre() < 0) { etat.occupe = true; plusTard(function () { etat.occupe = false; verifier(); }, 450); }
        });
        bac.appendChild(b);
      });
      z.appendChild(cases); z.appendChild(bac);
      etat.touche = function (car) {
        var b = Array.prototype.filter.call(bac.children, function (x) { return !x.disabled && x.dataset.l.toLowerCase() === car; })[0];
        if (b) b.click();
      };
      bulle('', guide ? 'Écris ' + W + ' avec les lettres, comme le modèle.' : 'Écris le mot avec les lettres. Attention : il y a ' + (q.plus || []).length + ' lettres en trop !');
    },
    trou: function (q, z) {
      if (q.contexte) z.appendChild(el('p', 'contexte', typo(q.contexte)));
      var p = el('p', 'motTrou');
      p.innerHTML = '<span>' + q.avant + '</span><span class="trou" aria-label="lettres à trouver"></span><span>' + q.apres + '</span>';
      z.appendChild(p);
      if (q.famille) { var f = el('p', 'famille'); f.innerHTML = 'Mot de la même famille : <b>' + q.famille + '</b>'; z.appendChild(f); }
      completer(q, z, p.querySelector('.trou'));
      bulle('', q.consigne || CONSIGNES[mission().id] || 'Complète le mot.');
    },
    phrase: function (q, z) {
      var p = el('p', 'phrase');
      p.innerHTML = '<span>' + q.avant + '</span><span class="trou" aria-label="mot à trouver"></span><span>' + q.apres + '</span>';
      z.appendChild(p);
      completer(q, z, p.querySelector('.trou'));
      var c = q.consigne || CONSIGNES[mission().id] || 'Complète la phrase.';
      bulle('', c, !!joueur()); if (joueur()) direPhrase(c, q.colle ? '' : q.avant + ' … ' + q.apres);
    },

    /* ── les premières missions (petits.js) : deux réponses, tout est dit ── */
    montre: function (q, z) {
      function dessin(c) { var p = c.split('*'), h = Images.image(p[0], LEX[p[0]].mot); return p[1] ? '<span class="trois">' + h + h + h + '</span>' : h; }
      choix(z, [q.mot, q.autre].map(function (c) { return { v: c, html: dessin(c) }; }), 'images deux', q.mot, function (v, b, ok) { if (ok) reussi(q.oui); else rate(q.non, b); });
      bulle('', q.dit);
    },
    jumelle: function (q, z) {
      z.appendChild(el('p', 'modeleLettre', q.lettre));
      choix(z, [q.lettre, q.autre].map(function (c) { return { v: c, html: c }; }), 'lettres', q.lettre, function (v, b, ok) { if (ok) reussi(q.oui); else rate(q.non, b); });
      bulle('', q.dit);
    },

    /* ── les grandes missions (grands.js) ── */
    // une phrase à plusieurs trous : on choisit pour chacun, on peut changer d'avis, puis on vérifie tout d'un coup
    trous: function (q, z) {
      var M = Mots.morceaux(q), trous = [], actif = 0, p = el('p', 'phrase grande'), boite = el('div', 'choix grandsChoix');
      M.forEach(function (x) {
        if (typeof x === 'string') { p.appendChild(document.createTextNode(typo(x))); return; }
        var i = trous.length, b = el('button', 'trou'); b.type = 'button'; b.dataset.i = i;
        b.addEventListener('click', function () { if (etat.fini || trous[i].ok) return; son.clic(); aller(i); });
        trous.push({ b: b, bon: x.bon, choix: melange(x.choix), mis: null, non: [], ok: false }); p.appendChild(b);
      });
      function nommer(i) { var t = trous[i]; t.b.textContent = t.mis || ''; t.b.classList.toggle('plein', !!t.mis); t.b.setAttribute('aria-label', 'Trou ' + (i + 1) + (t.mis ? ' : ' + t.mis : ' : à compléter')); }
      function aller(i) {      // i : le trou à remplir ; -1 : tout est rempli
        actif = i; trous.forEach(function (t, k) { t.b.classList.toggle('actif', k === i); }); boite.innerHTML = '';
        if (i < 0) { var v = el('button', 'verifier', 'Je vérifie'); v.type = 'button'; v.addEventListener('click', verifier); boite.appendChild(v); return; }
        trous[i].choix.forEach(function (c) {
          var b = el('button', 'rep', c); b.type = 'button'; b.dataset.v = c; b.disabled = trous[i].non.indexOf(c) >= 0; if (b.disabled) b.classList.add('non'); if (trous[i].mis === c) b.classList.add('mis');
          b.addEventListener('click', function () { if (etat.fini) return; son.pose(i); trous[i].mis = c; trous[i].b.classList.remove('faux'); nommer(i); aller(suivantVide()); });
          boite.appendChild(b);
        });
      }
      function suivantVide() { for (var k = 0; k < trous.length; k++) if (!trous[k].mis) return k; return -1; }
      function verifier() {
        if (etat.fini) return; var faux = -1;
        trous.forEach(function (t, i) {
          if (t.mis === t.bon) { t.ok = true; t.b.disabled = true; t.b.classList.add('ok'); return; }
          if (faux < 0) faux = i; t.non.push(t.mis); t.mis = null; nommer(i); t.b.classList.add('faux');
        });
        if (faux < 0) { boite.innerHTML = ''; trous.forEach(function (t) { t.b.classList.remove('actif'); }); var tout = q.aides.join(' '); return reussi('Bravo ! ' + (tout.length <= 170 ? tout : q.aides.slice().sort(function (a, b) { return b.length - a.length; })[0])); }
        aller(faux); rate(q.aides[faux] + (trous.some(function (t) { return t.ok; }) ? ' Ce qui est vert est juste.' : ''));
      }
      trous.forEach(function (t, i) { nommer(i); }); z.appendChild(p); z.appendChild(boite); aller(0);
      bulle('', mission().consigne, true); direPhrase(mission().consigne, M.map(function (x) { return x.bon ? ' … ' : x; }).join(''));
    },
    // une faute cachée : d'abord la trouver, ensuite la corriger
    faute: function (q, z) {
      var p = el('p', 'phrase grande mots'), boite = el('div', 'choix grandsChoix'), cible = null;
      Mots.morceaux(q).forEach(function (x) {
        if (x.bon) { cible = mot(x.faute, true); return; }
        x.split(/( |[.,]|[^ ]*’)/).filter(Boolean).forEach(function (m) { if (/^[ .,]$/.test(m)) p.appendChild(document.createTextNode(m)); else mot(m, false); });
      });
      function mot(m, faux) {
        var b = el('button', 'motPhrase', m); b.type = 'button'; if (faux) b.dataset.faute = '1'; p.appendChild(b);
        b.addEventListener('click', function () {
          if (etat.fini || cible.classList.contains('trouve')) return;
          if (!faux) { rate('« ' + m + ' » est bien écrit. ' + q.indice, b); if (etat.fautesQ >= 3) cible.classList.add('indice'); return; }
          trouver();
        }); return b;
      }
      function trouver() {
        var c = Mots.morceaux(q).filter(function (x) { return x.bon; })[0]; son.pose(2); cible.classList.remove('indice'); cible.classList.add('trouve');
        [].forEach.call(p.querySelectorAll('.motPhrase'), function (b) { b.disabled = true; b.classList.remove('non'); });
        boite.innerHTML = ''; choix(boite, c.choix.map(function (x) { return { v: x, html: x }; }), 'grandsChoix', c.bon, function (v, b, ok) {
          if (ok) { cible.textContent = c.bon; cible.classList.add('ok'); reussi('Bravo ! ' + q.aide); } else rate(q.aide, b);
        });
        bulle('', 'Trouvé ! La faute est là. Comment faut-il l’écrire ?');
      }
      z.appendChild(p); z.appendChild(boite); bulle('', mission().consigne, true); direPhrase(mission().consigne, q.texte.replace(/\{([^>]*)>[^}]*\}/, '$1'));
    },
    // écrire un mot d'après sa définition (et son nom, si l'on veut l'écouter) ; les lettres en trop sont des pièges
    dictee: function (q, z) {
      var L = lettres(q.ecrit), n = L.length, tuiles = L.concat(q.plus), ordre, dans = [], fixe = [], boutons = [], cases = el('div', 'cases'), bac = el('div', 'tuiles'), outils = el('div', 'outils');
      do { ordre = melange(tuiles.map(function (l, i) { return i; })); } while (ordre.slice(0, n).every(function (k, i) { return tuiles[k] === L[i]; }));
      z.style.setProperty('--n', n); z.style.setProperty('--m', tuiles.length); z.appendChild(el('p', 'sens', typo(q.sens)));
      L.forEach(function () { cases.appendChild(el('span', 'case')); });
      function libre() { for (var i = 0; i < n; i++) if (dans[i] === undefined) return i; return -1; }
      function mettre(k, i) { dans[i] = k; var c = cases.children[i]; c.textContent = tuiles[k]; c.classList.add('plein'); boutons[k].classList.add('partie'); boutons[k].disabled = true; gomme.disabled = false; }
      function enlever(i) { var k = dans[i]; dans[i] = undefined; cases.children[i].textContent = ''; cases.children[i].className = 'case'; boutons[k].classList.remove('partie'); boutons[k].disabled = false; }
      function verrouiller(i) { fixe[i] = true; cases.children[i].classList.add('ok'); }
      function derniere() { for (var i = n - 1; i >= 0; i--) if (dans[i] !== undefined && !fixe[i]) return i; return -1; }
      function verifier() {
        etat.occupe = false; gomme.disabled = true; var juste = dans.every(function (k, i) { return tuiles[k] === L[i]; });
        dans.slice().forEach(function (k, i) { if (tuiles[k] === L[i]) verrouiller(i); else enlever(i); });
        if (juste) return reussi('Bravo ! ' + majuscule(q.aide));
        rate(q.aide + (fixe.some(Boolean) ? ' Les lettres vertes sont à leur place.' : ''));
      }
      ordre.forEach(function (k) {
        var b = el('button', 'tuile', tuiles[k]); b.type = 'button'; b.dataset.l = tuiles[k]; boutons[k] = b; bac.appendChild(b);
        b.addEventListener('click', function () { var i = libre(); if (etat.fini || etat.occupe || b.disabled || i < 0) return; mettre(k, i); son.pose(i); if (libre() < 0) { etat.occupe = true; plusTard(verifier, 450); } });
      });
      var gomme = el('button', 'outil gomme', 'Effacer'); gomme.type = 'button'; gomme.disabled = true;
      gomme.addEventListener('click', function () { var i = derniere(); if (etat.fini || etat.occupe || i < 0) return; son.retire(); enlever(i); gomme.disabled = derniere() < 0; });
      if (window.speechSynthesis) { var o = el('button', 'outil', 'Écouter le mot'); o.type = 'button'; o.addEventListener('click', function () { dire(q.ecrit, true); }); outils.appendChild(o); }
      outils.appendChild(gomme); z.appendChild(cases); z.appendChild(bac); z.appendChild(outils);
      etat.touche = function (car) { var b = [].filter.call(bac.children, function (x) { return !x.disabled && x.dataset.l === car; })[0]; if (b) b.click(); }; etat.gomme = function () { gomme.click(); };
      bulle('', mission().consigne, true); direPhrase(mission().consigne, q.sens);
    }
  };
  // la phrase à trous, pour l'oreille : un enfant qui ne lit pas encore peut l'écouter (seulement avec un joueur)
  function direPhrase(consigne, phrase) { var t = consigne + ' ' + phrase; if (ecoute()) dire(t); else dernierDit = t; }
  function completer(q, z, trou) {
    var long = q.choix.some(function (c) { return c.length > 4; });
    choix(z, q.choix.map(function (c) { return { v: c, html: c }; }), 'graphies' + (long ? ' longs' : ''), q.bon, function (v, b, ok) {
      if (ok) { trou.textContent = q.bon; trou.classList.remove('faux'); trou.classList.add('plein'); return reussi('Bravo ! ' + majuscule(q.aide)); }
      trou.textContent = v; trou.classList.add('faux');
      plusTard(function () { if (!etat.fini) { trou.textContent = ''; trou.classList.remove('faux'); } }, 1100);
      rate((q.non && q.non[v]) || q.aide, b);
    });
  }

  /* ───────────── fin d'une mission : étoiles, mots attrapés, paquet de cartes ───────────── */
  function attrapes(q) {      // les mots d'une question des petites ou des grandes missions
    if (q.t === 'montre') return [aff(LEX[q.mot.split('*')[0]].mot)]; if (q.t === 'jumelle') return [q.lettre]; if (q.t === 'dictee') return [q.ecrit];
    if (q.t === 'faute' || q.t === 'trous') return Mots.morceaux(q).filter(function (x) { return x.bon && x.bon.length > 3; }).map(function (x) { return x.bon.toLowerCase(); }); return null;
  }
  function finMission() {
    var age = etat.age, m = mission(), liste = Mots.M[age], n = etat.fautes <= 1 ? 3 : etat.fautes <= 4 ? 2 : 1;
    mem.p[age][m.id] = Math.max(mem.p[age][m.id] || 0, n); noter();
    var tout = nbFaits(age) === liste.length, dernier = etat.mi === liste.length - 1;
    toutArreter(); $('bravoEtoiles').hidden = false; $('bravo').className = ''; $('autreJeu').hidden = true; $('versCarte').textContent = 'Les missions';
    $('bravoPepin').innerHTML = Images.pepin(true);
    Array.prototype.forEach.call($('bravoEtoiles').children, function (i, j) { i.className = j < n ? 'oui' : ''; i.style.animationDelay = (0.25 + j * 0.25) + 's'; });
    $('bravoTitre').textContent = tout && dernier ? 'Tous les mots sont attrapés\u00a0!' : 'Mission réussie\u00a0!';
    $('bravoTexte').textContent = tout && dernier ? (age === 3 ? 'Tu as trouvé toutes les images et toutes les lettres. Pépin est très fier de toi\u00a0!' : age === 9 ? 'Accords, jumeaux, lettres cachées : plus aucun piège ne te résiste. Pépin est très fier de toi\u00a0!' : age === 4 ? 'Tu connais les lettres, les sons et les syllabes. Pépin est très fier de toi\u00a0!' : 'Sons, lettres muettes, mots jumeaux : tu sais tout ça maintenant. Pépin est très fier de toi\u00a0!')
      : 'Voici les mots que tu as attrapés avec Pépin :';
    var vus = {}, ul = $('bravoMots'); ul.innerHTML = '';
    etat.q.forEach(function (q) { var g = attrapes(q); if (g) { g.forEach(function (w) { if (!vus[w] && ul.children.length < 6) { vus[w] = 1; ul.appendChild(el('li', '', w)); } }); return; } var w = q.t === 'phrase' ? (q.avant.split(' ').pop() + q.bon + q.apres.split(/[ ,.]/)[0]).toLowerCase() : aff(Mots.ecriture(q)); if (!vus[w]) { vus[w] = 1; ul.appendChild(el('li', '', w)); } });
    // « Vas-y, écris ! » : de temps en temps, un bouton que l’enfant touche s’il en a envie (../ecriture/ecriture.js)
    if (window.Ecriture) Ecriture.invite($('continuer').parentNode, { langue: 'fr', petit: petit(), mots: [].map.call(ul.children, function (x) { return { mot: x.textContent }; }) });
    // un seul paquet par mission réussie : la raison empêche de le redonner
    var adresse = '';
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(petit() ? '4' : '7', 'chasse-aux-mots-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; }
    var p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    var c = $('continuer'), suite = joueur() && dernier && (age === 3 || age === 7) ? autreSerie(age) : 0; c.hidden = dernier && !suite; c.textContent = suite === 9 ? 'Grandes missions' : suite ? 'La suite' : 'Mission suivante';
    $('bravo').hidden = false;
    son.fanfare();
    plusTard(function () { fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.45, 60); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.45, 60); }, 250);
    dire(tout && dernier ? 'Bravo ! Tous les mots sont attrapés !' : 'Bravo ! Mission réussie !' + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + (dernier && !suite ? '' : ' Pour continuer, touche le gros bouton.'));
    plusTard(function () { try { (dernier && !suite ? $('versCarte') : c).focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 400);
  }

  /* ───────────── décor de l'accueil ───────────── */
  function heros() {
    var h = $('heros');
    h.innerHTML = '<div class="grand">' + Images.pepin(true) + '</div>' +
      ['M', 'O', 'T', 'S'].map(function (l, i) { return '<b class="vol v' + i + '">' + l + '</b>'; }).join('') +
      ['papillon', 'lune', 'chat', 'bateau'].map(function (k, i) { return '<span class="bulleImg b' + i + '">' + Images.image(k) + '</span>'; }).join('');
    $('motTitre').innerHTML = lettres('aux mots').map(function (l, i) { return l === ' ' ? ' ' : '<i style="--d:' + (i * 0.12) + 's;--c:' + ['#ff6b5e', '#ffcf4a', '#4aa8ff', '#2fbf8a', '#8b6fe8', '#ff9ecb', '#ff9f43', '#4aa8ff'][i] + '">' + l + '</i>'; }).join('');
    $('cartePepin').innerHTML = Images.pepin(true);
  }

  /* ───────────── branchements ───────────── */
  function demarrer() {
    heros(); majSon();
    Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { son.clic(); carte(serieDe(Number(b.dataset.age))); }); });
    $('autreSerie').addEventListener('click', function () { son.clic(); carte(autreSerie(etat.age)); });
    $('maison').addEventListener('click', function () { son.clic(); if (etat.ecran === 'jeu' && !etat.libre) carte(etat.age); else accueil(); });
    $('son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else son.clic(); });
    $('redire').addEventListener('click', function () { if (dernierDit) dire(dernierDit, true); });
    $('suivant').addEventListener('click', suivant);
    $('versCarte').addEventListener('click', function () { son.clic(); if (etat.libre) accueil(); else carte(etat.age); });
    $('continuer').addEventListener('click', function () { son.clic(); if (etat.libre) etat.libre.encore(); else if (etat.mi + 1 < Mots.M[etat.age].length) lancer(etat.mi + 1); else carte(autreSerie(etat.age)); });
    document.addEventListener('keydown', function (e) {
      if (etat.ecran !== 'jeu' || !$('bravo').hidden || e.ctrlKey || e.metaKey || e.altKey) return;
      if (e.key === 'Backspace' && etat.gomme) { etat.gomme(); return; }
      if (e.key === 'Backspace' && etat.touche && !etat.fini) { var pleines = $('zone').querySelectorAll('.case.plein:not(:disabled)'); if (pleines.length) pleines[pleines.length - 1].click(); return; }
      if (e.key && e.key.length === 1 && etat.touche && !etat.fini && !etat.occupe) etat.touche(e.key.toLowerCase());
    });
    window.addEventListener('pagehide', taire);
    // rien ne bouge quand l'onglet est caché, ni quand personne ne touche l'écran depuis 30 secondes
    var veille = 0;
    function eveil() { document.body.classList.remove('repos'); clearTimeout(veille); veille = setTimeout(function () { document.body.classList.add('repos'); }, 30000); }
    ['pointerdown', 'keydown'].forEach(function (t) { document.addEventListener(t, eveil, true); }); eveil();
    document.addEventListener('visibilitychange', function () { document.body.classList.toggle('cache-onglet', document.hidden); if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
    accueil();
  }
  // pour outils/jouer.js : l'état du jeu, en lecture seule
  window.Chasse = { etat: function () { var q = etat.ecran === 'jeu' ? etat.q[etat.qi] : null; return { ecran: etat.ecran, age: etat.age, mi: etat.mi, qi: etat.qi, n: etat.q.length, q: q || null, fini: etat.fini, occupe: !!etat.occupe, fautes: etat.fautes, bravo: !$('bravo').hidden, libre: !!etat.libre }; },
    // pour entrainement.js : la voix, les sons, Pépin et les écrans
    outils: { $: $, el: el, etat: etat, typo: typo, enLettres: enLettres, etiquette: etiquette, bulle: bulle, humeur: humeur, son: son, dire: dire, montrer: montrer, plusTard: plusTard, toutArreter: toutArreter, image: Images.image, pepin: Images.pepin,
      retenir: function (t) { dernierDit = t; }, gerbe: function (e) { var r = e.getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, 34); } } };
  demarrer();
})();
