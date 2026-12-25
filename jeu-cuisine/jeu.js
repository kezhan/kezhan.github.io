// Les petits chefs du monde : le jeu. Les dessins sont dans dessins.js, tout ce qui s'apprend dans donnees.js.
(function () {
  'use strict';
  var D = window.Donnees, G = window.Dessins;
  function $(s) { return document.querySelector(s); }
  function tous(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var FLECHE = ' <svg viewBox="0 0 24 24" aria-hidden="true"><path d="M8 5l10 7-10 7z"/></svg>';

  // espaces insécables : ni « ? » ni « ! » tout seul au début d'une ligne
  function typo(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (g|kg|cl|dl|ml|L|°C|h|min|minutes|heures|secondes)(?![a-zà-ÿ])/g, '$1\u00a0$2').replace(/(\d) (€|000)/g, '$1\u00a0$2'); }

  /* ───────────── ce qui est gardé dans le navigateur (rien ne sort de l'appareil) ───────────── */
  var CLE = 'petits-chefs', mem = { son: true, faits: { 4: [], 7: [], 9: [] } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      if (lu.son === false) mem.son = false;
      [4, 7, 9].forEach(function (a) { if (lu.faits && Array.isArray(lu.faits[a])) mem.faits[a] = lu.faits[a].filter(function (x) { return typeof x === 'string'; }); });
    }
  } catch (e) { /* navigation privée : on joue sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  /* ───────────── sons (Web Audio) et voix ───────────── */
  var ac = null, voix = null;
  function audio() {
    if (!mem.son) return null;
    try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol, glisse) {
    var a = audio(); if (!a) return;
    try {
      var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
      if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* pas de son : le jeu continue */ }
  }
  var son = {
    clic: function () { note(520, 0, 0.07, 'triangle', 0.12); },
    prend: function () { note(660, 0, 0.09, 'sine', 0.14, 880); },
    pose: function () { note(300, 0, 0.12, 'sine', 0.24, 140); note(900, 0.05, 0.1, 'triangle', 0.08); },
    tic: function (haut) { note(haut ? 740 : 560, 0, 0.06, 'square', 0.05); },
    oups: function () { note(392, 0, 0.18, 'triangle', 0.13); note(330, 0.16, 0.26, 'triangle', 0.13); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 'triangle', 0.17); }); },
    fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.18); }); note(2093, 1, 0.5, 'sine', 0.06); }
  };
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(txt) {
    if (!mem.son || !window.speechSynthesis || !window.SpeechSynthesisUtterance) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(String(txt).replace(/<[^>]+>/g, '').replace(/[«»]/g, ''));
      u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images et le texte suffisent */ }
  }

  /* ───────────── confettis ───────────── */
  var fete = (function () {
    var c = $('#fete'), x = c.getContext('2d'), ps = [], tourne = false, COULEURS = ['#e8413a', '#ffc233', '#3fa35b', '#4aa8d8', '#6b4a8e', '#ff8c2b'];
    function taille() { c.width = window.innerWidth; c.height = window.innerHeight; }
    function pas() {
      x.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.vie > 0 && p.y < c.height + 30; });
      ps.forEach(function (p) {
        p.vy += 0.22; p.x += p.vx; p.y += p.vy; p.a += p.va; p.vie--;
        x.save(); x.translate(p.x, p.y); x.rotate(p.a); x.globalAlpha = Math.min(1, p.vie / 30); x.fillStyle = p.c;
        if (p.rond) { x.beginPath(); x.arc(0, 0, p.t / 2, 0, 7); x.fill(); } else x.fillRect(-p.t / 2, -p.t / 3, p.t, p.t / 1.6);
        x.restore();
      });
      if (ps.length) requestAnimationFrame(pas); else { tourne = false; x.clearRect(0, 0, c.width, c.height); }
    }
    return {
      gerbe: function (px, py, n) {
        if (CALME.matches) return;
        taille();
        for (var i = 0; i < n; i++) { var a = -Math.PI / 2 + (Math.random() - 0.5) * 2.2, v = 4 + Math.random() * 8; ps.push({ x: px, y: py, vx: Math.cos(a) * v, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - 0.5) * 0.4, t: 8 + Math.random() * 9, c: COULEURS[i % COULEURS.length], rond: i % 3 === 0, vie: 90 + Math.random() * 50 }); }
        if (!tourne) { tourne = true; requestAnimationFrame(pas); }
      }
    };
  })();
  function feteSur(e, n) { var r = e.getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, n || 26); }

  /* ───────────── l'état du jeu ───────────── */
  var etat = { ecran: 'accueil', age: null, mi: 0, ki: 0, pas: 0, manches: [], auRedimensionnement: null };
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(f, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); $('#bravo').hidden = true; etat.auRedimensionnement = null; }
  function melange(t) { var a = t.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function missions() { return D.MISSIONS[etat.age]; }
  function mission() { return missions()[etat.mi]; }
  function faite(m) { return mem.faits[etat.age].indexOf(m.id) >= 0; }
  function toutFait() { return missions().every(faite); }
  function prochaine() { var L = missions(); for (var i = 0; i < L.length; i++) if (!faite(L[i])) return i; return -1; }
  function petit() { return etat.age === 4; }

  /* trois séries, et le niveau qui suit l'enfant (joueurs.js) */
  var SERIES = [4, 7, 9], JR = window.Joueurs, avances = {}, loin = 0;
  var NIVEAUX = { 4: [3, 3.3, 3.7, 4, 4.4, 4.7, 5.1, 5.4, 5.7], 7: [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.1, 8.4, 8.7], 9: [8.8, 9.3, 9.8, 10.3, 10.8, 11.3, 11.8, 12.3, 12.8, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return D.MISSIONS[a].every(function (m) { return mem.faits[a].indexOf(m.id) >= 0; }); }
  function choisirPorte(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && mem.faits[9].length > 0) ? 9 : p; }
  function dAvance(a) {   // les missions ouvertes d'avance à un enfant qui les sait sans doute
    if (!joueur()) return 0; var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(missions().length - 1, (avances[porte] || 0) - (a === 9 ? NIVEAUX[7].length : 0)));
  }
  function majSeries() {
    var i = SERIES.indexOf(etat.age); loin = dAvance(etat.age); $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || mem.faits[9].length > 0 || cran() >= 8.8);
  }

  function montrer(nom) {
    etat.ecran = nom; document.body.dataset.ecran = nom; document.body.dataset.age = etat.age === 9 ? 7 : etat.age || ''; document.body.dataset.serie = etat.age || '';
    ['accueil', 'carnet', 'jeu', 'fin'].forEach(function (s) { $('#' + s).hidden = s !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'jeu' ? 'Revenir au carnet des missions' : 'Revenir à l’accueil');
    $('#progres').hidden = nom !== 'jeu';
    $('#redire').hidden = nom !== 'jeu' && nom !== 'carnet';
  }

  /* ───────────── accueil ───────────── */
  function accueil() {
    toutArreter(); etat.age = null; montrer('accueil');
  }
  function preparerAccueil() {
    $('#heros').innerHTML = '<div class="globe">' + G.carte() + '</div><div class="grand">' + G.pistou() + '</div>' +
      ['pizza', 'sushi', 'tajine', 'pho', 'tacos', 'thieb'].map(function (id, i) { return '<div class="vol v' + i + '">' + G.svg(id) + '</div>'; }).join('');
    $('#chef').innerHTML = G.pistou(true); $('#carnetChef').innerHTML = G.pistou(true); $('#bravoChef').innerHTML = G.pistou(); $('#finChef').innerHTML = G.pistou();
    $('#bravoEtoile').innerHTML = G.svg('etoile');
  }

  /* ───────────── le carnet des missions ───────────── */
  var motCarnet = '';
  function carnet() {
    toutArreter(); montrer('carnet'); majSeries();
    var L = missions(), ici = prochaine(), n = L.filter(faite).length;
    motCarnet = ici < 0 ? 'Toutes les missions sont réussies. Tu peux rejouer celle que tu veux.' : (petit() ? 'Touche l’assiette qui brille.' : 'Choisis la mission qui brille pour continuer ton voyage.');
    $('#carnetSur').textContent = n + ' mission' + (n > 1 ? 's' : '') + ' sur ' + L.length;
    $('#carnetMot').textContent = typo(motCarnet);
    $('#diplome').hidden = ici >= 0;
    $('#etapes').innerHTML = L.map(function (m, i) {
      var f = faite(m), ouvert = f || i === ici || i <= loin, c = f ? 'faite' : (i === ici ? 'ici' : ouvert ? 'libre' : 'fermee');
      return '<li><button type="button" class="etape ' + c + '" data-i="' + i + '" aria-label="Mission ' + (i + 1) + ' : ' + m.titre + (f ? ' (réussie)' : (ouvert ? '' : ' (pas encore ouverte)')) + '">' +
        '<span class="num">' + (i + 1) + '</span><span class="img">' + G.svg(m.icone) + '</span><b>' + typo(m.titre) + '</b>' +
        '<span class="etat">' + (f ? G.svg('etoile') : (ouvert ? '' : '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 11h12v9H6zM8.5 11V8a3.5 3.5 0 0 1 7 0v3"/></svg>')) + '</span></button></li>';
    }).join('');
    if (petit()) dire(motCarnet);
  }
  function clicCarnet(e) {
    var b = e.target.closest('.etape'); if (!b) return;
    if (b.classList.contains('fermee')) {
      son.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non');
      var mot = 'Cette mission s’ouvrira bientôt. Termine d’abord celle qui brille !';
      $('#carnetMot').textContent = typo(mot); dire(mot);
      var ici = $('.etape.ici'); if (ici) { ici.classList.remove('appel'); void ici.offsetWidth; ici.classList.add('appel'); }
      return;
    }
    son.clic(); lancer(+b.dataset.i);
  }

  /* ───────────── une mission ───────────── */
  var consigneDite = '';
  function consigne(html) {
    html = typo(html); $('#consigne').innerHTML = html; consigneDite = html;
    var a = $('#aide'); a.hidden = true; a.textContent = '';
    if (petit()) dire(html);
  }
  function aider(txt, ton, muet) {
    var a = $('#aide'); a.hidden = false; a.className = ton || 'info'; a.textContent = typo(txt);
    a.style.animation = 'none'; void a.offsetWidth; a.style.animation = '';
    if (petit() && !muet) dire(txt);
  }
  function chef(humeur) { if (humeur === 'pense') etat.fautes++; var c = $('#chef'); c.className = ''; void c.offsetWidth; if (humeur) c.className = humeur; }
  function nombreDePas(k) { return k.type === 'carte' ? k.plats.length : 1; }
  function dessinerProgres() {
    var n = etat.manches.reduce(function (s, k) { return s + nombreDePas(k); }, 0), h = '';
    for (var i = 0; i < n; i++) h += '<li' + (i === 0 ? ' class="ici"' : '') + '><span>' + (i + 1) + '</span></li>';
    $('#progres').innerHTML = h;
  }
  function pasFait() {
    var l = tous('#progres li'); if (l[etat.pas]) { l[etat.pas].className = 'fait pop'; }
    etat.pas++; if (l[etat.pas]) l[etat.pas].className = 'ici';
  }
  function lancer(i) {
    toutArreter(); etat.mi = i; etat.ki = 0; etat.pas = 0; etat.fautes = 0; etat.manches = D.tirage(mission());
    montrer('jeu'); dessinerProgres(); manche();
  }
  var TYPES = {};
  function manche() {
    var k = etat.manches[etat.ki], z = $('#zone');
    etat.auRedimensionnement = null;
    $('#suite').hidden = true; $('#suite').onclick = null; chef('');
    z.className = k.type; document.body.dataset.type = k.type; z.innerHTML = ''; z.scrollTop = 0;
    TYPES[k.type](k, z);
  }
  function attendreSuite(apres) {
    var s = $('#suite'); s.hidden = false; s.onclick = function () { s.hidden = true; s.onclick = null; son.clic(); taire(); apres(); };
    try { s.focus({ preventScroll: true }); } catch (e) { /* vieux navigateur */ }
  }
  // la manche est gagnée : un mot d'explication, puis la suite (à 7 ans on laisse le temps de lire, à 4 ans la voix le dit)
  function reussi(texte, sansPas) {
    if (!sansPas) pasFait();
    son.bravo(); chef('joie'); feteSur($('#chef'), 22);
    if (texte) aider(texte, 'ok');
    if (!petit() && texte) attendreSuite(suivante);
    else plusTard(suivante, texte ? 1500 + texte.length * 62 : 1300);
  }
  function suivante() {
    etat.ki++;
    if (etat.ki >= etat.manches.length) missionFinie(); else manche();
  }
  function secouer(e) { e.classList.remove('non'); void e.offsetWidth; e.classList.add('non'); }

  /* ── « Touche la pomme » : reconnaître un aliment parmi trois ou quatre ── */
  TYPES.trouve = function (k, z) {
    var a = D.ALIMENTS[k.bon], erreurs = 0, fini = false;
    consigne('Touche <b>' + a.n + '</b>.');
    z.style.setProperty('--n', k.choix.length);
    z.innerHTML = '<div class="table">' + melange(k.choix).map(function (id) {
      return '<button type="button" class="image" data-id="' + id + '" aria-label="' + D.ALIMENTS[id].c + '">' + G.svg(id) + '<i>' + D.ALIMENTS[id].c + '</i></button>';
    }).join('') + '</div>';
    z.onclick = function (e) {
      var b = e.target.closest('.image'); if (!b || fini) return;
      var id = b.dataset.id;
      if (id === k.bon) {
        fini = true; b.classList.add('oui'); tous('.image', z).forEach(function (x) { x.disabled = true; x.classList.remove('indice'); }); feteSur(b, 18);
        reussi('Oui ! ' + (a.plus || (a.pl ? 'Ce sont ' : 'C’est ') + a.n + '.'));
      } else {
        erreurs++; son.oups(); secouer(b); chef('pense');
        var o = D.ALIMENTS[id];
        aider((o.pl ? 'Ça, ce sont ' : 'Ça, c’est ') + o.n + '. ' + a.i);
        if (erreurs >= 2) z.querySelector('[data-id="' + k.bon + '"]').classList.add('indice');
      }
    };
  };

  /* ── trier : chaque chose à sa place (on touche l'objet puis le bac, ou on le fait glisser) ── */
  TYPES.tri = function (k, z) {
    var choisi = null, reste = k.items.length, erreurs = {}, glisse = null, avale = null;
    consigne(k.consigne);
    z.style.setProperty('--n', k.bacs.length); z.dataset.n = k.bacs.length;
    var h = '<div id="plateau">' + melange(k.items.map(function (it, i) { return i; })).map(function (i) {
      var it = k.items[i], a = it.id ? D.ALIMENTS[it.id] : null, img = it.id || it.img;
      return '<button type="button" class="jeton' + (it.txt ? ' texte' : '') + (img ? '' : ' nu') + '" data-i="' + i + '"' + (a ? ' aria-label="' + a.c + '"' : '') + '>' + (img ? G.svg(img) : '') + '<i>' + (it.txt ? typo(it.txt) : a.c) + '</i></button>';
    }).join('') + '</div><div id="bacs">' + k.bacs.map(function (id) {
      var b = D.BACS[id];
      return '<div class="bac" data-bac="' + id + '" role="button" tabindex="0" aria-label="' + b.nom + '"><span class="img">' + G.svg(id) + '</span><b>' + b.nom + (b.sous ? '<small>' + b.sous + '</small>' : '') + '</b><span class="dedans"></span></div>';
    }).join('') + '</div>';
    z.innerHTML = h;
    function nomDe(it) { return it.id ? D.ALIMENTS[it.id].n : it.txt; }
    function lacher() { if (choisi) choisi.classList.remove('choisi'); choisi = null; z.classList.remove('main'); }
    function poser(j, bac) {
      var it = k.items[+j.dataset.i];
      j.style.transform = ''; j.classList.remove('porte');
      lacher();
      if (it.bac === bac.dataset.bac) {
        j.disabled = true; j.classList.add('range'); bac.querySelector('.dedans').appendChild(j);
        tous('.bac', z).forEach(function (b) { b.classList.remove('indice'); });
        bac.classList.remove('miam'); void bac.offsetWidth; bac.classList.add('miam');
        son.pose(); chef('joie'); reste--;
        if (!reste) reussi('Oui ! ' + it.fait); else aider('Oui ! ' + it.fait, 'ok');
      } else {
        erreurs[j.dataset.i] = (erreurs[j.dataset.i] || 0) + 1;
        son.oups(); secouer(j); chef('pense');
        aider('Pas tout à fait. ' + it.fait);
        if (erreurs[j.dataset.i] >= 2) z.querySelector('.bac[data-bac="' + it.bac + '"]').classList.add('indice');
      }
    }
    z.onclick = function (e) {
      if (avale) { var av = avale; avale = null; if (e.target.closest('.jeton') === av) return; }   // le clic qui suit un glisser n'est pas un choix
      var j = e.target.closest('.jeton'), bac = e.target.closest('.bac');
      if (j && !j.disabled) {
        if (choisi === j) { lacher(); return; }
        lacher(); choisi = j; j.classList.add('choisi'); z.classList.add('main'); son.prend();
        if (petit()) dire(nomDe(k.items[+j.dataset.i]));
      } else if (bac) {
        if (choisi) poser(choisi, bac);
        else { var b = D.BACS[bac.dataset.bac]; if (petit()) dire((b.dit || b.nom) + '. Touche d’abord un aliment.'); else aider('Touche d’abord une étiquette du plateau, puis sa place.', 'info'); }
      }
    };
    z.onkeydown = function (e) { var bac = e.target.closest && e.target.closest('.bac'); if (bac && (e.key === 'Enter' || e.key === ' ')) { e.preventDefault(); bac.click(); } };
    // glisser-déposer au doigt ou à la souris
    z.onpointerdown = function (e) {
      var j = e.target.closest('.jeton'); if (!j || j.disabled || (e.button && e.button !== 0)) return;
      if (glisse) { glisse.j.style.transform = ''; glisse.j.classList.remove('porte'); }   // un deuxième doigt : le premier jeton retourne à sa place
      glisse = { j: j, x: e.clientX, y: e.clientY, id: e.pointerId, parti: false };
    };
    z.onpointermove = function (e) {
      if (!glisse || e.pointerId !== glisse.id) return;
      var dx = e.clientX - glisse.x, dy = e.clientY - glisse.y;
      if (!glisse.parti && dx * dx + dy * dy > 144) {
        glisse.parti = true; glisse.j.classList.add('porte'); lacher(); son.prend();
        try { glisse.j.setPointerCapture(glisse.id); } catch (er) { /* rien */ }
        if (petit()) dire(nomDe(k.items[+glisse.j.dataset.i]));
      }
      if (glisse.parti) { glisse.j.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.08)'; e.preventDefault(); }
    };
    function fin(e) {
      if (!glisse || e.pointerId !== glisse.id) return;
      var g = glisse; glisse = null;
      if (!g.parti) return;
      avale = g.j; setTimeout(function () { avale = null; }, 60);
      g.j.style.visibility = 'hidden';
      var dessous = document.elementFromPoint(e.clientX, e.clientY), bac = dessous && dessous.closest ? dessous.closest('.bac') : null;
      g.j.style.visibility = '';
      if (bac && e.type !== 'pointercancel') poser(g.j, bac); else { g.j.style.transform = ''; g.j.classList.remove('porte'); }
    }
    z.onpointerup = fin; z.onpointercancel = fin;
  };

  /* ── remettre une recette dans l'ordre : on cherche chaque fois l'étape suivante ── */
  TYPES.ordre = function (k, z) {
    var n = k.etapes.length, prochain = 0, erreurs = 0, images = k.etapes.every(function (e) { return e.img; }) && petit();
    var MOTS = ['en premier', 'en deuxième', 'en troisième', 'en quatrième', 'en dernier'];
    function question() { return prochain === n - 1 ? 'en dernier' : MOTS[prochain]; }
    consigne(petit() ? '<b>' + k.titre + '.</b> Que fait-on en premier ?' : '<b>' + k.titre + ' :</b> remets les étapes dans l’ordre. Que fait-on en premier ?');
    z.classList.add(images ? 'images' : 'textes'); z.style.setProperty('--n', n); z.dataset.n = n;
    var ordre; do { ordre = melange(k.etapes.map(function (e, i) { return i; })); } while (ordre.every(function (v, i) { return v === i; }));
    z.innerHTML = '<div class="entete"><span class="img">' + G.svg(k.plat) + '</span><h3>' + k.titre + '</h3></div>' +
      '<ol id="cases">' + k.etapes.map(function (e, i) { return '<li class="case' + (i === 0 ? ' attend' : '') + '"><span class="num">' + (i + 1) + '</span></li>'; }).join('') + '</ol>' +
      '<div id="cartes">' + ordre.map(function (i) { var e = k.etapes[i]; return '<button type="button" class="etape-carte" data-i="' + i + '"' + (images ? ' aria-label="' + e.txt + '"' : '') + '>' + (e.img ? G.svg(e.img) : '') + '<i>' + typo(e.txt) + '</i></button>'; }).join('') + '</div>';
    z.onclick = function (ev) {
      var b = ev.target.closest('.etape-carte'); if (!b || b.disabled || prochain >= n) return;
      var i = +b.dataset.i, e = k.etapes[prochain];
      if (i === prochain) {
        var cases = tous('.case', z);
        b.disabled = true; b.classList.add('place'); b.classList.remove('indice'); cases[prochain].appendChild(b); cases[prochain].classList.remove('attend');
        son.pose(); chef('joie'); erreurs = 0; prochain++;
        if (prochain === n) { reussi(petit() ? e.txt + ' Bravo, la recette est finie !' : 'Bravo ! La recette est dans le bon ordre.'); return; }
        cases[prochain].classList.add('attend');
        $('#consigne').innerHTML = '<b>' + k.titre + (petit() ? '.</b> Et ' : ' :</b> et ') + question() + '\u00a0?'; consigneDite = $('#consigne').innerHTML;
        if (petit()) { aider(e.txt, 'ok', true); dire(e.txt + ' Et ' + question() + ' ?'); } else $('#aide').hidden = true;
      } else {
        erreurs++; son.oups(); secouer(b); chef('pense');
        aider(e.aide);
        if (erreurs >= 2) z.querySelector('.etape-carte[data-i="' + prochain + '"]').classList.add('indice');
      }
    };
  };

  /* ── la mappemonde : placer chaque plat dans son pays ── */
  TYPES.carte = function (k, z) {
    var ids = k.etiquettes ? k.plats.map(function (p) { return D.PLATS[p].pays; }) : k.pays || Object.keys(D.PAYS).filter(function (id) { return !D.PAYS[id].loin; });
    var tour = 0, erreurs = 0, attend = false;
    z.innerHTML = '<div id="monde"><div id="mappe">' + G.carte(ids) + '<svg id="fils" aria-hidden="true"></svg>' +
      ids.map(function (id) { var p = D.PAYS[id]; return '<button type="button" class="pin' + (k.etiquettes ? ' nomme' : '') + '" data-pays="' + id + '" aria-label="' + (k.etiquettes ? p.nom : 'Un pays à découvrir') + '"><span class="rond">?</span><span class="nom">' + p.nom + '</span></button>'; }).join('') +
      '</div><ol id="assiettes" aria-label="Plats déjà placés">' + k.plats.map(function () { return '<li></li>'; }).join('') + '</ol></div>' +
      '<aside id="fiche"><div class="img"></div><h3></h3><p class="desc"></p><p class="ou"></p></aside>';
    var mappe = $('#mappe');
    function placer() {
      var W = mappe.clientWidth, H = mappe.clientHeight; if (!W || !H) return;
      var r = Math.max(22, Math.min(34, W / 24)), pins = tous('.pin', mappe);
      // la carte remplit son cadre en gardant ses proportions (comme preserveAspectRatio « meet »)
      var e = Math.min(W / G.LARGEUR, H / G.HAUTEUR), ox = (W - G.LARGEUR * e) / 2, oy = (H - G.HAUTEUR * e) / 2;
      var pts = pins.map(function (b) {
        var p = D.PAYS[b.dataset.pays], q = G.projeter(p.lon, p.lat), ax = ox + q[0] * e, ay = oy + q[1] * e, l = Math.sqrt(p.vers[0] * p.vers[0] + p.vers[1] * p.vers[1]);
        return { ax: ax, ay: ay, tx: ax + p.vers[0] / l * r * 1.9, ty: ay + p.vers[1] / l * r * 1.9, x: 0, y: 0 };
      });
      pts.forEach(function (p) { p.x = p.tx; p.y = p.ty; });
      for (var it = 0; it < 260; it++) {
        for (var i = 0; i < pts.length; i++) for (var j = i + 1; j < pts.length; j++) {
          var a = pts[i], b = pts[j], dx = b.x - a.x, dy = b.y - a.y, d = Math.sqrt(dx * dx + dy * dy) || 0.01, m = 2 * r + 10;
          if (d < m) { var s = (m - d) / 2 / d; a.x -= dx * s; a.y -= dy * s; b.x += dx * s; b.y += dy * s; }
        }
        pts.forEach(function (p) { p.x += (p.tx - p.x) * 0.03; p.y += (p.ty - p.y) * 0.03; p.x = Math.max(r + 4, Math.min(W - r - 4, p.x)); p.y = Math.max(r + 4, Math.min(H - r - 22, p.y)); });
      }
      var fils = '';
      pins.forEach(function (b, i) {
        var p = pts[i]; b.style.left = p.x + 'px'; b.style.top = p.y + 'px'; b.style.setProperty('--r', r + 'px');
        fils += '<path d="M' + p.ax.toFixed(1) + ' ' + p.ay.toFixed(1) + 'L' + p.x.toFixed(1) + ' ' + p.y.toFixed(1) + '"/><circle cx="' + p.ax.toFixed(1) + '" cy="' + p.ay.toFixed(1) + '" r="' + Math.max(3.5, r / 6).toFixed(1) + '"/>';
      });
      var f = $('#fils'); f.setAttribute('viewBox', '0 0 ' + W + ' ' + H); f.innerHTML = fils;
    }
    function poserQuestion() {
      var id = k.plats[tour], plat = D.PLATS[id], p = D.PAYS[plat.pays];
      erreurs = 0; attend = false;
      consigne('Où cuisine-t-on ce plat ? Trouve <b>' + p.le + '</b> sur la carte.');
      var f = $('#fiche'); f.className = '';
      f.querySelector('.img').innerHTML = G.svg(id); f.querySelector('h3').textContent = plat.nom; f.querySelector('.desc').textContent = typo(plat.desc);
      f.querySelector('.ou').textContent = k.etiquettes ? 'Lis les étiquettes pour trouver ' + p.le + '.' : typo(p.ou);
      tous('.pin', mappe).forEach(function (b) { b.classList.remove('indice'); });
    }
    z.onclick = function (ev) {
      var b = ev.target.closest('.pin'); if (!b || b.disabled || attend) return;
      var id = k.plats[tour], plat = D.PLATS[id], bon = D.PAYS[plat.pays], touche = D.PAYS[b.dataset.pays];
      if (b.dataset.pays === plat.pays) {
        attend = true;
        b.disabled = true; b.classList.add('trouve', 'nomme'); b.classList.remove('indice'); b.querySelector('.rond').innerHTML = G.svg(id); b.setAttribute('aria-label', bon.nom + ' : ' + plat.nom);
        var li = tous('#assiettes li')[tour]; li.innerHTML = G.svg(id) + '<i>' + bon.nom + '</i>'; li.className = 'pleine';
        pasFait(); son.bravo(); chef('joie'); feteSur(b, 20);
        $('#fiche').className = 'gagne';
        aider('Oui ! ' + plat.fait, 'ok');
        tour++;
        attendreSuite(function () { if (tour >= k.plats.length) suivante(); else poserQuestion(); });
      } else {
        erreurs++; son.oups(); secouer(b); chef('pense');
        b.classList.add('nomme'); b.setAttribute('aria-label', touche.nom);
        aider('Ici, c’est ' + touche.le + '. ' + (k.etiquettes ? 'Cherche l’étiquette « ' + bon.nom + ' ».' : bon.ou));
        if (erreurs >= 2) mappe.querySelector('.pin[data-pays="' + plat.pays + '"]').classList.add('indice');
      }
    };
    placer(); etat.auRedimensionnement = placer; plusTard(placer, 350);
    poserQuestion();
  };

  /* ── doubler ou diviser par deux les quantités d'une recette ── */
  function quantite(l, v) { return l.u ? v + ' ' + l.u + ' ' + l.nom : v + ' ' + (v > 1 ? l.des : l.un); }
  function tetes(n) { var s = ''; for (var i = 0; i < n; i++) s += '<i></i>'; return '<span class="tetes" aria-hidden="true">' + s + '</span>'; }
  // comment expliquer chaque changement de taille : une piste, puis le calcul, puis le mot de la fin
  function n2(x) { return String(x).replace('.', ','); }
  var FACTEURS = {
    '2': { signe: '× 2', mot: '<b>deux fois plus</b>', piste: function (q, u) { return 'Deux fois plus, c’est le nombre ajouté à lui-même : ' + q + u + ' + ' + q + u + ', ça fait combien ?'; }, calcul: function (q) { return q + ' + ' + q + ' = ' + q * 2 + '.'; }, gagne: function (q) { return 'Tout est doublé : ' + q + ' + ' + q + ' = ' + q * 2 + '.'; } },
    '0.5': { signe: '÷ 2', mot: '<b>la moitié</b>', piste: function (q, u) { return 'La moitié de ' + q + u + ' : quel nombre, ajouté à lui-même, donne ' + q + ' ?'; }, calcul: function (q) { return q / 2 + ' + ' + q / 2 + ' = ' + q + '.'; }, gagne: function (q) { return 'Tout est partagé en deux : ' + q / 2 + ' + ' + q / 2 + ' = ' + q + '.'; } },
    '3': { signe: '× 3', mot: '<b>trois fois plus</b>', piste: function (q, u) { return 'Trois fois plus : ' + q + ' + ' + q + ' + ' + q + u + ', ça fait combien ?'; }, calcul: function (q) { return '3 × ' + q + ' = ' + q * 3 + '.'; }, gagne: function (q) { return 'Tout est multiplié par trois : 3 × ' + q + ' = ' + q * 3 + '.'; } },
    '0.33': { signe: '÷ 3', mot: '<b>trois fois moins</b>', piste: function (q, u) { return 'Partage ' + q + u + ' en trois parts égales. Combien dans une part ?'; }, calcul: function (q) { return q + ' ÷ 3 = ' + q / 3 + '.'; }, gagne: function (q) { return 'Tout est partagé en trois : ' + q + ' ÷ 3 = ' + q / 3 + '.'; } },
    '1.5': { signe: '× 1,5', mot: '<b>une fois et demie</b>', piste: function (q, u) { return 'Tu ajoutes la moitié des invités : ajoute aussi la moitié de ' + q + u + '.'; }, calcul: function (q) { return 'la moitié de ' + q + ', c’est ' + n2(q / 2) + ', et ' + q + ' + ' + n2(q / 2) + ' = ' + n2(q * 1.5) + '.'; }, gagne: function (q) { return 'C’est une fois et demie : ' + q + ' + ' + n2(q / 2) + ' = ' + n2(q * 1.5) + '.'; } },
    '0.75': { signe: '× ¾', mot: '<b>les trois quarts</b>', piste: function (q, u) { return '6, ce sont les trois quarts de 8. Partage ' + q + u + ' en quatre, et garde trois parts.'; }, calcul: function (q) { return q + ' ÷ 4 = ' + n2(q / 4) + ', et 3 × ' + n2(q / 4) + ' = ' + n2(q * 0.75) + '.'; }, gagne: function (q) { return 'Ce sont les trois quarts : ' + q + ' ÷ 4 = ' + n2(q / 4) + ', puis 3 × ' + n2(q / 4) + ' = ' + n2(q * 0.75) + '.'; } },
    '2.5': { signe: '× 2,5', mot: '<b>deux fois et demie</b>', piste: function (q, u) { return '10, c’est deux fois 4, plus la moitié de 4. Fais pareil avec ' + q + u + '.'; }, calcul: function (q) { return q + ' + ' + q + ' + ' + n2(q / 2) + ' = ' + n2(q * 2.5) + '.'; }, gagne: function (q) { return 'C’est deux fois et demie : ' + q + ' + ' + q + ' + ' + n2(q / 2) + ' = ' + n2(q * 2.5) + '.'; } }
  };
  TYPES.quantites = function (k, z) {
    var f = k.vers / k.de, F = FACTEURS[Math.round(f * 100) / 100], vals = k.lignes.map(function (l) { return l.q; }), rates = {}, fini = false;
    consigne('La recette est pour ' + k.de + ' personnes, mais vous serez <b>' + k.vers + '</b>' + (k.cache ? '. Trouve la bonne quantité de chaque ingrédient.' : ' : il faut ' + F.mot + ' de chaque ingrédient.'));
    z.innerHTML = '<div class="fiche-q modele"><header><span class="img">' + G.svg(k.plat) + '</span><div><h3>' + k.titre + '</h3><small>' + k.sous + '</small></div></header>' +
      '<p class="pour">Pour <b>' + k.de + '</b> personnes ' + tetes(k.de) + '</p><ul>' + k.lignes.map(function (l) { return '<li><b>' + (l.u ? l.q + ' ' + l.u : l.q) + '</b> ' + (l.u ? l.nom : (l.q > 1 ? l.des : l.un)) + '</li>'; }).join('') + '</ul></div>' +
      '<div class="fleche" aria-hidden="true"><svg viewBox="0 0 60 40"><path d="M4 20H44M32 6L50 20L32 34" fill="none"/></svg><b>' + (k.cache ? '× ?' : F.signe) + '</b></div>' +
      '<div class="fiche-q atoi"><p class="pour">Pour <b>' + k.vers + '</b> personnes ' + tetes(k.vers) + '</p><ul>' + k.lignes.map(function (l, i) {
        return '<li class="ligne" data-i="' + i + '"><button type="button" class="moins" aria-label="Moins">−</button><output aria-live="polite"></output><button type="button" class="plus" aria-label="Plus">+</button><span class="quoi"></span></li>';
      }).join('') + '</ul><button type="button" id="valider" class="gros">C’est prêt !</button></div>';
    function maxi(l) { return Math.max(l.q, l.q * k.vers / k.de) * 2; }
    function afficher(i) {
      var l = k.lignes[i], li = z.querySelector('.ligne[data-i="' + i + '"]'), v = vals[i];
      li.querySelector('output').textContent = l.u ? v + ' ' + l.u : v;
      li.querySelector('.quoi').textContent = l.u ? l.nom : (v > 1 ? l.des : l.un);
      li.querySelector('.moins').disabled = fini || v <= 0; li.querySelector('.plus').disabled = fini || v >= maxi(l);
    }
    k.lignes.forEach(function (l, i) { afficher(i); });
    z.onclick = function (e) {
      if (fini) return;
      var b = e.target.closest('button'); if (!b) return;
      var li = b.closest('.ligne');
      if (li) {
        var i = +li.dataset.i, l = k.lignes[i], haut = b.classList.contains('plus');
        vals[i] = Math.max(0, Math.min(maxi(l), vals[i] + (haut ? l.pas : -l.pas)));
        li.classList.remove('ok', 'ko'); son.tic(haut); afficher(i); return;
      }
      if (b.id !== 'valider') return;
      var faux = [];
      k.lignes.forEach(function (l, i) {
        var bon = vals[i] === l.q * k.vers / k.de, li2 = z.querySelector('.ligne[data-i="' + i + '"]');
        li2.classList.toggle('ok', bon); li2.classList.toggle('ko', !bon); if (!bon) faux.push(i);
      });
      if (!faux.length) {
        fini = true; k.lignes.forEach(function (l, i) { afficher(i); }); b.disabled = true;
        reussi('Bravo ! ' + F.gagne(k.lignes[0].q));
      } else {
        var j = faux[0], l = k.lignes[j], u = l.u ? ' ' + l.u : '';
        rates[j] = (rates[j] || 0) + 1; son.oups(); chef('pense');
        aider(rates[j] < 2 ? (faux.length > 1 ? 'Regarde la première ligne en orange. ' : 'Regarde la ligne en orange. ') + F.piste(l.q, u) : 'Je t’aide : ' + F.calcul(l.q) + ' Il faut ' + quantite(l, l.q * k.vers / k.de) + '.');
      }
    };
  };

  /* ── peser avec des poids, ou verser avec des mesures : on compose la quantité exacte ── */
  function dessinBalance(img) {
    return '<svg class="bal" viewBox="0 0 320 210" aria-hidden="true"><g stroke="#3b2a20" stroke-width="4" stroke-linejoin="round" stroke-linecap="round">' +
      '<path d="M150 60H170V176H150Z" fill="#c98b52"/><path d="M110 176H210L222 200H98Z" fill="#e8413a"/>' +
      '<g class="fleau"><path d="M40 52H280V64H40Z" fill="#ffc233"/><g class="plat pg"><path d="M50 60L18 122M50 60L82 122" fill="none"/><path d="M8 122H92C88 142 12 142 8 122Z" fill="#b8c4cc"/><svg x="18" y="52" width="64" height="72" viewBox="0 0 100 100">' + G.svg(img).replace(/<\/?svg[^>]*>/g, '') + '</svg></g>' +
      '<g class="plat pd"><path d="M270 60L238 122M270 60L302 122" fill="none"/><path d="M228 122H312C308 142 232 142 228 122Z" fill="#b8c4cc"/><g class="pile"></g></g></g><circle cx="160" cy="58" r="11" fill="#fff8ea"/></g></svg>';
  }
  function dessinPichet() {
    var h = '<svg class="pichet" viewBox="0 0 240 230" aria-hidden="true"><g stroke="#3b2a20" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"><path d="M178 60C226 60 226 160 176 156" fill="none" stroke-width="10"/><path d="M50 14H186L176 216H64Z" fill="#fff"/><clipPath id="dansPichet"><path d="M50 14H186L176 216H64Z"/></clipPath><g clip-path="url(#dansPichet)"><g class="eau"><path d="M40 18H200V240H40Z" fill="#8fd0ee" stroke="none"/></g></g><path d="M50 14H186L176 216H64Z" fill="none"/><path d="M50 14L34 6" fill="none"/>';
    for (var v = 10; v <= 100; v += 10) { var y = 210 - v * 1.8, g = v % 50 === 0; h += '<path d="M68 ' + y + 'H' + (g ? 98 : 84) + '" stroke="#e8413a" stroke-width="3" fill="none"/>' + (g ? '<text x="104" y="' + (y + 7) + '" font-family="Baloo 2,sans-serif" font-weight="800" font-size="20" fill="#b32a24" stroke="none">' + (v === 100 ? '1 L' : v + ' cl') + '</text>' : ''); }
    return h + '</g></svg>';
  }
  TYPES.mesurer = function (k, z) {
    var g = k.unite === 'g', mis = [], rates = 0, fini = false;
    consigne(k.q);
    z.innerHTML = '<div class="mesure-vue">' + (g ? dessinBalance(k.img) : dessinPichet()) + '</div><div class="mesure-main"><p class="mesure-dit">' + (g ? 'Touche un poids pour l’ajouter. Touche-le dans la liste pour l’enlever.' : 'Touche une mesure pour la verser. Touche-la dans la liste pour l’enlever.') + '</p><div class="pieces">' +
      k.pieces.map(function (v) { return '<button type="button" class="piece" data-v="' + v + '" aria-label="Ajouter ' + v + ' ' + k.unite + '"><svg viewBox="0 0 60 60" aria-hidden="true"><g stroke="#3b2a20" stroke-width="3" stroke-linejoin="round">' + (g ? '<path d="M22 8H38V18H22Z" fill="#b8c4cc"/><path d="M10 18H50L56 54H4Z" fill="#8d99a3"/>' : '<path d="M8 8H52L46 54H14Z" fill="#fff"/><path d="M' + 10.5 + ' 24H49.500L46 54H14Z" fill="#8fd0ee"/>') + '</g></svg><b>' + v + ' ' + k.unite + '</b></button>'; }).join('') +
      '</div><div class="poses" aria-live="polite"></div><button type="button" id="valider" class="gros">C’est prêt !</button></div>';
    function total() { return mis.reduce(function (s, v) { return s + v; }, 0); }
    function pencher(a) { var f = z.querySelector('.fleau'); if (f) { f.style.transform = 'rotate(' + a + 'deg)'; tous('.plat', z).forEach(function (p) { p.style.transform = 'rotate(' + -a + 'deg)'; }); } }
    function montrerMis() {
      z.querySelector('.poses').innerHTML = mis.length ? mis.map(function (v, i) { return '<button type="button" class="pose" data-i="' + i + '" aria-label="Enlever ' + v + ' ' + k.unite + '">' + v + ' ' + k.unite + '</button>'; }).join('') : '<span>' + (g ? 'Le plateau est vide.' : 'Le verre est vide.') + '</span>';
      z.querySelector('#valider').disabled = !mis.length;
      tous('.piece', z).forEach(function (b) { b.disabled = fini || mis.length >= 8; });
      if (g) z.querySelector('.pile').innerHTML = mis.slice().sort(function (a, b) { return b - a; }).map(function (v, i) { var l = 16 + v / 25, r = i % 2; return '<path d="M' + (252 + r * 36 - l / 2) + ' ' + (121 - (i >> 1) * 17) + 'l3-15h' + (l - 6) + 'l3 15z" fill="#8d99a3" stroke-width="3"/>'; }).join('');
      else z.querySelector('.eau').style.transform = 'translateY(' + (196 - Math.min(106, total()) * 1.8) + 'px)';
    }
    pencher(g ? -9 : 0); montrerMis();
    z.onclick = function (e) {
      if (fini) return;
      var b = e.target.closest('button'); if (!b || b.disabled) return;
      if (b.classList.contains('piece')) { mis.push(+b.dataset.v); if (g) son.pose(); else note(320 + total() * 5, 0, 0.18, 'sine', 0.16, 640); pencher(g ? -9 : 0); montrerMis(); return; }
      if (b.classList.contains('pose')) { mis.splice(+b.dataset.i, 1); son.clic(); pencher(g ? -9 : 0); montrerMis(); return; }
      if (b.id !== 'valider') return;
      var s = total(), ecart = s - k.but;
      if (!ecart) { fini = true; pencher(0); montrerMis(); b.disabled = true; tous('.pose', z).forEach(function (x) { x.disabled = true; }); feteSur(z.querySelector('.mesure-vue'), 18); reussi(k.bravo); return; }
      rates++; son.oups(); chef('pense'); pencher(g ? (ecart > 0 ? 9 : -5) : 0);
      aider('Tu as mis ' + s + ' ' + k.unite + ' : ' + (ecart > 0 ? 'c’est trop. ' : 'ce n’est pas assez. ') + (rates < 3 ? k.aide : 'Il faut ' + k.but + ' ' + k.unite + ' : ' + (ecart > 0 ? 'enlève ' : 'ajoute ') + Math.abs(ecart) + ' ' + k.unite + '.'));
    };
  };

  /* ── une question, trois réponses (avec la recette à lire, ou une image) ── */
  function ficheRecette(r) {
    return '<article class="recette"><h3>' + r.titre + '</h3><p class="pour">Pour ' + r.pour + ' personnes</p><h4>Ingrédients</h4><ul>' + r.ingredients.map(function (x) { return '<li>' + x + '</li>'; }).join('') +
      '</ul><h4>Préparation</h4><ol>' + r.etapes.map(function (x) { return '<li>' + x + '</li>'; }).join('') + '</ol></article>';
  }
  TYPES.qcm = function (k, z) {
    var fini = false;
    consigne(k.q);
    z.classList.toggle('lecture', !!k.recette);
    z.innerHTML = '<div class="gauche">' + (k.recette ? ficheRecette(D.RECETTES[k.recette]) : '<div class="vignette">' + G.svg(k.img) + '</div>') + '</div>' +
      '<div class="reponses">' + k.choix.map(function (c, i) { return '<button type="button" class="reponse" data-i="' + i + '"><span>' + 'ABC'.charAt(i) + '</span>' + typo(c) + '</button>'; }).join('') + '</div>';
    z.onclick = function (e) {
      var b = e.target.closest('.reponse'); if (!b || b.disabled || fini) return;
      if (+b.dataset.i === k.bon) {
        fini = true; b.classList.add('oui'); tous('.reponse', z).forEach(function (x) { if (x !== b) x.disabled = true; }); feteSur(b, 16);
        reussi(k.bravo);
      } else { b.disabled = true; b.classList.add('pas'); son.oups(); chef('pense'); aider(k.aide); }
    };
  };

  /* ───────────── mission réussie : l'étoile et le paquet de cartes ───────────── */
  function missionFinie() {
    var m = mission(), dejaTout = toutFait(), age = etat.age;
    if (!faite(m)) { if (joueur()) JR.resultat(etat.fautes <= 2); mem.faits[age].push(m.id); noter(); }
    var adresse = '';
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === 4 ? '4' : '7', 'petits-chefs-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; }
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    var diplome = toutFait() && !dejaTout, suite = etat.mi + 1 < missions().length;
    $('#bravoMot').textContent = typo('Mission réussie !');
    $('#bravoSavais').textContent = typo(m.savais);
    var s = $('#suivante'); s.hidden = !diplome && !suite; s.innerHTML = (diplome ? 'Mon diplôme' : 'Mission suivante') + FLECHE;
    s.onclick = function () { son.clic(); if (diplome) fin(); else lancer(etat.mi + 1); };
    $('#bravo').hidden = false;
    son.fanfare();
    plusTard(function () { fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.62, 46); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.62, 46); }, 150);
    dire('Mission réussie ! ' + m.savais + (adresse ? ' Tu gagnes un paquet de cartes !' : ''));
    try { (s.hidden ? $('#versCarnet') : s).focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }
  function fin() {
    toutArreter(); montrer('fin');
    var L = missions();
    $('#finTexte').textContent = petit() ? 'Tu connais les fruits, les légumes, d’où ils viennent, et tu sais suivre une recette. Bravo, chef !'
      : etat.age === 9 ? 'Règle de trois, poids, litres, horaires, chimie et chaîne du froid : tu cuisines avec ta tête autant qu’avec tes mains !'
      : 'Tu sais lire une recette, mesurer, doubler, suivre les saisons et rester prudent. Le monde entier est dans ton assiette !';
    $('#finBadges').innerHTML = L.map(function (m, i) { return '<span style="--d:' + (i * 0.07) + 's">' + G.svg(m.icone) + '</span>'; }).join('');
    son.fanfare();
    plusTard(function () { fete.gerbe(window.innerWidth * 0.25, window.innerHeight * 0.6, 60); fete.gerbe(window.innerWidth * 0.75, window.innerHeight * 0.6, 60); }, 200);
    dire('Bravo ! Tu as réussi toutes les missions. Voici ton diplôme de petit chef du monde.');
  }

  /* ───────────── boutons et démarrage ───────────── */
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', mem.son ? 'false' : 'true'); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  function demarrer() {
    preparerAccueil(); majSon();
    tous('.age').forEach(function (b) { b.addEventListener('click', function () { etat.age = choisirPorte(+b.dataset.age); son.clic(); carnet(); }); });
    [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var a = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (a) { etat.age = a; son.clic(); carnet(); $('#etapes').scrollTop = 0; } }); });
    $('#etapes').addEventListener('click', clicCarnet);
    $('#changer').addEventListener('click', function () { son.clic(); accueil(); });
    $('#diplome').addEventListener('click', function () { son.clic(); fin(); });
    $('#maison').addEventListener('click', function () { son.clic(); if (etat.ecran === 'jeu' || etat.ecran === 'fin') carnet(); else accueil(); });
    $('#versCarnet').addEventListener('click', function () { son.clic(); carnet(); });
    $('#revoir').addEventListener('click', function () { son.clic(); carnet(); });
    $('#recommencer').addEventListener('click', function () { son.clic(); lancer(0); });   // on rejoue du début sans perdre les étoiles
    $('#redire').addEventListener('click', function () {
      var a = $('#aide'), txt = etat.ecran === 'carnet' ? $('#carnetMot').textContent : consigneDite + (a.hidden ? '' : ' ' + a.textContent);
      if (!mem.son) { mem.son = true; noter(); majSon(); }
      dire(txt);
    });
    $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else son.clic(); });
    window.addEventListener('resize', function () { if (etat.auRedimensionnement) etat.auRedimensionnement(); });
    window.addEventListener('pagehide', taire);
    // rien ne bouge quand l'onglet est caché, ni quand personne ne touche l'écran depuis 30 secondes
    var veille = 0;
    function eveil() { document.body.classList.remove('repos'); clearTimeout(veille); veille = setTimeout(function () { document.body.classList.add('repos'); }, 30000); }
    ['pointerdown', 'keydown'].forEach(function (t) { document.addEventListener(t, eveil, true); }); eveil();
    document.addEventListener('visibilitychange', function () { document.body.classList.toggle('cache', document.hidden); if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && etat.ecran === 'jeu' && $('#bravo').hidden) carnet(); });
    if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
    montrer('accueil');
  }
  // pour outils/jouer.js : l'état du jeu, en lecture seule
  window.Chefs = { etat: function () { var k = etat.ecran === 'jeu' ? etat.manches[etat.ki] : null; return { ecran: etat.ecran, age: etat.age, mi: etat.mi, ki: etat.ki, pas: etat.pas, n: etat.manches.length, k: k || null, suite: !$('#suite').hidden, bravo: !$('#bravo').hidden }; } };
  demarrer();
})();
