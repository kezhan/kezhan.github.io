// Les petits docteurs : le jeu. Les dessins sont dans dessins.js, les missions dans missions.js.
// Une mission est gagnée quand chaque manche a été réussie du premier coup : une manche réussie avec de l'aide
// revient à la fin de la mission. Une erreur n'enlève rien : elle fait parler le docteur Miel, qui explique.
(function () {
  'use strict';
  var D = window.Dessins, MI = window.Missions, M = MI.M, T = MI.typo;
  var $ = function (s) { return document.querySelector(s); };
  var CALME = !!(window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches);
  var CLE = 'sante-progres';

  /* ───────────── ce qu'on garde ───────────── */
  var mem = { son: true, age: '', 4: { faits: [] }, 7: { faits: [] }, 9: { faits: [] } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    // on ne garde de la sauvegarde que ce qu'on reconnaît : une sauvegarde abîmée ne casse rien
    if (lu && typeof lu === 'object') {
      mem.son = lu.son !== false && lu.son !== 0;
      mem.age = lu.age === '4' || lu.age === '7' || lu.age === '9' ? lu.age : '';
      ['4', '7', '9'].forEach(function (a) {
        var f = lu[a] && lu[a].faits, connus = M[a].map(function (m) { return m.id; });
        if (Array.isArray(f)) mem[a].faits = connus.filter(function (id) { return f.indexOf(id) >= 0; });
      });
    }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  var etat = { ecran: 'accueil', age: '', mi: -1, file: [], i: -1, propre: true, finie: false, statut: {}, dit: '' };

  /* ───────────── les sons (WebAudio) ───────────── */
  var ac = null;
  function audio() {
    if (!mem.son) return null;
    try { if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; ac = new A(); } if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  var DTMF = { 1: [697, 1209], 2: [697, 1336], 3: [697, 1477], 4: [770, 1209], 5: [770, 1336], 6: [770, 1477], 7: [852, 1209], 8: [852, 1336], 9: [852, 1477], 0: [941, 1336] };
  var dernierFrot = 0;
  var son = {
    clic: function () { note(520, 0, 0.09, 'triangle', 0.1); },
    pose: function () { note(660, 0, 0.1, 'triangle', 0.13); note(880, 0.07, 0.14, 'triangle', 0.11); },
    bon: function () { note(523, 0, 0.14); note(659, 0.11, 0.14); note(784, 0.22, 0.26); },
    aide: function () { note(392, 0, 0.18, 'sine', 0.11); note(330, 0.16, 0.26, 'sine', 0.11); },
    bulle: function () { note(900 + Math.random() * 500, 0, 0.12, 'sine', 0.09); },
    frotte: function () { var t = Date.now(); if (t - dernierFrot < 90) return; dernierFrot = t; note(260 + Math.random() * 120, 0, 0.06, 'triangle', 0.04); },
    touche: function (c) { var f = DTMF[c]; if (f) { note(f[0], 0, 0.16, 'sine', 0.08); note(f[1], 0, 0.16, 'sine', 0.08); } },
    sonnerie: function () { note(440, 0, 0.35, 'sine', 0.1); note(480, 0, 0.35, 'sine', 0.1); note(440, 0.5, 0.35, 'sine', 0.1); note(480, 0.5, 0.35, 'sine', 0.1); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047].forEach(function (f, k) { note(f, k * 0.13, 0.26, 'triangle', 0.14); }); }
  };

  /* ───────────── la voix (pour les 4 ans, et sur demande) ───────────── */
  var voix = null, nbVoix = 0;
  function choisirVoix() {
    try { var toutes = speechSynthesis.getVoices(), v = toutes.filter(function (x) { return /^fr/i.test(x.lang); }); nbVoix = toutes.length; voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; nbVoix = 0; }
  }
  // le jeu peut-il parler ? Sinon (son coupé, pas de synthèse vocale, aucune voix installée), à 4 ans, la consigne
  // complète s'écrit dans la bulle pour qu'un grand puisse la lire.
  function peutParler() { return !!(mem.son && window.speechSynthesis && nbVoix > 0); }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(texte) {
    etat.dit = texte || '';
    if (!mem.son || !window.speechSynthesis || !texte) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(texte.replace(/[«»]/g, ''));
      u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.92; u.pitch = 1.1;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : le texte reste à l'écran */ }
  }
  function direSi4(texte) { if (etat.age === '4') dire(texte); else etat.dit = texte; }

  /* ───────────── le repos : rien ne tourne quand personne ne joue ou que l'onglet est caché ───────────── */
  var minuteRepos = 0, dernierReveil = 0;
  function reveil(e) {
    var t = Date.now();
    if (e && e.type === 'pointermove' && t - dernierReveil < 1000) return;   // pas à chaque mouvement du doigt
    dernierReveil = t;
    document.body.classList.remove('repos');
    clearTimeout(minuteRepos);
    minuteRepos = setTimeout(function () { document.body.classList.add('repos'); }, 9000);
  }
  ['pointerdown', 'pointermove', 'keydown'].forEach(function (n) { window.addEventListener(n, reveil, { passive: true }); });
  document.addEventListener('visibilitychange', function () {
    if (document.hidden) { document.body.classList.add('repos'); clearTimeout(minuteRepos); taire(); fete.stop(); } else reveil();
  });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', taire);

  /* ───────────── les confettis : le canvas ne s'anime que tant qu'il reste des confettis ───────────── */
  var fete = (function () {
    var c = $('#fete'), x = c.getContext('2d'), ps = [], raf = 0, avant = 0;
    function taille() { if (c.width !== window.innerWidth || c.height !== window.innerHeight) { c.width = window.innerWidth; c.height = window.innerHeight; } }
    function pas(t) {
      var dt = Math.min(40, t - avant) / 16; avant = t;
      x.setTransform(1, 0, 0, 1, 0, 0); x.globalAlpha = 1;
      x.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.y < c.height + 30 && p.vie > 0; });
      for (var k = 0; k < ps.length; k++) {
        var p = ps[k], co, si;
        p.vy += 0.25 * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.r += p.vr * dt; p.vie -= dt;
        co = Math.cos(p.r); si = Math.sin(p.r);
        x.setTransform(co, si, -si, co, p.x, p.y); x.fillStyle = p.c; x.globalAlpha = p.vie < 20 ? p.vie / 20 : 1;
        x.fillRect(-p.t / 2, -p.t / 3, p.t, p.t * 0.66);
      }
      x.setTransform(1, 0, 0, 1, 0, 0); x.globalAlpha = 1;
      if (ps.length) raf = requestAnimationFrame(pas); else { raf = 0; x.clearRect(0, 0, c.width, c.height); c.hidden = true; }
    }
    return {
      gerbe: function (px, py, n) {
        if (CALME || document.hidden) return;
        taille();
        var cs = ['#37b89a', '#ff7a66', '#ffc94a', '#6cc3f0', '#b9a8f0', '#ffffff'];
        for (var k = 0; k < n; k++) { var a = -Math.PI / 2 + (Math.random() - 0.5) * 2.2, v = 5 + Math.random() * 9; ps.push({ x: px, y: py, vx: Math.cos(a) * v, vy: Math.sin(a) * v, r: Math.random() * 6, vr: (Math.random() - 0.5) * 0.4, t: 8 + Math.random() * 9, c: cs[k % cs.length], vie: 110 + Math.random() * 50 }); }
        c.hidden = false;
        if (!raf) { avant = performance.now(); raf = requestAnimationFrame(pas); }
      },
      stop: function () { ps = []; if (raf) cancelAnimationFrame(raf); raf = 0; x.clearRect(0, 0, c.width, c.height); c.hidden = true; }
    };
  })();

  /* ───────────── petits outils ───────────── */
  function melange(l) { var a = l.slice(); for (var k = a.length - 1; k > 0; k--) { var j = Math.floor(Math.random() * (k + 1)), t = a[k]; a[k] = a[j]; a[j] = t; } return a; }
  function echappe(s) { return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries = minuteries.filter(function (m) { return m !== id; }); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); fete.stop(); }
  // Un double toucher ne doit rien déclencher de plus : après un changement d'écran ou de manche, les touchers sont
  // ignorés un court instant (attend). Après une erreur, les réponses se figent le temps d'écouter l'explication (ecoute).
  var finAttend = 0, finEcoute = 0;
  function attendre(ms) { document.body.classList.add('attend'); clearTimeout(finAttend); finAttend = setTimeout(function () { document.body.classList.remove('attend'); }, ms); }
  function ecouter(ms) { document.body.classList.add('ecoute'); clearTimeout(finEcoute); finEcoute = setTimeout(function () { document.body.classList.remove('ecoute'); }, ms); }
  document.addEventListener('click', function (e) {
    var b = document.body.classList;
    if (!e.target.closest) return;
    if ((b.contains('attend') && e.target.closest('main, #bravo')) || (b.contains('ecoute') && e.target.closest('#scene'))) { e.stopPropagation(); e.preventDefault(); }
  }, true);
  function humeur(nom) {
    var o = $('#ours'), avait = o.classList.contains('joie') || o.classList.contains('pense');
    o.classList.remove('joie', 'pense'); if (nom) { if (avait) void o.offsetWidth; o.classList.add(nom); }
  }
  // Le docteur cligne des yeux de temps en temps. Une animation CSS sans fin ferait redessiner l'ourson soixante fois par
  // seconde pour rien : une minuterie lance un clin d'œil bref, seulement quand quelqu'un joue.
  if (!CALME) setInterval(function () {
    if (document.hidden || document.body.classList.contains('repos')) return;
    document.querySelectorAll('.ours .yeux').forEach(function (y) { if (!y.getClientRects().length) return; y.classList.add('clin'); setTimeout(function () { y.classList.remove('clin'); }, 260); });
  }, 4300);

  /* ───────────── les écrans ───────────── */
  // le bouton « retour » de la tablette, en pleine mission, ramène à la carte des missions au lieu de quitter le jeu
  var pas = false;
  addEventListener('popstate', function () { if (!pas) return; pas = false; if (etat.ecran === 'jeu') carte(); });
  function montrer(nom) {
    try {
      if (nom === 'jeu' && !pas) { history.pushState({ sante: 'jeu' }, ''); pas = true; }
      else if (nom !== 'jeu' && pas) { pas = false; history.back(); }
    } catch (e) { pas = false; }
    etat.ecran = nom; document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu'].forEach(function (n) { $('#' + n).hidden = n !== nom; });
    $('#bravo').hidden = true; document.body.classList.remove('fin');
    $('#maison').hidden = nom !== 'jeu';
    $('#progres').hidden = nom !== 'jeu';
    $('#redire').hidden = nom !== 'jeu' && !(nom === 'carte' && etat.age === '4') || !window.speechSynthesis;
    document.body.classList.remove('ecoute'); attendre(350);
    reveil();
  }
  function majSon() { $('#son').setAttribute('aria-pressed', String(!mem.son)); $('#son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }

  function accueil() {
    toutArreter(); montrer('accueil');
    document.body.removeAttribute('data-age'); document.body.removeAttribute('data-serie');
  }
  function choisirAge(age) {
    etat.age = age; mem.age = age; noter();
    document.body.dataset.age = age === '4' ? '4' : '7'; document.body.dataset.serie = age;
    carte();
  }

  /* ───────────── la carte des missions ───────────── */
  /* trois séries, et le niveau qui suit l'enfant (joueurs.js) */
  var SERIES = ['4', '7', '9'], JR = window.Joueurs, avances = {}, loin = 0;
  var NIVEAUX = { '4': [3, 3.4, 3.8, 4.2, 4.6, 5, 5.4, 5.7], '7': [6, 6.4, 6.8, 7.2, 7.6, 8, 8.4, 8.7], '9': [8.8, 9.4, 10, 10.6, 11.2, 11.8, 12.5, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return mem[a].faits.length >= M[a].length; }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && mem['9'].faits.length > 0) ? '9' : p; }
  function dAvance(a) {   // les missions ouvertes d'avance à un enfant qui les sait sans doute
    if (!joueur()) return 0; var porte = a === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) avances[porte] = JR.avance(porte === '4' ? NIVEAUX['4'] : NIVEAUX['7'].concat(NIVEAUX['9']));
    return Math.max(0, Math.min(7, (avances[porte] || 0) - (a === '9' ? 8 : 0)));
  }
  function majSeries() {
    var i = SERIES.indexOf(etat.age); loin = dAvance(etat.age); $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || mem['9'].faits.length > 0 || cran() >= 8.8);
  }
  function ouverte(k) { var f = mem[etat.age].faits, l = M[etat.age]; return k <= loin || f.indexOf(l[k].id) >= 0 || f.indexOf(l[k - 1].id) >= 0; }
  function carte() {
    toutArreter(); montrer('carte'); majSeries();
    var l = M[etat.age], f = mem[etat.age].faits, n = l.filter(function (m) { return f.indexOf(m.id) >= 0; }).length, premier = -1;
    $('#missions').innerHTML = l.map(function (m, k) {
      var fait = f.indexOf(m.id) >= 0, ok = ouverte(k);
      if (ok && !fait && premier < 0) premier = k;
      return '<li><button type="button" class="mission' + (fait ? ' fait' : '') + (ok ? '' : ' fermee') + '" data-k="' + k + '"' + (ok ? '' : ' disabled') + ' style="--t:' + m.teinte + '" aria-label="Mission ' + (k + 1) + ', ' + echappe(m.titre) + (fait ? ', réussie' : ok ? '' : ', pas encore ouverte') + '">' +
        '<span class="num">' + (k + 1) + '</span><span class="med">' + D.ico(m.ico) + '</span><b>' + echappe(m.titre) + '</b>' +
        '<span class="etat">' + (fait ? D.ico('etoile') : ok ? '' : D.ico('cadenas')) + '</span></button></li>';
    }).join('');
    if (premier >= 0) $('#missions').children[premier].firstChild.classList.add('ici');
    var tout = n === l.length;
    $('#carteTitre').textContent = T(tout ? 'Diplôme de petit docteur !' : 'Choisis ta mission');
    $('#carteTexte').textContent = tout ? 'Tu as réussi les ' + l.length + ' missions. Tu peux les rejouer quand tu veux.' : n + ' mission' + (n > 1 ? 's' : '') + ' réussie' + (n > 1 ? 's' : '') + ' sur ' + l.length + '.';
    direSi4(tout ? 'Bravo, tu as ton diplôme de petit docteur ! Tu peux rejouer les missions.' : etat.age === '4' ? 'Touche la mission entourée de jaune.' : 'Choisis ta mission.');
  }

  /* ───────────── une mission ───────────── */
  function lancer(k) {
    toutArreter();
    etat.mi = k; etat.statut = {}; etat.fautes = 0;
    var m = M[etat.age][k];
    m.manches.forEach(function (x) { if (x.var) { var v = x.var[Math.floor(Math.random() * x.var.length)]; Object.keys(v).forEach(function (q) { x[q] = v[q]; }); } });   // une version tirée au sort
    etat.file = m.manches.map(function (_, i) { return i; });
    montrer('jeu');
    $('#ours').innerHTML = D.ours();
    prochaine();
  }
  function majProgres() {
    var m = M[etat.age][etat.mi];
    $('#progres').innerHTML = m.manches.map(function (_, i) {
      var s = etat.statut[i], c = (s === 'ok' ? 'fait' : s === 'revoir' ? 'revoir' : '') + (i === etat.i && !etat.finie ? ' ici' : '');
      return '<li class="' + c + '" aria-label="Étape ' + (i + 1) + (s === 'ok' ? ' réussie' : s === 'revoir' ? ' à refaire' : '') + '">' + (s === 'ok' ? D.ico('etoile') : '<span>' + (i + 1) + '</span>') + '</li>';
    }).join('');
  }
  function prochaine() {
    taire();
    if (!etat.file.length) { finMission(); return; }
    var m = M[etat.age][etat.mi];
    etat.i = etat.file.shift(); etat.propre = true; etat.finie = false;
    document.body.classList.remove('ecoute'); attendre(300);
    var manche = m.manches[etat.i];
    var consigne = etat.age === '4' && manche.dire && !peutParler() ? manche.dire : manche.txt;
    $('#consigne').textContent = consigne; $('#consigne').hidden = false;
    $('#texte').classList.toggle('long', consigne.length > 70);
    $('#aide').hidden = true; $('#savoir').hidden = true; $('#continuer').hidden = true;
    $('#bulle').className = '';
    humeur('');
    majProgres();
    var sc = $('#scene'); sc.innerHTML = ''; sc.className = 't-' + manche.t; sc.scrollTop = 0;
    var parle = JEUX[manche.t](manche, sc) || '';
    direSi4((manche.dire || manche.txt) + (parle ? ' ' + parle : ''));
  }
  // une erreur : le docteur explique, et la manche reviendra à la fin de la mission
  function erreur(texte) {
    if (etat.propre) etat.fautes++;
    etat.propre = false;
    texte = T(texte);
    var a = $('#aide'); a.textContent = texte; a.hidden = false;
    $('#bulle').className = 'astuce'; void a.offsetWidth; a.classList.add('neuf');
    humeur('pense'); son.aide();
    ecouter(etat.age === '4' ? 1100 : 700);
    direSi4(texte);
    majProgres();
  }
  function gagne() {
    if (etat.finie) return;
    etat.finie = true;
    document.body.classList.remove('ecoute'); attendre(450);
    var manche = M[etat.age][etat.mi].manches[etat.i], propre = etat.propre, texte;
    etat.statut[etat.i] = propre ? 'ok' : 'revoir';
    if (!propre) etat.file.push(etat.i);
    majProgres();
    if (propre) {
      texte = manche.savoir; son.bon(); humeur('joie');
      var r = $('#scene').getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height * 0.55, 26);
    } else {
      var note = T(etat.age === '4' ? 'Tu as trouvé ! On le refera une fois pour gagner l’étoile.' : 'Tu as trouvé, avec un peu d’aide. Cette étape reviendra à la fin pour gagner son étoile.');
      texte = note + ' ' + manche.savoir;
      son.pose();
    }
    $('#consigne').hidden = true; $('#aide').hidden = true;
    texte = T(texte);
    var s = $('#savoir'); s.textContent = ''; s.hidden = false;
    if (note) { var n = document.createElement('span'); n.className = 'note'; n.textContent = note + ' '; s.appendChild(n); }
    s.appendChild(document.createTextNode(T(manche.savoir)));
    $('#bulle').className = propre ? 'bravo' : 'presque';
    var b = $('#continuer'); b.hidden = false;
    direSi4(texte + ' Touche le gros bouton pour continuer.');
    plusTard(function () { try { b.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 350);
  }
  function finMission() {
    var age = etat.age, l = M[age], m = l[etat.mi], f = mem[age].faits;
    if (f.indexOf(m.id) < 0) { if (joueur()) JR.resultat(etat.fautes <= 1); f.push(m.id); }
    noter();
    var adresse = '';
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === '4' ? '4' : '7', 'sante-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; }
    var tout = l.every(function (x) { return f.indexOf(x.id) >= 0; }), suite = etat.mi + 1 < l.length;
    $('#medaille').innerHTML = D.ico(m.ico) + '<span>' + D.ico('etoile') + '</span>';
    $('#medaille').style.setProperty('--t', m.teinte);
    $('#bravoSur').textContent = T(tout ? 'Diplôme de petit docteur !' : 'Mission réussie !');
    $('#bravoTitre').textContent = m.titre;
    $('#bravoTexte').textContent = m.retenir;
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    $('#suivante').hidden = !suite;
    $('#bravo').hidden = false; document.body.classList.add('fin'); attendre(600);
    son.fanfare();
    fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.55, 60); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.55, 60);
    direSi4('Bravo, mission réussie ! ' + m.retenir + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + (suite ? ' Touche le gros bouton pour continuer.' : ''));
    plusTard(function () { try { (suite ? $('#suivante') : $('#versCarte')).focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 350);
  }

  /* ═════════════ les six jeux. Chacun dessine dans la scène et appelle erreur() ou gagne(). ═════════════ */
  var JEUX = {};

  function vignette(o) { return o.gros ? '<span class="grosMot">' + echappe(o.gros) + '</span>' : D.image(o.img); }

  /* ── remettre dans l'ordre ── */
  JEUX.ordre = function (m, sc) {
    var n = m.cartes.length, ordre, prochain = 0, fautes = 0;
    do { ordre = melange(m.cartes.map(function (_, k) { return k; })); } while (ordre.every(function (k, j) { return k === j; }));
    sc.innerHTML = '<div class="ordre n' + n + '">' + ordre.map(function (k) {
      var c = m.cartes[k];
      return '<button type="button" class="carte" data-k="' + k + '"><span class="rang" aria-hidden="true"></span><span class="img">' + D.image(c.img) + '</span><span class="mot">' + echappe(c.mot) + '</span></button>';
    }).join('') + '</div>';
    var boite = sc.firstChild;
    boite.addEventListener('click', function (e) {
      var b = e.target.closest('.carte'); if (!b || b.disabled || etat.finie) return;
      var k = +b.dataset.k;
      boite.querySelectorAll('.ici, .non').forEach(function (x) { x.classList.remove('ici', 'non'); });
      if (k === prochain) {
        b.classList.add('pose'); b.disabled = true; b.querySelector('.rang').textContent = prochain + 1; b.style.setProperty('--o', prochain);
        son.pose(); prochain++;
        if (etat.age === '4' && prochain < n) dire(m.cartes[k].mot);
        if (prochain === n) { boite.classList.add('range'); plusTard(gagne, CALME ? 50 : 450); }
        return;
      }
      fautes++; void b.offsetWidth; b.classList.add('non');
      var montre = etat.age === '4' || fautes > 1 || !m.aide, attendu = m.cartes[prochain].mot;
      erreur(montre ? (prochain === 0 ? 'On commence par : « ' : 'Pas encore. Juste avant, il y a : « ') + attendu + ' ».' : m.aide);
      if (montre) boite.querySelector('.carte[data-k="' + prochain + '"]').classList.add('ici');
    });
    return '';
  };

  /* ── ranger dans le bon bac ── */
  JEUX.tri = function (m, sc) {
    var fixes = m.items.filter(function (x) { return (m.toujours || []).indexOf(x.img) >= 0; });
    var autres = melange(m.items.filter(function (x) { return fixes.indexOf(x) < 0; }));
    // on garde au moins une carte par bac quand c'est possible
    var liste = fixes.slice();
    m.bacs.forEach(function (b) { if (liste.length < m.n && !liste.some(function (x) { return x.bac === b.id; })) { var j = autres.findIndex(function (x) { return x.bac === b.id; }); if (j >= 0) liste.push(autres.splice(j, 1)[0]); } });
    liste = melange(liste.concat(autres.slice(0, Math.max(0, m.n - liste.length))));
    var pos = 0;
    sc.innerHTML = '<div class="tri b' + m.bacs.length + '"><div class="pile"><div class="fiche"></div><p class="reste" aria-hidden="true"></p></div><div class="bacs">' +
      m.bacs.map(function (b) { return '<button type="button" class="bac" data-id="' + b.id + '"><span class="img">' + vignette(b) + '</span><b>' + echappe(b.mot) + '</b><span class="dedans" aria-hidden="true"></span></button>'; }).join('') + '</div></div>';
    var boite = sc.firstChild, fiche = boite.querySelector('.fiche');
    function poser(parle) {
      var it = liste[pos];
      fiche.innerHTML = '<span class="img">' + D.image(it.img) + '</span><span class="mot">' + echappe(it.mot) + '</span>';
      fiche.classList.remove('entre'); void fiche.offsetWidth; fiche.classList.add('entre');
      boite.querySelector('.reste').innerHTML = liste.map(function (_, k) { return '<i class="' + (k < pos ? 'f' : k === pos ? 'c' : '') + '"></i>'; }).join('');
      boite.querySelectorAll('.bac').forEach(function (b) { b.classList.remove('ici', 'non'); b.disabled = false; });
      if (parle && etat.age === '4') dire(it.mot);
    }
    boite.querySelector('.bacs').addEventListener('click', function (e) {
      var b = e.target.closest('.bac'); if (!b || b.disabled || etat.finie) return;
      var it = liste[pos];
      if (b.dataset.id === it.bac) {
        son.pose();
        b.querySelector('.dedans').insertAdjacentHTML('beforeend', typeof it.img === 'string' ? D.ico(it.img) : D.ico(it.img[0]));
        b.classList.remove('ici'); void b.offsetWidth; b.classList.add('recu');
        plusTard(function () { b.classList.remove('recu'); }, 500);
        pos++;
        if (pos === liste.length) { fiche.innerHTML = ''; fiche.classList.add('vide'); boite.querySelector('.reste').innerHTML = ''; gagne(); return; }
        if ($('#bulle').className === 'astuce') { $('#aide').hidden = true; $('#bulle').className = ''; humeur(''); }
        poser(true);
        ecouter(380);   // le temps de voir la carte suivante : un double toucher ne la range pas à l'aveugle
        return;
      }
      void b.offsetWidth; b.classList.add('non'); b.disabled = true;
      erreur(it.aide);
      boite.querySelector('.bac[data-id="' + it.bac + '"]').classList.add('ici');
    });
    poser(false);
    return liste[0].mot;
  };

  /* ── une situation, une seule bonne réponse ── */
  JEUX.choix = function (m, sc) {
    // la bonne réponse et deux mauvaises tirées au sort : jamais moins de trois réponses, et pas toujours les mêmes
    var opts = melange(m.options.filter(function (o) { return o.ok; }).concat(melange(m.options.filter(function (o) { return !o.ok; })).slice(0, 2)));
    sc.innerHTML = '<div class="choisir n' + opts.length + '">' + (m.img ? '<div class="situation">' + D.image(m.img) + '</div>' : '') + '<div class="options">' +
      opts.map(function (o, k) { return '<button type="button" class="carte option" data-k="' + k + '"><span class="img">' + vignette(o) + '</span><span class="mot">' + echappe(o.mot) + '</span></button>'; }).join('') + '</div></div>';
    var boite = sc.firstChild;
    boite.addEventListener('click', function (e) {
      var b = e.target.closest('.option'); if (!b || b.disabled || etat.finie) return;
      var o = opts[+b.dataset.k];
      if (o.ok) {
        b.classList.add('oui');
        boite.querySelectorAll('.option').forEach(function (x) { x.disabled = true; });
        gagne(); return;
      }
      void b.offsetWidth; b.classList.add('non'); b.disabled = true;
      erreur(o.aide);
    });
    return opts.map(function (o) { return o.mot + ' ?'; }).join(' ');
  };

  /* ── frotter : les mains, les dents, la crème solaire ── */
  JEUX.frotte = function (m, sc) {
    var S = D.SCENES[m.modele], besoin = etat.age === '4' ? 120 : 170;
    sc.innerHTML = '<div class="frotte"><div class="toile"><div class="cadre">' + D.scene(m.modele) + '<span class="outil">' + D.ico(S.outil) + '</span>' + (m.mots ? '<p class="zone" role="status"></p>' : '') +
      '</div></div><div class="jauge" aria-hidden="true"><span class="rail"><i></i></span>' + D.ico('etoile') + '</div></div>';
    var boite = sc.firstChild, svg = boite.querySelector('svg.grande'), outil = boite.querySelector('.outil'), mousse = svg.querySelector('.mousse'), cadre = boite.querySelector('.cadre');
    var taches = S.taches.map(function (t, i) { return { t: t, vie: besoin, el: svg.querySelector('.tache[data-i="' + i + '"]') }; });
    var faits = 0, avant = null, depuisBulle = 0, doigt = null;
    // la place de l'image à l'écran est lue une fois par geste (et non à chaque mouvement du doigt, ce qui obligeait
    // le navigateur à refaire sa mise en page soixante fois par seconde)
    var geo = null, jauge = boite.querySelector('.jauge i');
    function mesurer() {
      var r = svg.getBoundingClientRect(); if (!r.width || !r.height) { geo = null; return; }
      var k = Math.max(600 / r.width, 420 / r.height);   // l'image garde ses proportions, centrée dans sa boîte
      geo = { l: r.left, t: r.top, k: k, dx: (r.width - 600 / k) / 2, dy: (r.height - 420 / k) / 2 };
    }
    function oublier() { geo = null; }
    if (JEUX.oublier) window.removeEventListener('resize', JEUX.oublier);   // l'écoute du lavage précédent, sinon elle garde tout l'ancien dessin en mémoire
    JEUX.oublier = oublier; window.addEventListener('resize', oublier);
    function frotter(e) {
      if (etat.finie || (doigt !== null && e.pointerId !== doigt)) return;   // un seul doigt frotte : le second ne compte pas
      if (!svg.isConnected) { window.removeEventListener('resize', oublier); return; }
      if (!geo) mesurer(); if (!geo) return;
      var p = { x: (e.clientX - geo.l - geo.dx) * geo.k, y: (e.clientY - geo.t - geo.dy) * geo.k };
      outil.style.transform = 'translate(' + (e.clientX - geo.l) + 'px,' + (e.clientY - geo.t) + 'px)'; if (!outil.classList.contains('la')) outil.classList.add('la');
      if (!avant) { avant = p; return; }
      var d = Math.min(45, Math.hypot(p.x - avant.x, p.y - avant.y)); avant = p;
      if (d < 1) return;
      var touche = false;
      taches.forEach(function (o) {
        if (o.vie <= 0 || Math.hypot(p.x - o.t.x, p.y - o.t.y) > o.t.r + 30) return;
        touche = true; o.vie -= d;
        var v = Math.max(0, Math.ceil(5 * o.vie / besoin) / 5);   // l'effacement avance par crans : moins de styles à recalculer
        if (v !== o.v) { o.v = v; o.el.style.setProperty('--v', v); }
        if (o.vie <= 0) {
          o.el.classList.add('fait'); faits++; son.bulle();
          jauge.style.transform = 'scaleX(' + (faits / taches.length) + ')';
          if (m.mots) { var z = boite.querySelector('.zone'); z.textContent = o.t.mot; z.classList.remove('neuf'); void z.offsetWidth; z.classList.add('neuf'); }
          if (faits === taches.length) { outil.classList.remove('la'); plusTard(gagne, CALME ? 50 : 500); }
        }
      });
      if (touche) son.frotte();
      depuisBulle += d;
      if (!CALME && depuisBulle > 40) {
        depuisBulle = 0;
        var c = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
        c.setAttribute('cx', (p.x + (Math.random() - 0.5) * 30).toFixed(1)); c.setAttribute('cy', (p.y + (Math.random() - 0.5) * 30).toFixed(1)); c.setAttribute('r', (6 + Math.random() * 9).toFixed(1));
        mousse.appendChild(c);
        if (mousse.childNodes.length > 10) mousse.removeChild(mousse.firstChild);
      }
    }
    mousse.addEventListener('animationend', function (e) { if (e.target.parentNode === mousse) mousse.removeChild(e.target); });
    svg.addEventListener('pointerdown', function (e) { if (doigt !== null && e.pointerId !== doigt) return; doigt = e.pointerId; avant = null; mesurer(); try { svg.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } frotter(e); });
    svg.addEventListener('pointermove', frotter);
    svg.addEventListener('pointerleave', function (e) { if (e.pointerId !== doigt && doigt !== null) return; avant = null; outil.classList.remove('la'); });
    function leve(e) { if (e.pointerId !== doigt) return; doigt = null; avant = null; if (e.pointerType !== 'mouse') outil.classList.remove('la'); }
    svg.addEventListener('pointerup', leve); svg.addEventListener('pointercancel', leve);
    return '';
  };

  /* ── composer une assiette ── */
  JEUX.assiette = function (m, sc) {
    var C = MI.CASES, A = MI.ALIMENTS, rempli = {}, active = m.cases[0];
    var courts = { moitie: 'la moitié', quartF: 'un quart', quartV: 'un quart', boisson: 'à boire', dessert: 'pour finir' };
    var noms = { moitie: 'légumes', quartF: 'féculents', quartV: 'viande, poisson, œuf', boisson: 'à boire', dessert: 'pour finir' };
    sc.innerHTML = '<div class="repas' + (m.cases.length > 3 ? ' complet' : '') + ' p' + m.plateau.length + '"><div class="table"><div class="platBoite">' + D.assiette() +
      m.cases.filter(function (c) { return c !== 'boisson' && c !== 'dessert'; }).map(caseHtml).join('') + '</div>' +
      (m.cases.length > 3 ? '<div class="cotes">' + ['boisson', 'dessert'].filter(function (c) { return m.cases.indexOf(c) >= 0; }).map(caseHtml).join('') + '</div>' : '') + '</div>' +
      '<div class="service"><div class="plateau">' + m.plateau.map(function (id) { return '<button type="button" class="aliment" data-id="' + id + '">' + D.ico(id) + '<span>' + echappe(A[id].mot) + '</span></button>'; }).join('') + '</div>' +
      '<button type="button" class="gros pret" disabled>C’est prêt\u00a0!</button></div></div>';
    function caseHtml(c) { return '<button type="button" class="case c-' + c + '" data-c="' + c + '" aria-label="' + echappe(C[c].mot) + '"><span class="dans"></span><em>' + (m.etiquettes ? noms[c] : courts[c]) + '</em></button>'; }
    var boite = sc.firstChild, pret = boite.querySelector('.pret');
    function maj() {
      m.cases.forEach(function (c) {
        var b = boite.querySelector('.case[data-c="' + c + '"]');
        b.querySelector('.dans').innerHTML = rempli[c] ? D.ico(rempli[c]) : '';
        b.classList.toggle('pleine', !!rempli[c]); b.classList.toggle('active', c === active);
      });
      var pris = m.cases.map(function (c) { return rempli[c]; });
      boite.querySelectorAll('.aliment').forEach(function (b) { var p = pris.indexOf(b.dataset.id) >= 0; b.classList.toggle('pris', p); b.disabled = p; });
      pret.disabled = !m.cases.every(function (c) { return rempli[c]; });
      pret.classList.toggle('ici', !pret.disabled);
    }
    function libre() { return m.cases.filter(function (c) { return !rempli[c]; })[0] || ''; }
    boite.addEventListener('click', function (e) {
      if (etat.finie) return;
      var al = e.target.closest('.aliment'), ca = e.target.closest('.case');
      if (al && !al.disabled) {
        if (!active) active = libre();
        if (!active) return;
        rempli[active] = al.dataset.id; son.pose(); active = libre(); maj(); return;
      }
      if (ca) {
        var c = ca.dataset.c;
        if (rempli[c]) { delete rempli[c]; son.clic(); }
        active = c; maj(); return;
      }
      if (e.target.closest('.pret') && !pret.disabled) {
        // sans étiquettes, les deux quarts peuvent être échangés
        if (!m.etiquettes && rempli.quartF && rempli.quartV && A[rempli.quartF].fam === 'vpo' && A[rempli.quartV].fam === 'feculent') { var t = rempli.quartF; rempli.quartF = rempli.quartV; rempli.quartV = t; }
        var faux = m.cases.filter(function (c) { return C[c].veut.indexOf(A[rempli[c]].fam) < 0; });
        if (!faux.length) { boite.classList.add('servi'); maj(); boite.querySelectorAll('button').forEach(function (b) { b.disabled = true; }); gagne(); return; }
        var c0 = faux[0], a0 = A[rempli[c0]];
        erreur(C[c0].aide + ' Tu y as mis « ' + a0.mot + ' » : c’est ' + MI.NOMS_FAM[a0.fam] + '.' + (faux.length > 1 ? ' Regarde aussi les autres cases vidées.' : ''));
        faux.forEach(function (c) { delete rempli[c]; var b = boite.querySelector('.case[data-c="' + c + '"]'); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); });
        active = libre(); maj();
      }
    });
    maj();
    return '';
  };

  /* ── composer un numéro d'urgence ── */
  JEUX.appel = function (m, sc) {
    var tape = '', derniere = '', quand = 0, URG = { 15: 'le SAMU', 18: 'les pompiers', 112: 'le numéro d’urgence européen' };
    sc.innerHTML = '<div class="appel"><div class="qui">' + D.image(m.img) + '</div><div class="tel"><div class="ecranTel"><span class="chiffres" role="status"></span></div><div class="touches">' +
      [1, 2, 3, 4, 5, 6, 7, 8, 9].map(touche).join('') +
      '<button type="button" class="touche efface" data-c="x" aria-label="Effacer"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5h11v14H9l-6-7z" fill="none"/><path d="M12 9l5 6M17 9l-5 6" fill="none"/></svg></button>' + touche(0) +
      '<button type="button" class="touche appeler" data-c="ok" aria-label="Appeler"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 3c-2 0-3 1-3 3 0 8 7 15 15 15 2 0 3-1 3-3l-5-3-2 2c-3-1-5-3-6-6l2-2z"/></svg></button></div></div></div>';
    function touche(c) { return '<button type="button" class="touche" data-c="' + c + '">' + c + '</button>'; }
    var boite = sc.firstChild, ecran = boite.querySelector('.chiffres');
    function maj() {
      var s = '';
      if (m.guide) for (var k = 0; k < m.numero.length; k++) s += '<b class="' + (k < tape.length ? 'mis' : 'modele') + '">' + m.numero[k] + '</b>';
      else s = tape ? tape.split('').map(function (c) { return '<b class="mis">' + c + '</b>'; }).join('') : '<i>Compose le numéro</i>';
      ecran.innerHTML = s;
      boite.querySelectorAll('.touche').forEach(function (b) { b.classList.remove('ici'); });
      boite.querySelector('.appeler').classList.toggle('ici', tape === m.numero);
    }
    boite.querySelector('.touches').addEventListener('click', function (e) {
      var b = e.target.closest('.touche'); if (!b || etat.finie) return;
      var c = b.dataset.c;
      if (c === 'x') { tape = tape.slice(0, -1); son.clic(); maj(); return; }
      if (c === 'ok') {
        if (tape === m.numero) {
          son.sonnerie(); boite.classList.add('sonne');
          ecran.innerHTML = '<b class="mis">' + tape + '</b><i>Allô, les secours\u00a0?</i>';
          boite.querySelectorAll('.touche').forEach(function (x) { x.disabled = true; x.classList.remove('ici'); });
          plusTard(gagne, CALME ? 50 : 900); return;
        }
        if (m.guide) { erreur('Il manque des chiffres. Regarde le modèle en haut du téléphone.'); return; }
        if (!tape) { erreur('Compose d’abord le numéro. ' + m.aide); return; }
        erreur((URG[tape] ? 'Le ' + tape + ' est bien un numéro d’urgence (' + URG[tape] + '), mais ce n’est pas celui qu’on cherche ici. ' : 'Le ' + tape + ' n’est pas un numéro des secours. ') + m.aide);
        tape = ''; maj(); return;
      }
      if (m.guide) {
        var attendu = m.numero[tape.length];
        if (attendu === undefined) { maj(); return; }
        if (c !== attendu) {
          if (c === derniere && Date.now() - quand < 450) return;   // un doigt qui rebondit sur la touche qu'on vient de taper
          void b.offsetWidth; b.classList.add('non'); plusTard(function () { b.classList.remove('non'); }, 500);
          erreur('Regarde le modèle : il faut maintenant le ' + attendu + '.');
          boite.querySelector('.touche[data-c="' + attendu + '"]').classList.add('ici'); return;
        }
        tape += c; derniere = c; quand = Date.now(); son.touche(c); maj(); return;
      }
      if (tape.length >= 3) return;
      tape += c; son.touche(c); maj();
    });
    maj();
    return '';
  };

  /* ───────────── les boutons ───────────── */
  function brancher() {
    $('#heros').innerHTML = '<div class="rond">' + D.ours() + ['savon', 'dent', 'pomme', 'soleil', 'pansement', 'lune', 'verre', 'ballon'].map(function (n, k) { return '<span class="sat s' + k + '">' + D.ico(n) + '</span>'; }).join('') + '</div>';
    $('#carteOurs').innerHTML = D.ours();
    document.querySelectorAll('.age').forEach(function (b) { b.addEventListener('click', function () { son.clic(); choisirAge(choisirPorte(b.dataset.age)); }); });
    [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (s) { son.clic(); choisirAge(s); $('#carte').scrollTop = 0; } }); });
    $('#missions').addEventListener('click', function (e) { var b = e.target.closest('.mission'); if (b && !b.disabled) { son.clic(); lancer(+b.dataset.k); } });
    $('#changer').addEventListener('click', function () { son.clic(); accueil(); });
    $('#maison').addEventListener('click', function () { son.clic(); carte(); });
    $('#continuer').addEventListener('click', function () { son.clic(); prochaine(); });
    $('#suivante').addEventListener('click', function () { son.clic(); lancer(etat.mi + 1); });
    $('#versCarte').addEventListener('click', function () { son.clic(); carte(); });
    $('#redire').addEventListener('click', function () { var t = etat.dit; if (!mem.son) { mem.son = true; noter(); majSon(); } dire(t); });
    $('#ours').addEventListener('click', function () { if (window.speechSynthesis && mem.son) { dire(etat.dit); humeur('joie'); } });   // toucher le docteur : il répète
    $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else son.clic(); });
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && etat.ecran === 'jeu') carte(); });
    window.addEventListener('resize', function () { fete.stop(); });
    if (window.speechSynthesis) { choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* rien */ } }
    majSon(); reveil();
  }
  brancher();
})();
