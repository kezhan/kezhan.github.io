/* La tournée du traîneau : l'écran, le programme de l'enfant, l'exécution pas à pas, les sons.
 * La règle du jeu (simuler) et les tableaux sont dans niveaux.js. Rien ne sort de l'appareil :
 * seule la progression (étoiles, son coupé ou non) est gardée dans le stockage local du navigateur. */
(function () {
  'use strict';
  var TT = window.Tournee;
  var $ = function (s, r) { return (r || document).querySelector(s); };
  var $$ = function (s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); };
  var mouvement = window.matchMedia('(prefers-reduced-motion: reduce)');
  var calme = function () { return mouvement.matches; };

  var NOMS = { A: 'Avancer', G: 'Tourner à gauche', D: 'Tourner à droite', C: 'Déposer un cadeau', R: 'Répéter' };
  var MOTS = {
    mur: 'Oups, un obstacle\u00a0! Regarde le bloc qui bouge.',
    bord: 'Oups, le traîneau sort du village\u00a0! Regarde le bloc qui bouge.',
    vide: 'Pas de maison ici\u00a0: le cadeau tombe dans la neige.',
    deja: 'Cette maison a déjà son cadeau.',
    reste: 'Il reste des maisons sans cadeau. Ajoute des ordres\u00a0!',
    manque: 'Il reste des maisons sans cadeau. ',
    plein: 'Plus de place\u00a0! Enlève un bloc, ou utilise «\u00a0répéter\u00a0».',
    comble: 'Plus de place\u00a0! Enlève un bloc.',
    rien: 'Touche les ordres pour préparer ton programme.',
    fois: 'Touche le nombre vert pour choisir combien de fois répéter.',
    dedans: 'Mets dans la boucle l\'ordre à répéter.',
    ferme: 'La boucle est prête\u00a0: ferme-la avec le bouton ✓.',
    livre: 'Un cadeau pour chaque maison\u00a0!',
    apres: 'Bravo\u00a0! La suite se place après la boucle.'
  };
  var MAISONS = [
    { mur: '#f6c177', toit: '#d8443a', porte: '#7a4a2c' }, { mur: '#f7ead0', toit: '#2f9e6e', porte: '#b0483a' },
    { mur: '#f4aaa2', toit: '#5a6bd8', porte: '#6b3f2a' }, { mur: '#cfe3f7', toit: '#b0483a', porte: '#4a5a8c' },
    { mur: '#d9c2f2', toit: '#e08a2c', porte: '#5c3d7a' }
  ];
  var CADEAUX = [['#e4483c', '#c8362c', '#f6c85f'], ['#3f8cf5', '#2563c4', '#fff'], ['#2f9e6e', '#1d7350', '#f6c85f'], ['#9a6bf2', '#6c41c6', '#ffd9f0']];

  /* ---------- la progression, gardée sur l'appareil ---------- */
  var CLE = 'tournee-traineau-v1';
  var garde = { e: { 4: [], 7: [] }, son: true, bonus: { 4: 0, 7: 0 } };   // bonus : tournées surprises réussies (ajouté après coup, « e » et « son » n'ont pas changé)
  try {
    var lu = JSON.parse(window.localStorage.getItem(CLE) || 'null');
    if (lu && lu.e) { [4, 7].forEach(function (a) { if (Array.isArray(lu.e[a])) garde.e[a] = lu.e[a]; }); garde.son = lu.son !== false; if (lu.bonus) { garde.bonus[4] = +lu.bonus[4] || 0; garde.bonus[7] = +lu.bonus[7] || 0; } }
  } catch (e) { /* stockage indisponible : on joue sans mémoire */ }
  function sauver() { try { window.localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } }
  function faits(age) { return TT.NIVEAUX[age].filter(function (n, i) { return garde.e[age][i] > 0; }).length; }
  function ouvert(age, i) {
    var premier = 0;
    while (premier < TT.NIVEAUX[age].length && garde.e[age][premier] > 0) premier += 1;
    return i <= premier + 1 || garde.e[age][i] > 0;
  }

  /* ---------- les sons (Web Audio, rien à télécharger) ---------- */
  var audio = null;
  function ac() {
    if (!garde.son) return null;
    if (!audio) { var C = window.AudioContext || window.webkitAudioContext; if (!C) return null; try { audio = new C(); } catch (e) { return null; } }
    if (audio.state === 'suspended') audio.resume();
    return audio;
  }
  function note(f, quand, duree, forme, volume, f2) {
    var a = ac(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(volume || 0.16, t + 0.012);
    g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  function cloche(f, quand, duree, volume) { note(f, quand, duree, 'triangle', volume || 0.16); note(f * 2.01, quand, duree * 0.6, 'sine', (volume || 0.16) * 0.35); }
  var SON = {
    pose: function (c) { note({ A: 523, G: 440, D: 494, C: 659, R: 392 }[c] || 500, 0, 0.13, 'triangle', 0.14); },
    retire: function () { note(380, 0, 0.12, 'triangle', 0.1, 240); },
    grelot: function () { [0, 0.07].forEach(function (t) { note(2637, t, 0.08, 'sine', 0.05); note(3520, t, 0.06, 'sine', 0.035); }); },
    tourne: function (droite) { note(droite ? 520 : 700, 0, 0.16, 'sine', 0.1, droite ? 760 : 480); },
    cadeau: function () { [784, 988, 1175, 1568].forEach(function (f, i) { cloche(f, i * 0.07, 0.35, 0.12); }); },
    oups: function () { note(330, 0, 0.16, 'triangle', 0.13, 250); note(250, 0.17, 0.3, 'triangle', 0.13, 165); },
    plein: function () { note(300, 0, 0.1, 'triangle', 0.1); note(300, 0.13, 0.1, 'triangle', 0.1); },
    /* les premières notes de « Vive le vent » (air de 1857, domaine public) */
    bravo: function () {
      var n = { mi: 659.3, sol: 784, 'do': 523.3, re: 587.3 }, q = 0.17, t = 0.25;
      [['mi', 1], ['mi', 1], ['mi', 2], ['mi', 1], ['mi', 1], ['mi', 2], ['mi', 1], ['sol', 1], ['do', 1.5], ['re', 0.5], ['mi', 4]].forEach(function (x) {
        cloche(n[x[0]], t, q * x[1] * 1.6, 0.15); note(n[x[0]] * 4, t, 0.05, 'sine', 0.03); t += q * x[1];
      });
      cloche(261.6, 0.25 + q * 12, 0.9, 0.08); cloche(392, 0.25 + q * 12, 0.9, 0.07);
    }
  };
  function majSon() {
    $$('.bouton-son').forEach(function (b) {
      b.innerHTML = '<svg><use href="#' + (garde.son ? 'i-son' : 'i-muet') + '"/></svg>';
      b.setAttribute('aria-label', garde.son ? 'Couper le son' : 'Remettre le son');
      b.setAttribute('aria-pressed', String(!garde.son));
    });
  }
  $$('.bouton-son').forEach(function (b) {
    b.addEventListener('click', function () { garde.son = !garde.son; sauver(); majSon(); if (garde.son) SON.pose('C'); else taire(); });
  });

  /* ---------- la voix : à 4 ans on ne lit pas, la consigne et les « oups » sont dits (à 7 ans, on lit) ---------- */
  function taire() { try { if (window.speechSynthesis) window.speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  function parler(texte) {
    if (!garde.son || etat.age !== 4 || !texte || !window.speechSynthesis) return;
    try {
      taire(); var u = new SpeechSynthesisUtterance(texte.replace(/[«»]/g, '')); u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08;
      window.speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images et le texte suffisent */ }
  }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { taire(); if (audio && audio.state === 'running') audio.suspend(); } else if (audio && audio.state === 'suspended') audio.resume();
  });

  /* ---------- les écrans ---------- */
  var etat = { age: 4, n: 0, niv: null, plan: null, prog: [], cible: null, enMarche: false, jeton: 0, coince: null, angle: 0, attente: [], echecs: 0 };
  var PREMIERE_BOUCLE = TT.NIVEAUX[7].findIndex(function (n) { return n.cmd.indexOf('R') >= 0; });
  function montrer(nom) {
    ['accueil', 'carte', 'jeu'].forEach(function (id) { $('#' + id).hidden = id !== nom; });
    document.body.dataset.ecran = nom;
    $('#bravo').hidden = true; finFete(); taire();
  }
  function svg(id, classe) { return '<svg' + (classe ? ' class="' + classe + '"' : '') + ' aria-hidden="true"><use href="#' + id + '"/></svg>'; }

  function majAccueil() {
    [4, 7].forEach(function (age) {
      var f = faits(age);
      $('.age-' + age + ' .avance').textContent = f ? '★ ' + f + ' / ' + TT.NIVEAUX[age].length : '';
    });
  }
  $$('.age').forEach(function (b) { b.addEventListener('click', function () { SON.pose('A'); etat.age = +b.dataset.age; ouvrirCarte(); }); });
  $('#carte-retour').addEventListener('click', function () { majAccueil(); montrer('accueil'); });
  $('#jeu-carte').addEventListener('click', function () { arreter(); ouvrirCarte(); });

  function ouvrirCarte() {
    var age = etat.age, liste = TT.NIVEAUX[age], html = '', prochaine = -1;
    document.body.dataset.age = age;
    $('#carte-age').textContent = age;
    for (var k = 0; k < liste.length; k += 1) if (!(garde.e[age][k] > 0)) { prochaine = k; break; }
    for (var r = 0; r < liste.length; r += 5) {
      html += '<ol class="rang">';
      for (var i = r; i < Math.min(r + 5, liste.length); i += 1) {
        var n = garde.e[age][i] || 0, ok = ouvert(age, i), notes = '';
        for (var s = 1; s <= 3; s += 1) notes += svg('etoile', s <= n ? 'oui' : '');
        html += '<li><button type="button" class="boule k' + (i % 5) + (ok ? '' : ' fermee') + (i === prochaine ? ' prochaine' : '') + '" data-n="' + i + '"' +
          (ok ? '' : ' disabled') + ' aria-label="Tableau ' + (i + 1) + (n ? ', réussi, ' + n + ' étoile' + (n > 1 ? 's' : '') : ok ? '' : ', pas encore ouvert') + '">' + (i + 1) +
          '</button><span class="notes" aria-hidden="true">' + notes + '</span></li>';
      }
      /* tout est réussi : une boule de plus, qui tire une tournée au hasard autant de fois qu'on veut */
      if (r + 5 >= liste.length && prochaine < 0) {
        html += '<li><button type="button" class="boule surprise" data-n="-1" aria-label="Tournée surprise' + (garde.bonus[age] ? ', ' + garde.bonus[age] + ' réussie' + (garde.bonus[age] > 1 ? 's' : '') : '') + '">' +
          svg('cadeau') + '</button><span class="notes compte-bonus" aria-hidden="true">' + (garde.bonus[age] ? svg('etoile', 'oui') + '<b>' + garde.bonus[age] + '</b>' : '') + '</span></li>';
      }
      html += '</ol>';
    }
    $('#guirlande').innerHTML = html;
    montrer('carte');
  }
  $('#guirlande').addEventListener('click', function (ev) {
    var b = ev.target.closest('.boule'); if (!b || b.disabled) return;
    SON.pose('C'); ouvrir(etat.age, +b.dataset.n);   // -1 : tournée surprise
  });

  /* ---------- un tableau ---------- */
  var plateau = $('#plateau'), piste = $('#piste'), palette = $('#palette'), zoneJeu = $('#jeu');
  var traineau = null, fantome = null;

  /* n : rang du tableau, ou -1 pour une tournée surprise (niv : la rejouer telle quelle) */
  function ouvrir(age, n, niv) {
    arreter();
    etat.age = age; etat.n = n; etat.niv = n < 0 ? (niv || TT.hasard(age)) : TT.NIVEAUX[age][n]; etat.plan = TT.lire(etat.niv);
    etat.prog = []; etat.cible = null; etat.coince = null; etat.echecs = 0;
    etat.teinte = n < 0 ? Math.floor(Math.random() * 20) : n;
    document.body.dataset.age = age;
    document.documentElement.style.setProperty('--pas', (calme() ? 160 : age === 4 ? 620 : 470) + 'ms');
    $('#jeu-titre').textContent = (n < 0 ? 'Tournée surprise' : 'Tableau ' + (n + 1) + ' sur ' + TT.NIVEAUX[age].length) + ', ' + age + ' ans';
    $('#puces').innerHTML = TT.NIVEAUX[age].map(function (x, i) {
      return i === n ? '<i class="ici">' + (i + 1) + '</i>' : '<i' + (garde.e[age][i] > 0 ? ' class="faite"' : '') + '></i>';
    }).join('') + (n < 0 ? '<i class="ici surprise">' + svg('cadeau') + '</i>' : '');
    palette.innerHTML = etat.plan.cmd.split('').map(function (c) {
      return '<button type="button" class="bloc c-' + c + '" data-c="' + c + '" aria-label="' + NOMS[c] + '">' + svg('i-' + c) + '</button>';
    }).join('');
    dire(motCourant() || MOTS.rien);
    monter(); montrer('jeu'); ajuster(); dessinerProg(); parler(motCourant());
  }

  function pos(el, x, y) { el.style.setProperty('--x', x); el.style.setProperty('--y', y); }
  function pion(classe, x, y, html) {
    var el = document.createElement('div');
    el.className = 'pion ' + classe; pos(el, x, y); el.innerHTML = html || '';
    plateau.appendChild(el); return el;
  }
  function monter() {
    var p = etat.plan, x, y;
    plateau.innerHTML = '';
    plateau.style.setProperty('--cols', p.cols); plateau.style.setProperty('--rows', p.rows);
    for (y = 0; y < p.rows; y += 1) for (x = 0; x < p.cols; x += 1) {
      var c = document.createElement('div'); c.className = 'case' + ((x + y) % 2 ? ' b' : ''); pos(c, x, y); plateau.appendChild(c);
    }
    Object.keys(p.obstacles).forEach(function (cle) {
      var o = pion('decor', cle % p.cols, Math.floor(cle / p.cols), svg(p.obstacles[cle] === '@' ? 'bonhomme' : 'sapin'));
      o.style.zIndex = 10 + Math.floor(cle / p.cols);
    });
    p.maisons.forEach(function (m, i) {
      var t = MAISONS[(i + etat.teinte) % MAISONS.length], k = CADEAUX[(i + etat.teinte) % CADEAUX.length];
      var el = pion('maison', m.x, m.y, svg('maison', 'batisse') + '<div class="voeu">' + svg('cadeau') + '</div><div class="recu">' + svg('cadeau') + '</div>');
      el.dataset.i = i; el.style.zIndex = 10 + m.y;
      el.style.setProperty('--mur', t.mur); el.style.setProperty('--toit', t.toit); el.style.setProperty('--porte', t.porte);
      el.style.setProperty('--k1', k[0]); el.style.setProperty('--k2', k[1]); el.style.setProperty('--k3', k[2]);
    });
    fantome = pion('fantome', p.depart.x, p.depart.y, '<div class="tourne">' + svg('traineau') + '</div>'); fantome.hidden = true;
    traineau = pion('traineau', p.depart.x, p.depart.y, '<div class="ombre"></div><div class="tourne"><div class="flotte">' + svg('traineau') + '</div></div>');
    etat.angle = p.depart.d * 90; traineau.style.setProperty('--a', etat.angle);
  }
  /* la taille d'une case, d'après la place libre */
  function ajuster() {
    if (!etat.plan || $('#jeu').hidden) return;
    var s = $('#scene').getBoundingClientRect(), p = etat.plan;
    var t = Math.floor(Math.min((s.width - 8) / (p.cols + 0.22), (s.height - 8) / (p.rows + 0.3), 200));
    plateau.style.setProperty('--t', Math.max(24, t) + 'px');
  }
  window.addEventListener('resize', ajuster);
  if (window.ResizeObserver) new ResizeObserver(ajuster).observe($('#scene'));

  $('#ecouter').addEventListener('click', function () { parler($('#mot').textContent || motCourant()); });

  function dire(texte, alerte) { if (alerte) parler(texte); var m = $('#mot'); m.textContent = texte; m.classList.toggle('alerte', !!alerte); }

  /* ---------- le programme de l'enfant ---------- */
  function htmlBloc(c, chemin) {
    var coince = etat.coince && etat.coince.join('.') === chemin.join('.');
    return '<button type="button" class="bloc c-' + c + (coince ? ' coince' : '') + '" data-chemin="' + chemin.join('.') + '" aria-label="' + NOMS[c] + ' (toucher pour enlever)">' + svg('i-' + c) + '</button>';
  }
  function dessinerProg(nouveau) {
    var p = etat.plan, reste = p.max - TT.compter(etat.prog), html = '';
    etat.prog.forEach(function (it, i) {
      if (typeof it === 'string') { html += htmlBloc(it, [i]); return; }
      var active = etat.cible === i;
      html += '<div class="boucle' + (active ? ' active' : '') + '" data-i="' + i + '">' +
        '<button type="button" class="fois" data-i="' + i + '" aria-label="Répéter ' + it.n + ' fois (toucher pour changer)">' + svg('i-R') + '<b>×' + it.n + '</b></button>' +
        it.corps.map(function (c, j) { return htmlBloc(c, [i, j]); }).join('') +
        (active && reste > 0 ? '<span class="vide prochain"></span>' : '') +
        (active ? '<button type="button" class="petit fermer" aria-label="Sortir de la boucle">' + svg('i-ok') + '</button>' : '') +
        '<button type="button" class="petit oter" data-i="' + i + '" aria-label="Enlever la boucle">' + svg('i-croix') + '</button></div>';
    });
    for (var k = 0; k < reste; k += 1) html += '<button type="button" class="vide' + (k === 0 && etat.cible === null ? ' prochain' : '') + '" tabindex="-1" aria-hidden="true"></button>';
    piste.innerHTML = html;
    /* seul le bloc qu'on vient de poser « saute » ; les autres ne rejouent pas leur entrée */
    $$('.bloc, .boucle', piste).forEach(function (el) {
      if ((el.classList.contains('boucle') ? 'b' + el.dataset.i : el.dataset.chemin) !== nouveau) el.style.animation = 'none';
    });
    var c = $('#compte');
    c.textContent = etat.age === 7 ? (p.max - reste) + ' / ' + p.max : '';
    c.classList.toggle('plein', reste === 0);
    dessinerFantome(); guider();
  }
  /* à 4 ans, une ombre du traîneau montre où le programme préparé l'emmène */
  function dessinerFantome() {
    $$('.trace', plateau).forEach(function (t) { t.remove(); });
    if (!fantome) return;
    if (etat.age !== 4 || !etat.prog.length || etat.enMarche) { fantome.hidden = true; return; }
    var p = etat.plan, res = TT.simuler(p, etat.prog), x = p.depart.x, y = p.depart.y, d = p.depart.d, vus = {};
    res.trace.forEach(function (e) {
      if (e.erreur) return;
      if ((e.x !== x || e.y !== y) && !vus[x + ',' + y]) { vus[x + ',' + y] = true; pion('trace', x, y); }
      x = e.x; y = e.y; d = e.d;
    });
    fantome.hidden = (x === p.depart.x && y === p.depart.y && d === p.depart.d);
    pos(fantome, x, y); fantome.style.setProperty('--a', d * 90);
  }
  /* Le coup de pouce : un bouton qui « respire » pour dire où toucher.
   * 4 ans : au tout premier tableau, puis dans n'importe quel tableau après deux essais ratés. On montre le prochain
   *         ordre du plus court chemin depuis l'endroit où le programme préparé emmène le traîneau ; la gomme s'il se trompe.
   * 7 ans : au premier tableau qui demande « répéter », on montre les gestes de la boucle (la poser, choisir le nombre
   *         de fois, la fermer), tant que l'enfant suit ; ensuite il n'y a plus que les mots. */
  function guider() {
    $$('.montre').forEach(function (el) { el.classList.remove('montre'); });
    if (etat.enMarche || !etat.plan) return;
    var p = etat.plan, cible = null;
    if (etat.age === 4) {
      if (!(etat.echecs >= 2 || (etat.n === 0 && !(garde.e[4][0] > 0)))) return;
      var res = TT.simuler(p, etat.prog);
      if (res.issue === 'gagne') cible = $('#go');
      else if (res.issue !== 'reste') cible = $('#gomme');
      else {
        var fin = res.trace.length ? res.trace[res.trace.length - 1] : p.depart;
        var suite = TT.chemin(p, { x: fin.x, y: fin.y, d: fin.d, fait: res.fait }, p.cmd.replace('R', ''));
        cible = suite && TT.compter(etat.prog) + suite.length <= p.max ? $('[data-c="' + suite[0] + '"]', palette) : $('#gomme');
      }
    } else if (etat.n === PREMIERE_BOUCLE && !(garde.e[7][etat.n] > 0)) {
      var sol = TT.lireSolution(p.sol), b = etat.prog[0], modele = sol[0], mot = '';
      if (!etat.prog.length) cible = $('[data-c="R"]', palette);
      else if (etat.prog.length === 1 && typeof b !== 'string' && typeof modele !== 'string') {
        var pareil = b.corps.join('') === modele.corps.join('');
        if (etat.cible === 0 && !b.corps.length && b.n !== modele.n) { cible = $('.fois', piste); mot = MOTS.fois; }
        else if (etat.cible === 0 && !pareil && modele.corps.join('').indexOf(b.corps.join('')) === 0) { cible = $('[data-c="' + modele.corps[b.corps.length] + '"]', palette); mot = MOTS.dedans; }
        else if (etat.cible === 0 && pareil && b.n === modele.n) { cible = $('.fermer', piste); mot = MOTS.ferme; }
        else if (etat.cible === null && pareil && b.n === modele.n && typeof sol[1] === 'string') { cible = $('[data-c="' + sol[1] + '"]', palette); mot = MOTS.apres; }
      } else if (TT.simuler(p, etat.prog).issue === 'gagne') cible = $('#go');
      if (mot && !$('#mot').classList.contains('alerte')) dire(mot);
    }
    if (cible) cible.classList.add('montre');
  }
  /* à 7 ans, après trois essais ratés, la consigne laisse la place à un indice sur la forme de la solution */
  function motCourant() {
    var p = etat.plan;
    if (etat.age !== 7 || etat.echecs < 3) return p.mot || (etat.age === 4 ? MOTS.livre : '');
    var boucles = TT.lireSolution(p.sol).filter(function (it) { return typeof it !== 'string'; });
    if (!boucles.length) return 'Indice\u00a0: on peut y arriver en ' + p.par + ' blocs.';
    return 'Indice\u00a0: ' + boucles.map(function (it) { return 'une boucle ×' + it.n + ' avec ' + it.corps.length + ' bloc' + (it.corps.length > 1 ? 's' : '') + ' dedans'; }).join(', puis ') + '.';
  }
  /* « répéter » n'est cité que dans les tableaux où ce bloc existe */
  function motPlein() { return etat.plan.cmd.indexOf('R') < 0 ? MOTS.comble : MOTS.plein; }
  function secouer(el) { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); }

  function ajouter(c) {
    if (etat.enMarche) return;
    var prog = etat.prog, nouveau;
    if (TT.compter(prog) >= etat.plan.max) { SON.plein(); secouer(piste); dire(motPlein(), true); return; }
    etat.coince = null;
    if (c === 'R') { prog.push({ n: 2, corps: [] }); etat.cible = prog.length - 1; nouveau = 'b' + etat.cible; }
    else if (etat.cible !== null && prog[etat.cible]) { prog[etat.cible].corps.push(c); nouveau = etat.cible + '.' + (prog[etat.cible].corps.length - 1); }
    else { etat.cible = null; prog.push(c); nouveau = String(prog.length - 1); }
    SON.pose(c); dire(motCourant()); dessinerProg(nouveau);
    var dernier = piste.querySelector('.fermer') || piste.querySelector('.prochain') || piste.lastElementChild;
    if (dernier && dernier.scrollIntoView) dernier.scrollIntoView({ block: 'nearest' });
  }
  function retirer(chemin) {
    if (etat.enMarche) return;
    if (chemin.length === 1) { etat.prog.splice(chemin[0], 1); if (etat.cible !== null) etat.cible = etat.cible === chemin[0] ? null : etat.cible - (etat.cible > chemin[0] ? 1 : 0); }
    else etat.prog[chemin[0]].corps.splice(chemin[1], 1);
    etat.coince = null; SON.retire(); dessinerProg();
  }
  function gommer() {
    if (etat.enMarche || !etat.prog.length) return;
    var i = etat.cible !== null ? etat.cible : etat.prog.length - 1, it = etat.prog[i];
    if (typeof it !== 'string' && it.corps.length) { it.corps.pop(); etat.cible = i; etat.coince = null; SON.retire(); dessinerProg(); }
    else retirer([i]);
  }
  palette.addEventListener('click', function (ev) { var b = ev.target.closest('[data-c]'); if (b) ajouter(b.dataset.c); });
  piste.addEventListener('click', function (ev) {
    if (etat.enMarche) return;
    if ($('#mot').classList.contains('alerte')) dire(motCourant());
    var t = ev.target, el;
    if ((el = t.closest('.fois'))) { var it = etat.prog[+el.dataset.i]; it.n = it.n >= 6 ? 2 : it.n + 1; etat.cible = +el.dataset.i; etat.coince = null; SON.pose('R'); dessinerProg(); }
    else if ((el = t.closest('.oter'))) retirer([+el.dataset.i]);
    else if (t.closest('.fermer')) { etat.cible = null; SON.pose('G'); dessinerProg(); }
    else if ((el = t.closest('.bloc'))) retirer(el.dataset.chemin.split('.').map(Number));
    else if ((el = t.closest('.boucle'))) { etat.cible = +el.dataset.i; dessinerProg(); }
    else if (etat.cible !== null) { etat.cible = null; dessinerProg(); }
  });
  $('#gomme').addEventListener('click', gommer);
  $('#vider').addEventListener('click', function () { if (etat.enMarche || !etat.prog.length) return; etat.prog = []; etat.cible = null; etat.coince = null; SON.retire(); dessinerProg(); });

  /* ---------- l'exécution, pas à pas ---------- */
  function pause(ms) {
    return new Promise(function (ok) { var id = setTimeout(ok, calme() ? Math.min(ms, 260) : ms); etat.attente.push(id); });
  }
  function ephemere(el, ms) { setTimeout(function () { el.remove(); }, ms); return el; }
  function remettre() {
    var p = etat.plan; if (!p || !traineau) return;
    pos(traineau, p.depart.x, p.depart.y);
    var tour = Math.round((etat.angle - p.depart.d * 90) / 360) * 360;      // revient par le plus court
    etat.angle = p.depart.d * 90 + tour; traineau.style.setProperty('--a', etat.angle);
    traineau.classList.remove('cogne', 'saute');
    $$('.maison', plateau).forEach(function (m) { m.classList.remove('livree', 'attend'); });
    $$('.oups, .colis, .eclat, .poussiere', plateau).forEach(function (e) { e.remove(); });
    $$('.actif', piste).forEach(function (b) { b.classList.remove('actif'); });
    $$('.fois b', piste).forEach(function (b, i) { var it = etat.prog[+b.parentNode.dataset.i]; if (it) b.textContent = '×' + it.n; });
  }
  function arreter() {
    etat.jeton += 1; etat.attente.forEach(clearTimeout); etat.attente = [];
    if (etat.enMarche) { etat.enMarche = false; zoneJeu.classList.remove('enmarche'); $('#go').setAttribute('aria-label', 'Lancer le traîneau'); remettre(); dessinerProg(); }
  }
  function allumer(pas) {
    $$('.actif', piste).forEach(function (b) { b.classList.remove('actif'); });
    var b = $('[data-chemin="' + pas.chemin.join('.') + '"]', piste);
    if (b) { b.classList.add('actif'); if (b.scrollIntoView) b.scrollIntoView({ block: 'nearest' }); }
    if (pas.total) { var f = $('.fois[data-i="' + pas.chemin[0] + '"] b', piste); if (f) f.textContent = pas.tour + '/' + pas.total; }
  }
  function eclats(x, y) {
    var h = ''; for (var i = 0; i < 8; i += 1) h += '<i style="--r:' + (i * 45 + 10) + 'deg"></i>';
    ephemere(pion('eclat', x, y, h), 900);
  }

  async function lancer() {
    if (etat.enMarche) { arreter(); return; }
    if (!etat.prog.length) { SON.plein(); secouer(palette); dire(MOTS.rien); parler(MOTS.rien); return; }
    var p = etat.plan, res = TT.simuler(p, etat.prog), jeton = etat.jeton += 1;
    var pas = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--pas')) || 470;
    etat.coince = null; etat.cible = null; etat.enMarche = true;
    dessinerProg(); remettre(); dire(motCourant());
    zoneJeu.classList.add('enmarche'); $('#go').setAttribute('aria-label', 'Arrêter le traîneau');
    await pause(350);
    var x = p.depart.x, y = p.depart.y, erreur = null;
    for (var k = 0; k < res.trace.length; k += 1) {
      if (jeton !== etat.jeton) return;
      var e = res.trace[k];
      allumer(e);
      if (e.erreur) { erreur = e; break; }
      if (e.c === 'A') {
        var q = pion('poussiere', x, y, '<i style="left:30%;top:40%"></i><i style="left:58%;top:52%;animation-delay:.1s"></i><i style="left:44%;top:64%;animation-delay:.2s"></i>');
        ephemere(q, 1200);
        x = e.x; y = e.y; pos(traineau, x, y); SON.grelot();
        await pause(pas + 60);
      } else if (e.c === 'G' || e.c === 'D') {
        etat.angle += e.c === 'D' ? 90 : -90; traineau.style.setProperty('--a', etat.angle); SON.tourne(e.c === 'D');
        await pause(pas * 0.85);
      } else {
        var m = $('.maison[data-i="' + e.livre + '"]', plateau), colis = pion('colis', x, y, svg('cadeau'));
        ['--k1', '--k2', '--k3'].forEach(function (v) { colis.style.setProperty(v, m.style.getPropertyValue(v)); });
        ephemere(colis, 460); traineau.classList.remove('saute'); void traineau.offsetWidth; traineau.classList.add('saute');
        await pause(380);
        if (jeton !== etat.jeton) return;
        m.classList.add('livree'); eclats(x, y); SON.cadeau();
        await pause(pas + 120);
      }
    }
    if (jeton !== etat.jeton) return;
    if (res.issue === 'gagne') { await pause(500); if (jeton === etat.jeton) gagner(); return; }

    /* ça coince : on montre où, on laisse regarder, puis le traîneau revient au départ. Rien n'est perdu. */
    SON.oups(); dire(res.issue === 'reste' && TT.compter(etat.prog) >= p.max ? MOTS.manque + motPlein() : MOTS[res.issue], true); etat.echecs += 1;
    if (erreur) {
      etat.coince = erreur.chemin;
      var b = $('[data-chemin="' + erreur.chemin.join('.') + '"]', piste); if (b) { b.classList.remove('actif'); b.classList.add('coince'); }
      if (erreur.c === 'A') {
        traineau.classList.remove('cogne'); void traineau.offsetWidth; traineau.classList.add('cogne');
        var bord = res.issue === 'bord';
        pion('oups', bord ? x + (erreur.cx - x) * 0.78 : erreur.cx, bord ? y + (erreur.cy - y) * 0.78 : erreur.cy, svg('oups')).style.zIndex = 90;
      } else {
        var perdu = pion('colis perdu', x, y, svg('cadeau'));
        pion('oups', x + 0.42, y - 0.42, svg('oups'));
        ephemere(perdu, 1300);
      }
    } else {
      $$('.maison:not(.livree)', plateau).forEach(function (el) { el.classList.add('attend'); });
      $$('.actif', piste).forEach(function (el) { el.classList.remove('actif'); });
    }
    await pause(calme() ? 2200 : 1900);
    if (jeton !== etat.jeton) return;
    etat.enMarche = false; zoneJeu.classList.remove('enmarche'); $('#go').setAttribute('aria-label', 'Lancer le traîneau');
    if (etat.age === 7 && etat.echecs >= 3) dire(motCourant());
    remettre(); dessinerProg();
  }
  $('#go').addEventListener('click', lancer);

  /* ---------- la fin du tableau ---------- */
  /* Un rang de la guirlande (5 tableaux) terminé : un paquet de Cartes des sciences dans l'album de l'enfant.
   * ../cartes/paquet.js s'en charge ; s'il manque (jeu ouvert seul), on joue sans. La raison est unique par âge et par
   * rang : chaque rang ne donne qu'un paquet, même rejoué cent fois (les tournées surprises n'en donnent pas). */
  function paquet(age, n) {
    var rang = Math.floor(n / 5), liste = TT.NIVEAUX[age];
    for (var i = rang * 5; i < Math.min(rang * 5 + 5, liste.length); i += 1) if (!(garde.e[age][i] > 0)) return '';
    try { return window.Paquet ? window.Paquet.donner(String(age), 'traineau-' + age + '-rang-' + (rang + 1)) || '' : ''; } catch (e) { return ''; }
  }
  function gagner() {
    var age = etat.age, n = etat.n, p = etat.plan, blocs = TT.compter(etat.prog), surprise = n < 0, dernier = n === TT.NIVEAUX[age].length - 1;
    var etoiles = age === 4 || blocs <= p.par ? 3 : blocs <= p.par + 2 ? 2 : 1, adresse = '';
    if (surprise) garde.bonus[age] += 1; else garde.e[age][n] = Math.max(garde.e[age][n] || 0, etoiles);
    sauver();
    if (!surprise) adresse = paquet(age, n);
    etat.enMarche = false; zoneJeu.classList.remove('enmarche'); $('#go').setAttribute('aria-label', 'Lancer le traîneau');
    var h = ''; for (var s = 1; s <= 3; s += 1) h += svg('etoile', s <= etoiles ? 'oui' : '');
    $('#etoiles').innerHTML = h; $('#etoiles').setAttribute('aria-label', etoiles + ' étoile' + (etoiles > 1 ? 's' : '') + ' sur 3');
    var tout = faits(age) === TT.NIVEAUX[age].length;
    $('#bravo-titre').textContent = dernier ? 'Tournée finie\u00a0!' : 'Bravo\u00a0!';
    $('#bravo-mot').textContent = dernier ? (tout ? 'Toutes les maisons du village ont leur cadeau. Une boule surprise t\'attend sur la guirlande\u00a0!' : 'Le dernier tableau est réussi. Il reste des boules à allumer sur la guirlande.')
      : etoiles < 3 ? 'Réussi en ' + blocs + ' blocs. Avec ' + p.par + ' blocs ou moins, tu gagnes 3 étoiles\u00a0!'
      : surprise ? garde.bonus[age] + (garde.bonus[age] > 1 ? ' tournées surprises réussies\u00a0!' : ' tournée surprise réussie\u00a0!')
      : p.maisons.length > 1 ? p.maisons.length + ' maisons livrées\u00a0!' : 'La maison a son cadeau\u00a0!';
    var lien = $('#bravo-paquet'); lien.hidden = !adresse; if (adresse) lien.href = adresse;
    $('#bravo-suivant').hidden = dernier;
    $('#bravo-suivant').setAttribute('aria-label', surprise ? 'Une autre tournée surprise' : 'Tableau suivant');
    $('#bravo').hidden = false;
    parler($('#bravo-titre').textContent + ' ' + $('#bravo-mot').textContent); SON.bravo(); feter(dernier || adresse ? 260 : 130);
    setTimeout(function () { (dernier ? $('#bravo-carte') : $('#bravo-suivant')).focus({ preventScroll: true }); }, 60);
  }
  $('#bravo-suivant').addEventListener('click', function () { ouvrir(etat.age, etat.n < 0 ? -1 : etat.n + 1); });
  $('#bravo-rejouer').addEventListener('click', function () { ouvrir(etat.age, etat.n, etat.niv); });
  $('#bravo-carte').addEventListener('click', ouvrirCarte);
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && !$('#bravo').hidden) ouvrirCarte(); });

  /* ---------- la neige qui tombe et les confettis (canvas) ---------- */
  function toile(id) {
    var c = $(id), g = c.getContext('2d'), o = { c: c, g: g, w: 0, h: 0 };
    o.taille = function () {
      var r = Math.min(window.devicePixelRatio || 1, 2);
      o.w = window.innerWidth; o.h = window.innerHeight; c.width = o.w * r; c.height = o.h * r; g.setTransform(r, 0, 0, r, 0, 0);
    };
    o.taille(); return o;
  }
  var neige = toile('#neige'), flocons = [], imageNeige = 0;
  function semer() {
    flocons = [];
    var nb = Math.round(Math.min(110, neige.w * neige.h / 11000));
    for (var i = 0; i < nb; i += 1) flocons.push({ x: Math.random() * neige.w, y: Math.random() * neige.h, r: 1 + Math.random() * 2.6, v: 12 + Math.random() * 30, p: Math.random() * 6.3 });
  }
  function peindreNeige(dt, t) {
    var g = neige.g; g.clearRect(0, 0, neige.w, neige.h); g.fillStyle = '#fff';
    flocons.forEach(function (f) {
      f.y += f.v * dt; f.x += Math.sin(t / 1400 + f.p) * 9 * dt;
      if (f.y > neige.h + 4) { f.y = -4; f.x = Math.random() * neige.w; }
      g.globalAlpha = 0.35 + f.r / 5; g.beginPath(); g.arc(f.x, f.y, f.r, 0, 6.3); g.fill();
    });
  }
  var avant = 0;
  function boucleNeige(t) {
    var dt = Math.min(0.05, (t - avant) / 1000); avant = t;
    if ($('#bravo').hidden) peindreNeige(dt, t);   // sous le voile du bravo la neige ne se voit pas : on ne la repeint pas
    imageNeige = calme() || document.hidden ? 0 : requestAnimationFrame(boucleNeige);
  }
  function relancerNeige() {
    cancelAnimationFrame(imageNeige); imageNeige = 0; neige.taille(); semer(); peindreNeige(0, 0);
    if (!calme() && !document.hidden) { avant = performance.now(); imageNeige = requestAnimationFrame(boucleNeige); }
  }
  window.addEventListener('resize', relancerNeige);
  document.addEventListener('visibilitychange', relancerNeige);
  if (mouvement.addEventListener) mouvement.addEventListener('change', relancerNeige);

  var fete = toile('#fete'), papiers = [], imageFete = 0;
  function finFete() { cancelAnimationFrame(imageFete); imageFete = 0; papiers = []; fete.g.clearRect(0, 0, fete.w, fete.h); }
  function feter(nb) {
    finFete(); if (calme()) return;
    fete.taille();
    var teintes = ['#f6c85f', '#e4483c', '#2f9e6e', '#5a9cf8', '#fff', '#a97df5'];
    for (var i = 0; i < nb; i += 1) {
      var cote = i % 2 ? 1 : -1;
      papiers.push({ x: fete.w / 2 + cote * fete.w * (0.1 + Math.random() * 0.42), y: fete.h * (0.9 + Math.random() * 0.2), vx: -cote * (40 + Math.random() * 240), vy: -(480 + Math.random() * 620),
        r: 5 + Math.random() * 7, a: Math.random() * 6.3, va: (Math.random() - 0.5) * 12, c: teintes[i % teintes.length], f: i % 3, t0: Math.random() * 0.5 });
    }
    var debut = performance.now(), dernierT = debut;
    (function tour(t) {
      var dt = Math.min(0.05, (t - dernierT) / 1000), age = (t - debut) / 1000, g = fete.g; dernierT = t;
      g.clearRect(0, 0, fete.w, fete.h);
      papiers.forEach(function (q) {
        if (age < q.t0) return;
        q.vy += 760 * dt; q.vx *= 0.992; q.x += q.vx * dt; q.y += q.vy * dt; q.a += q.va * dt;
        g.save(); g.translate(q.x, q.y); g.rotate(q.a); g.fillStyle = q.c; g.globalAlpha = Math.max(0, Math.min(1, 4.6 - age));
        if (q.f === 0) g.fillRect(-q.r, -q.r * 0.5, q.r * 2, q.r);
        else if (q.f === 1) { g.beginPath(); g.arc(0, 0, q.r * 0.7, 0, 6.3); g.fill(); }
        else { g.beginPath(); for (var k = 0; k < 10; k += 1) { var rr = k % 2 ? q.r * 0.5 : q.r * 1.2; g.lineTo(Math.cos(k * 0.628) * rr, Math.sin(k * 0.628) * rr); } g.fill(); }
        g.restore();
      });
      imageFete = age < 4.8 ? requestAnimationFrame(tour) : 0;
      if (!imageFete) g.clearRect(0, 0, fete.w, fete.h);
    })(debut);
  }

  /* ---------- départ ---------- */
  majSon(); majAccueil(); relancerNeige();
})();
