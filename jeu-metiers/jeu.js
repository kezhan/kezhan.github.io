// La ville des métiers : le jeu. Les dessins viennent de dessin.js, les missions de donnees.js.
// Rien n'est jamais « perdu » : une erreur ouvre une aide qui explique, et l'on réessaie. La progression est gardée dans localStorage.
(function () {
  'use strict';
  var D = window.Donnees, A = window.Dessin;
  function $(id) { return document.getElementById(id); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; return e; }
  function art(spec, cls) { return A.art(spec, D.GENS, cls); }
  var calme = !!(window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches);

  /* ───────────── mémoire ───────────── */
  var CLE = 'metiers-progres', memo = { son: true, 4: { faits: [] }, 7: { faits: [] }, 9: { faits: [] } };
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && lu[4] && lu[7] && Array.isArray(lu[4].faits) && Array.isArray(lu[7].faits)) { memo = lu; if (!memo[9] || !Array.isArray(memo[9].faits)) memo[9] = { faits: [] }; } } catch (e) { /* pas de mémoire : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  var etat = { ecran: 'accueil', age: '4', mi: 0, ti: 0, tour: null, erreurs: 0, fini: false, lu: '' };
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(f, ms); minuteries.push(id); return id; }
  function arreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); }

  /* ───────────── sons (WebAudio) ───────────── */
  var ac = null;
  function audio() {
    if (!memo.son) return null;
    try { if (!ac) { var C = window.AudioContext || window.webkitAudioContext; if (!C) return null; ac = new C(); } if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol) {
    var a = audio(); if (!a) return;
    try {
      var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* silence */ }
  }
  var son = {
    clic: function () { note(520, 0, 0.09, 'triangle', 0.1); },
    pose: function () { note(330, 0, 0.1, 'sine', 0.14); note(440, 0.06, 0.12, 'sine', 0.1); },
    juste: function () { note(523, 0, 0.16, 'triangle'); note(659, 0.12, 0.16, 'triangle'); note(784, 0.24, 0.28, 'triangle'); },
    doux: function () { note(392, 0, 0.2, 'sine', 0.12); note(330, 0.16, 0.3, 'sine', 0.1); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, i === 5 ? 0.6 : 0.2, 'triangle', 0.17); }); }
  };

  /* ───────────── voix ───────────── */
  var voix = null;
  function choisirVoix() {
    try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; }
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(texte, force) {
    etat.lu = texte;
    if (!memo.son || !window.speechSynthesis || !texte || (etat.age !== '4' && !force)) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(texte.replace(/×/g, ' fois ').replace(/−/g, ' moins '));
      u.lang = 'fr-FR'; u.rate = 0.92; if (voix) u.voice = voix; speechSynthesis.speak(u);
    } catch (e) { /* pas de voix */ }
  }

  /* ───────────── confettis ───────────── */
  var fete = (function () {
    var c = $('fete'), x = c.getContext('2d'), ps = [], marche = false, COUL = ['#ff6b5e', '#ffc93c', '#3dbb7d', '#3aa7e8', '#b565c9', '#fffaf0'];
    function taille() { c.width = window.innerWidth; c.height = window.innerHeight; }
    function pas() {
      x.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.vie > 0 && p.y < c.height + 20; });
      ps.forEach(function (p) {
        p.vy += 0.25; p.x += p.vx; p.y += p.vy; p.r += p.vr; p.vie--;
        x.save(); x.translate(p.x, p.y); x.rotate(p.r); x.globalAlpha = Math.min(1, p.vie / 30); x.fillStyle = p.c; x.fillRect(-p.t / 2, -p.t / 3, p.t, p.t * 0.66); x.restore();
      });
      if (ps.length) requestAnimationFrame(pas); else { marche = false; x.clearRect(0, 0, c.width, c.height); }
    }
    return { gerbe: function (px, py, n) {
      if (calme) return;
      taille();
      for (var i = 0; i < n; i++) { var a = Math.random() * Math.PI * 2, v = 3 + Math.random() * 8; ps.push({ x: px, y: py, vx: Math.cos(a) * v, vy: Math.sin(a) * v - 6, r: Math.random() * 6, vr: (Math.random() - 0.5) * 0.4, t: 8 + Math.random() * 9, c: COUL[i % COUL.length], vie: 70 + Math.random() * 50 }); }
      if (!marche) { marche = true; requestAnimationFrame(pas); }
    } };
  })();

  /* ───────────── écrans ───────────── */
  function montrer(nom) {
    etat.ecran = nom; document.body.dataset.ecran = nom;
    ['accueil', 'ville', 'jeu'].forEach(function (k) { $(k).hidden = k !== nom; });
    $('bravo').hidden = true;
    $('maison').hidden = nom === 'accueil';
    $('maison').setAttribute('aria-label', nom === 'jeu' ? 'Revenir à la ville' : 'Revenir à l’accueil');
    $('progres').hidden = nom !== 'jeu';
    $('redire').hidden = nom === 'accueil' || !window.speechSynthesis;
  }
  function majSon() { $('son').setAttribute('aria-pressed', memo.son ? 'false' : 'true'); $('son').setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  function melanger(t) { var a = t.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }

  /* ───────────── l'accueil ───────────── */
  function accueil() {
    arreter(); montrer('accueil');
    if (!$('heros').firstChild) $('heros').innerHTML = A.svg('0 -30 520 470', A.heros(D.HEROS.map(function (h) { return [h[0], D.GENS[h[0]][h[1]]]; })));
  }

  /* ───────────── trois séries, et le niveau qui suit l'enfant (joueurs.js) ───────────── */
  var SERIES = ['4', '7', '9'], JR = window.Joueurs, avances = {}, loin = 0;
  var NIVEAUX = { '4': [3, 3.4, 3.8, 4.2, 4.6, 5, 5.4, 5.7], '7': [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.1, 8.4, 8.7], '9': [8.8, 9.3, 9.8, 10.2, 10.6, 11, 11.4, 11.8, 12.3, 12.8, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return D[a].every(function (m) { return memo[a].faits.indexOf(m.id) >= 0; }); }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && memo[9].faits.length > 0) ? '9' : p; }
  function dAvance(a) {   // les missions ouvertes d'avance à un enfant qui les sait sans doute
    if (!joueur()) return 0; var porte = a === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) avances[porte] = JR.avance(porte === '4' ? NIVEAUX['4'] : NIVEAUX['7'].concat(NIVEAUX['9']));
    return Math.max(0, Math.min(D[a].length - 1, (avances[porte] || 0) - (a === '9' ? D[7].length : 0)));
  }
  function majSeries() {
    var i = SERIES.indexOf(etat.age); loin = dAvance(etat.age); document.body.dataset.serie = etat.age; $('plusFacile').hidden = i < 1;
    $('plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || memo[9].faits.length > 0 || cran() >= 8.8);
  }

  /* ───────────── la ville et ses missions ───────────── */
  function ouverte(i) {
    var L = D[etat.age], f = memo[etat.age].faits;
    return etat.age === '4' || i <= loin || f.indexOf(L[i].id) >= 0 || f.indexOf(L[i - 1].id) >= 0;
  }
  function prochaine() { var L = D[etat.age], f = memo[etat.age].faits; for (var i = 0; i < L.length; i++) if (f.indexOf(L[i].id) < 0) return i; return -1; }
  var ETOILE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.5l2.9 6.2 6.6.8-4.9 4.6 1.3 6.6L12 17.4l-5.9 3.3 1.3-6.6L2.5 9.5l6.6-.8z"/></svg>';
  var CADENAS = '<svg viewBox="0 0 24 24" aria-hidden="true"><rect x="5" y="10.5" width="14" height="10" rx="2.5"/><path d="M8 10.5V8a4 4 0 0 1 8 0v2.5" fill="none"/></svg>';
  function ville() {
    arreter(); montrer('ville'); majSeries();
    var L = D[etat.age], f = memo[etat.age].faits, pro = prochaine();
    if (!$('plan').firstChild) $('plan').innerHTML = A.svg('0 0 1180 740', A.ville(D.PASSANTS.map(function (h) { return [h[0], D.GENS[h[0]][h[1]], h[2], h[3], h[4]]; })), 'plan').replace('<svg ', '<svg preserveAspectRatio="xMidYMid slice" ');
    var box = $('missions'); box.innerHTML = '';
    L.forEach(function (m, i) {
      var p = A.PLAN[m.lieu], fait = f.indexOf(m.id) >= 0, ouv = ouverte(i);
      var b = el('button', 'pin' + (fait ? ' fait' : '') + (!ouv ? ' ferme' : '') + (i === pro ? ' ici' : ''), '<b>' + (fait ? ETOILE : ouv ? (i + 1) : CADENAS) + '</b><span>' + (fait || !ouv ? (i + 1) + '. ' : '') + m.titre + '</span>');
      b.type = 'button';
      b.style.left = ((p[0] + 100 * p[2]) / 11.8) + '%'; b.style.top = ((p[1] + 138 * p[2]) / 7.4) + '%';
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + m.titre + (fait ? ' (réussie)' : !ouv ? ' (pas encore ouverte)' : ''));
      b.addEventListener('click', function () {
        if (!ouv) { son.doux(); mot('Termine d’abord la mission ' + i + ' : « ' + L[i - 1].titre + ' ».'); return; }
        son.clic(); lancer(i);
      });
      box.appendChild(b);
    });
    $('compte').innerHTML = ETOILE + ' ' + f.filter(function (id) { return L.some(function (m) { return m.id === id; }); }).length + ' / ' + L.length;
    $('panneauTitre').textContent = pro < 0 ? 'Toutes les missions sont réussies !' : 'Choisis une mission';
    $('mot').hidden = true;
    dire(pro < 0 ? 'Bravo ! Tu as réussi toutes les missions. Tu peux rejouer celle que tu veux.' : 'Touche une maison pour commencer une mission.');
  }
  function mot(texte) { var m = $('mot'); m.textContent = texte; m.hidden = false; dire(texte); plusTard(function () { m.hidden = true; }, 4200); }

  /* ───────────── une mission ───────────── */
  function lancer(i) {
    arreter(); etat.mi = i; etat.ti = 0; etat.fautes = 0; montrer('jeu');
    var m = D[etat.age][i], ol = $('progres'); ol.innerHTML = '';
    etat.tours = D.partie(m);   // les mêmes savoirs, mais pas tout à fait la même partie que la dernière fois
    etat.tours.forEach(function () { ol.appendChild(el('li')); });
    ol.hidden = etat.tours.length < 2;
    jouer();
  }
  var CONSEIL = { choix: 'Touche ta réponse.', habiller: 'Touche les habits qu’il lui faut.', ordre: 'Touche une carte : elle va à la première place libre.', calcul: 'Tape ta réponse, puis touche OK.', tri: 'Regarde la carte, puis touche le bon bac.' };
  function aide(texte, ton) { var a = $('aide'); a.textContent = texte; a.className = ton || ''; $('pied').className = (!texte ? '' : ton === 'conseil' ? 'conseil' : 'plein ' + (ton || '')) + ($('verifier').hidden ? '' : ' action'); }
  function verif(v) { $('verifier').hidden = !v; $('pied').classList.toggle('action', v); }
  function jouer() {
    arreter();
    var t = D.tour(etat.tours[etat.ti]);
    etat.tour = t; etat.erreurs = 0; etat.fini = false;
    [].forEach.call($('progres').children, function (li, k) { li.className = k < etat.ti ? 'fait' : k === etat.ti ? 'ici' : ''; });
    $('consigne').textContent = t.consigne.replace(/(\d) (?=(?:cm|km|m²|m|kg|g|€|%|h)(?![a-zà-ÿ]))/g, '$1\u00a0');   // « 5 m » ne se coupe pas en fin de ligne
    aide(CONSEIL[t.type], 'conseil');
    $('suivant').hidden = true; verif(false);
    var z = $('zone'), r = $('reponses'); r.innerHTML = ''; r.className = t.type; z.className = t.type;
    $('figure').className = '';
    var scene = t.type === 'habiller' ? 'x' : t.scene;
    z.classList.toggle('sans', !scene); z.classList.toggle('schema', /^f:/.test(scene || ''));
    $('etiquette').textContent = t.etiquette || (t.qui ? t.qui.prenom + ', ' + t.qui.nom : ''); $('etiquette').hidden = !$('etiquette').textContent;
    if (scene && scene !== 'x') $('figure').innerHTML = art(scene);
    ({ choix: choix, habiller: habiller, ordre: ordre, calcul: calcul, tri: tri })[t.type](t, r);
    // à 4 ans on ne lit pas : la voix nomme aussi chaque dessin, de gauche à droite, et le geste à faire
    etat.question = t.consigne;
    if (etat.age === '4') {
      if (t.type === 'choix') {
        var noms = [].map.call(r.children, function (b) { var o = t.options.filter(function (x) { return x.cle === b.dataset.cle; })[0]; return o.dit || o.nom; });
        etat.question += ' ' + noms.join(', ').replace(/, ([^,]*)$/, ', ou $1').replace(/^./, function (c) { return c.toUpperCase(); }) + ' ? Touche la bonne image.';
      } else etat.question += t.type === 'ordre' ? ' Touche d’abord l’image qui vient en premier.' : ' Touche les bons habits.';
    }
    dire(etat.question);
  }
  function reussi(texte) {
    etat.fini = true; son.juste(); aide(texte, 'oui'); etat.reponse = texte + (etat.ti < 2 || etat.ti === etat.tours.length - 1 ? ' Pour continuer, touche la flèche rouge.' : ''); dire(etat.reponse);
    $('figure').className = 'joie'; verif(false);
    var li = $('progres').children[etat.ti]; if (li) li.className = 'fait pop';
    var s = $('suivant'); s.hidden = false;
    var b = s.getBoundingClientRect(); fete.gerbe(b.left + b.width / 2, b.top, 26);
    try { s.focus({ preventScroll: true }); } catch (e) { /* vieux navigateur */ }
  }
  function rate(texte) { if (!etat.erreurs) etat.fautes++; etat.erreurs++; son.doux(); aide(texte, 'non'); dire(texte); $('figure').className = 'doute'; plusTard(function () { if (!etat.fini) $('figure').className = ''; }, 900); }

  /* un choix parmi trois ou quatre réponses */
  function choix(t, r) {
    if (t.mots) r.classList.add('mots');
    r.classList.add('n' + t.options.length);
    var boutons = [];
    melanger(t.options).forEach(function (o) {
      var b = el('button', 'option' + (o.art ? '' : ' texte'), (o.art ? art(o.art) : '') + (o.mot && !o.art ? '<span>' + o.mot + '</span>' : (etat.age !== '4' || o.legende) && o.nom ? '<span>' + o.nom + '</span>' : ''));
      b.type = 'button'; b.setAttribute('aria-label', o.nom || o.mot); b.dataset.cle = o.cle;
      b.addEventListener('click', function () {
        if (etat.fini || b.disabled) return;
        if (o.bon) { b.classList.add('bon'); boutons.forEach(function (x) { if (x !== b) x.disabled = true; }); reussi(t.bravo); return; }
        b.classList.add('non'); b.disabled = true;
        rate(o.aide + (etat.erreurs >= 1 ? ' Regarde bien : la bonne réponse brille.' : ' Essaie encore !'));
        if (etat.erreurs >= 2) boutons.forEach(function (x) { if (x.dataset.bon) x.classList.add('indice'); });
      });
      if (o.bon) b.dataset.bon = '1';
      boutons.push(b); r.appendChild(b);
    });
  }

  /* habiller quelqu'un pour son travail */
  function habiller(t, r) {
    var porte = { chapeau: false, haut: false, gants: false, pieds: false }, reste = t.items.filter(function (x) { return x.bon; }).length;
    function dessiner() { $('figure').innerHTML = A.svg('-4 -6 128 196', A.perso(t.qui.cle, D.GENS[t.qui.cle][t.qui.genre], porte)); }
    dessiner();
    r.classList.add('n' + t.items.length);
    melanger(t.items).forEach(function (o) {
      var b = el('button', 'option', art(o.art) + (etat.age !== '4' ? '<span>' + o.nom + '</span>' : ''));
      b.type = 'button'; b.setAttribute('aria-label', o.nom); b.dataset.cle = o.cle; if (o.bon) b.dataset.bon = '1';
      b.addEventListener('click', function () {
        if (etat.fini || b.disabled) return;
        b.disabled = true;
        if (!o.bon) { b.classList.add('non'); rate(o.aide + ' Cherche ce qui protège ' + t.qui.prenom + ' pour ' + t.pour + '.'); return; }
        b.classList.add('mis'); porte[o.partie] = true; dessiner(); reste--;
        if (reste) { son.pose(); aide(o.aide, 'oui'); dire(o.aide); $('figure').className = 'joie'; plusTard(function () { if (!etat.fini) $('figure').className = ''; }, 700); }
        else reussi(o.aide + ' ' + t.bravo);
      });
      r.appendChild(b);
    });
  }

  /* remettre des étapes dans l'ordre : on touche une carte, elle va à la première place libre */
  function ordre(t, r) {
    var n = t.etapes.length, places = [], fixe = [], tas, rail = el('div', 'rail'), pile = el('div', 'tas');
    for (var i = 0; i < n; i++) { places.push(-1); fixe.push(false); }
    do { tas = melanger(t.etapes.map(function (_, k) { return k; })); } while (tas.every(function (k, j) { return k === j; }));
    r.classList.add('n' + n); r.appendChild(rail); r.appendChild(pile);
    function carte(k) { return art(t.etapes[k].art) + '<span>' + t.etapes[k].mot + '</span>'; }
    function dessiner() {
      rail.innerHTML = ''; pile.innerHTML = '';
      places.forEach(function (k, p) {
        var b = el('button', 'place' + (k >= 0 ? ' pleine' : '') + (fixe[p] ? ' fixe' : ''), '<i>' + (p + 1) + '</i>' + (k >= 0 ? carte(k) : ''));
        b.type = 'button'; b.disabled = k < 0 || fixe[p] || etat.fini;
        b.setAttribute('aria-label', 'Place ' + (p + 1) + (k >= 0 ? ' : ' + t.etapes[k].mot : ' : vide')); if (k >= 0) b.dataset.carte = k;
        b.addEventListener('click', function () { if (etat.fini || fixe[p] || places[p] < 0) return; tas.push(places[p]); places[p] = -1; son.clic(); verif(false); if ($('aide').className === 'conseil') aide(CONSEIL.ordre, 'conseil'); dessiner(); });
        rail.appendChild(b);
      });
      tas.forEach(function (k) {
        var b = el('button', 'carte', carte(k)); b.type = 'button'; b.dataset.carte = k; b.setAttribute('aria-label', t.etapes[k].mot);
        b.addEventListener('click', function () {
          if (etat.fini) return;
          var p = places.indexOf(-1); if (p < 0) return;
          places[p] = k; tas.splice(tas.indexOf(k), 1); son.pose(); dessiner();
          if (etat.age === '4') dire(t.etapes[k].mot);
          if (places.indexOf(-1) < 0) { if (etat.age === '4') plusTard(verifier, 1400); else { verif(true); aide('Toutes les cartes sont posées. Touche une carte pour la reprendre, ou « Vérifier ».', 'conseil'); } }
        });
        pile.appendChild(b);
      });
      if (!tas.length && !etat.fini) pile.appendChild(el('p', 'vide', etat.age === '4' ? '' : 'Tout est posé !'));
    }
    function verifier() {
      if (etat.fini || places.indexOf(-1) >= 0) return;
      var faux = -1;
      places.forEach(function (k, p) { if (k === p) fixe[p] = true; else { if (faux < 0) faux = p; tas.push(k); places[p] = -1; } });
      verif(false);
      if (faux < 0) { etat.fini = true; dessiner(); reussi('Oui ! ' + t.bravo); return; }
      dessiner();
      rate('Presque ! Regarde la place numéro ' + (faux + 1) + '. ' + t.etapes[faux].car + (fixe.some(Boolean) ? ' Les cartes bien placées restent en vert.' : ''));
    }
    $('verifier').onclick = function () { son.clic(); verifier(); };
    dessiner();
  }

  /* chaque carte dans son bac : l'explication de la carte rangée reste sous les yeux pendant la suivante */
  function tri(t, r) {
    var k = 0, bacs = [];
    r.classList.add('mots');
    function carte() { var c = t.cartes[k]; $('figure').innerHTML = art(c.art); $('etiquette').textContent = c.mot; $('etiquette').hidden = false; r.dataset.bon = c.bac; compte.textContent = (k + 1) + ' / ' + t.cartes.length; }
    var compte = el('p', 'compteur');
    t.bacs.forEach(function (o) {
      var b = el('button', 'option texte bac', '<span>' + o.nom + '</span>'); b.type = 'button'; b.dataset.bac = o.id;
      b.addEventListener('click', function () {
        if (etat.fini || b.disabled) return;
        var c = t.cartes[k];
        if (o.id !== c.bac) { b.classList.add('non'); b.disabled = true; rate(c.car + ' Alors, dans quel bac ?'); return; }
        bacs.forEach(function (x) { x.disabled = false; x.classList.remove('non'); });
        k++;
        if (k < t.cartes.length) { son.pose(); aide(c.mot + ' : oui ! ' + c.car, 'oui'); carte(); return; }
        bacs.forEach(function (x) { x.disabled = true; }); b.classList.add('bon'); compte.textContent = '✓'; reussi(t.bravo);
      });
      bacs.push(b); r.appendChild(b);
    });
    r.appendChild(compte); carte();
  }

  /* un petit problème : on tape la réponse au clavier */
  function calcul(t, r) {
    var saisie = '', ecran = el('output', 'ecran', '?'), pave = el('div', 'pave');
    ecran.setAttribute('aria-label', 'Ta réponse'); r.appendChild(ecran); r.appendChild(pave);
    function maj() { ecran.textContent = saisie || '?'; ecran.classList.toggle('vide', !saisie); }
    function valider() {
      if (etat.fini || !saisie) return;
      if (Number(saisie) === t.rep) { ecran.classList.add('bon'); reussi('Oui ! ' + t.bravo); return; }
      var a = t.aides[Math.min(etat.erreurs, t.aides.length - 1)];
      rate((etat.erreurs ? '' : 'Pas tout à fait. ') + a); saisie = ''; maj();
    }
    ['1', '2', '3', '4', '5', '6', '7', '8', '9', 'eff', '0', 'ok'].forEach(function (k) {
      var b = el('button', 'touche' + (k === 'ok' ? ' ok' : k === 'eff' ? ' eff' : ''), k === 'ok' ? 'OK' : k === 'eff' ? '←' : k); b.type = 'button'; b.dataset.touche = k;
      b.setAttribute('aria-label', k === 'ok' ? 'Valider' : k === 'eff' ? 'Effacer' : k);
      b.addEventListener('click', function () {
        if (etat.fini) return;
        if (k === 'ok') { valider(); return; }
        son.clic();
        if (k === 'eff') saisie = saisie.slice(0, -1); else if (saisie.length < 4) saisie = (saisie === '0' ? '' : saisie) + k;
        maj();
      });
      pave.appendChild(b);
    });
    etat.clavier = function (ev) {
      if (/^[0-9]$/.test(ev.key)) pave.querySelector('[data-touche="' + ev.key + '"]').click();
      else if (ev.key === 'Backspace') pave.querySelector('[data-touche="eff"]').click();
      else if (ev.key === 'Enter' && !etat.fini) { ev.preventDefault(); valider(); }
    };
    maj();
  }

  /* ───────────── fin d'un tour, fin d'une mission ───────────── */
  function suite() {
    var m = D[etat.age][etat.mi];
    son.clic(); etat.clavier = null;
    if (etat.ti + 1 < etat.tours.length) { etat.ti++; jouer(); return; }
    finMission(m);
  }
  function finMission(m) {
    arreter();
    var L = D[etat.age], f = memo[etat.age].faits, deja = f.indexOf(m.id) >= 0;
    if (!deja) { if (joueur()) JR.resultat(etat.fautes <= 1); f.push(m.id); garder(); }
    // un paquet de cartes par mission réussie, une seule fois : la raison l'empêche d'être donné deux fois
    var adresse = '';
    try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(etat.age === '4' ? '4' : '7', 'metiers-' + etat.age + '-' + m.id) || ''; } catch (e) { adresse = ''; }
    var p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    var pro = prochaine(), tout = pro < 0;
    $('bravoSur').textContent = tout ? 'Toutes les missions sont réussies !' : 'Mission réussie !';
    $('bravoTitre').textContent = tout ? 'Bravo, la ville te dit merci !' : m.titre;
    $('bravoTexte').textContent = tout ? (etat.age === '4' ? 'Tu connais les outils, les lieux et les habits de tous les métiers.' : etat.age === '9' ? 'Des engrenages aux comptes du fournil, tu as réfléchi comme un grand professionnel.' : 'Tu sais qui fait quoi, dans quel ordre, et pourquoi chacun a besoin des autres.')
      : (adresse ? 'Tu gagnes un paquet de cartes. ' : '') + 'Encore ' + (L.length - memo[etat.age].faits.filter(function (id) { return L.some(function (x) { return x.id === id; }); }).length) + ' à réussir.';
    $('etoiles').innerHTML = L.map(function (x) { return '<li class="' + (f.indexOf(x.id) >= 0 ? 'fait' : '') + (x.id === m.id ? ' nouvelle' : '') + '">' + ETOILE + '</li>'; }).join('');
    var gens = tout ? D.HEROS : [D.PASSANTS[etat.mi % 4], D.PASSANTS[(etat.mi + 1) % 4]];
    $('bravoArt').innerHTML = gens.map(function (h) { return art('p:' + h[0] + ':' + h[1]); }).join('');
    $('encore').hidden = tout; $('encore').textContent = 'Mission suivante';
    $('bravo').hidden = false; document.body.dataset.ecran = 'bravo';
    if (tout) son.fanfare(); else son.juste();
    fete.gerbe(window.innerWidth * 0.3, window.innerHeight * 0.45, tout ? 70 : 36); fete.gerbe(window.innerWidth * 0.7, window.innerHeight * 0.45, tout ? 70 : 36);
    dire((tout ? 'Bravo ! Tu as réussi toutes les missions. La ville te dit merci !' : 'Mission réussie !') + (adresse ? ' Tu gagnes un paquet de cartes : touche « Ouvrir », le grand bouton jaune.' : '')
      + (tout ? ' Touche le bouton blanc pour revenir à la ville.' : ' Touche le bouton vert pour la mission suivante.'));
    $('redireBravo').hidden = !window.speechSynthesis;
    try { (tout ? $('versVille') : $('encore')).focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }

  /* ───────────── branchements ───────────── */
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { etat.age = choisirPorte(b.dataset.age); audio(); son.clic(); ville(); }); });
  [['plusFacile', -1], ['plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (s) { etat.age = s; son.clic(); ville(); $('ville').scrollTop = 0; } }); });
  $('maison').addEventListener('click', function () { son.clic(); etat.clavier = null; if (etat.ecran === 'jeu') ville(); else accueil(); });
  $('suivant').addEventListener('click', suite);
  $('encore').addEventListener('click', function () { var p = prochaine(); son.clic(); if (p >= 0 && ouverte(p)) lancer(p); else ville(); });
  $('versVille').addEventListener('click', function () { son.clic(); ville(); });
  $('redire').addEventListener('click', function () { var a = $('aide'); dire(etat.ecran === 'jeu' ? (etat.age !== '4' ? (a.textContent && a.className !== 'conseil' ? a.textContent : $('consigne').textContent) : etat.fini ? etat.reponse : (a.className === 'non' ? a.textContent + ' ' : '') + etat.question) : etat.lu, true); });
  $('redireBravo').addEventListener('click', function () { dire(etat.lu, true); });
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (!memo.son) taire(); else son.clic(); });
  document.addEventListener('keydown', function (ev) { if (etat.ecran === 'jeu' && etat.clavier && $('bravo').hidden) etat.clavier(ev); });
  window.addEventListener('pagehide', taire);
  // les animations de décor se figent quand l'onglet est caché, ou après 30 secondes sans toucher l'écran
  var repos = 0;
  function actif() { document.body.classList.remove('repos'); clearTimeout(repos); repos = setTimeout(function () { document.body.classList.add('repos'); }, 30000); }
  ['pointerdown', 'keydown'].forEach(function (ev) { window.addEventListener(ev, actif, { passive: true }); }); actif();
  document.addEventListener('visibilitychange', function () { document.body.classList.toggle('cache', document.hidden); if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  // pour les essais automatiques : où en est-on, et quelle est la bonne réponse d'un calcul
  window.Metiers = { etat: function () { var t = etat.tour; return { ecran: document.body.dataset.ecran, age: +etat.age, mission: etat.mi, tour: etat.ti, tours: etat.tours ? etat.tours.length : 0, type: t && t.type, rep: t && t.rep, fini: etat.fini, erreurs: etat.erreurs }; } };
  majSon(); accueil();
})();
