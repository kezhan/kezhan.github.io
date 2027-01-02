// Le jardin des énigmes : le déroulement (écrans, progression, sons, voix, fête). Les casse-tête eux-mêmes sont dans
// casse-tetes.js, leurs générateurs et solveurs dans logique.js. Aucune donnée ne quitte l'appareil : seule la
// progression est gardée dans localStorage.
(function () {
  'use strict';
  var L = window.Logique, D = window.Dessin, N = window.Niveaux;
  function $(id) { return document.getElementById(id); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html !== undefined) e.innerHTML = html; return e; }
  var reduit = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  // ---------- mémoire ----------
  var CLE = 'jardin-enigmes', memo = { son: true, 4: { faits: [] }, 7: { faits: [] } };
  // On ne garde d'une sauvegarde que ce qui a un sens : des numéros de parterres qui existent, chacun une fois.
  function propre(l, nb) { var vus = {}, r = []; if (!Array.isArray(l)) return r; l.forEach(function (x) { if (typeof x === 'number' && x % 1 === 0 && x >= 0 && x < nb && !vus[x]) { vus[x] = 1; r.push(x); } }); return r; }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') { memo.son = lu.son !== false; [4, 7].forEach(function (a) { memo[a].faits = propre(lu[a] && lu[a].faits, N[a].length + (a === 7 ? N.grands.length : 0)); }); }
  } catch (e) { /* pas de mémoire, ou mémoire abîmée : on joue quand même */ }
  // l'âge exact du joueur, quand il y en a un : son cran choisit le départ, l'aide des tout-petits et l'ouverture des grandes énigmes
  var JR = window.Joueurs, GRANDS = N[7].length;
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'maths');      // the common style: letters, sizes and inks follow the age
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  // Les allées : chaque allée terminée donne un paquet de cartes (une seule fois).
  var ALLEES = { 4: [4, 4, 4], 7: [5, 5, 4] };
  var etat = { age: null, niv: 0, manche: 0, erreurs: 0, mod: null, fini: false, texte: '', verrou: 0, replants: 0 };
  var petits = null, tous = N[7].concat(N.grands), avance = 0, auLoin = false;     // avance : parterres ouverts d'avance ; auLoin : on regarde les grandes énigmes
  function grandes() { return etat.age === '7' && !!joueur() && (cran() >= 8.8 || memo[7].faits.some(function (i) { return i >= GRANDS; }) || memo[7].faits.length >= GRANDS); }
  function liste() {
    if (etat.age === '4' && joueur() && cran() < 4) return petits || (petits = N[4].map(N.petit));
    return grandes() ? tous : N[etat.age];
  }
  function allees() { return ALLEES[etat.age].concat(grandes() ? [5, 5] : []); }
  function suite() { var i, p = -1, f = faits(), nb = liste().length; for (i = 0; i < nb; i++) if (f.indexOf(i) < 0 && (p < 0 || p < avance && i >= avance)) p = i; return p; }
  function faits() { return memo[etat.age].faits; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  // ---------- sons (Web Audio, rien à télécharger) ----------
  var son = (function () {
    var ac = null;
    function audio() {
      if (!memo.son) return null;
      if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
      if (ac.state === 'suspended') { try { ac.resume(); } catch (e) { /* rien */ } }
      return ac;
    }
    function note(f, d, o) {
      var a = audio(); if (!a) return; o = o || {};
      var t = a.currentTime + (o.quand || 0), osc = a.createOscillator(), g = a.createGain();
      osc.type = o.type || 'sine'; osc.frequency.setValueAtTime(f, t); if (o.vers) osc.frequency.exponentialRampToValueAtTime(o.vers, t + d);
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(o.vol || 0.13, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      osc.connect(g); g.connect(a.destination); osc.start(t); osc.stop(t + d + 0.05);
    }
    return {
      reveil: audio,
      dors: function () { if (ac && ac.state === 'running') { try { ac.suspend(); } catch (e) { /* rien */ } } },
      clic: function () { note(660, 0.06, { type: 'triangle', vol: 0.07 }); },
      prend: function () { note(520, 0.08, { vers: 700, vol: 0.08 }); },
      pose: function () { note(392, 0.1, { type: 'triangle', vol: 0.13 }); note(784, 0.16, { quand: 0.06, vol: 0.09 }); },
      ote: function () { note(500, 0.1, { vers: 330, vol: 0.07 }); },
      pas: function (i) { note(440 + (i % 5) * 40, 0.05, { type: 'triangle', vol: 0.06 }); },
      toc: function () { note(170, 0.09, { type: 'triangle', vers: 110, vol: 0.14 }); },
      oups: function () { note(440, 0.16, { vers: 392, type: 'triangle', vol: 0.1 }); note(330, 0.24, { quand: 0.15, vers: 311, type: 'triangle', vol: 0.1 }); },
      cle: function () { [988, 1319, 1568].forEach(function (f, i) { note(f, 0.14, { quand: i * 0.07, vol: 0.09 }); }); },
      porte: function () { note(220, 0.25, { vers: 330, type: 'sawtooth', vol: 0.04 }); note(660, 0.12, { quand: 0.2, vol: 0.08 }); },
      balance: function () { note(300, 0.5, { vers: 200, type: 'sine', vol: 0.08 }); },
      manche: function () { [523, 659, 784].forEach(function (f, i) { note(f, 0.2, { quand: i * 0.09, vol: 0.12, type: 'triangle' }); }); },
      bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.3, { quand: i * 0.11, vol: 0.12, type: 'triangle' }); }); note(1568, 0.6, { quand: 0.6, vol: 0.07 }); },
      fanfare: function () { [392, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, 0.26, { quand: i * 0.16, vol: 0.12, type: 'triangle' }); note(f / 2, 0.26, { quand: i * 0.16, vol: 0.06 }); }); }
    };
  })();

  // ---------- la voix ----------
  var voix = null;
  function choisirVoix() {
    try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; }
  }
  // « suite » : la phrase attend la fin de celle qui est en train d'être dite, au lieu de la couper
  function parler(texte, suite) {
    if (!memo.son || !window.speechSynthesis || !texte) return;
    try {
      if (!suite) speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(prononcer(texte)); u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : le texte reste affiché */ }
  }
  // les signes que la voix lit mal ou pas du tout
  function prononcer(t) { return t.replace(/✓/g, 'signe oui').replace(/✗/g, 'croix').replace(/\u2212/g, ' moins ').replace(/\+/g, ' plus ').replace(/×/g, ' fois ').replace(/=/g, ' égale ').replace(/[«»]/g, ' ').replace(/ {2,}/g, ' '); }
  // fait f quand la voix s'est tue (sept secondes d'attente au plus)
  function ensuite(f) {
    var fin = Date.now() + 7000;
    (function voir() { var parle = false; try { parle = memo.son && window.speechSynthesis && speechSynthesis.speaking; } catch (e) { /* rien */ } if (parle && Date.now() < fin) apres(200, voir); else f(); })();
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  // ---------- typographie française : espaces insécables avant ? ! ; : et dans les guillemets ----------
  function typo(s) { return String(s).replace(/ ([?!;])/g, '\u202F$1').replace(/ :/g, '\u00A0:').replace(/« /g, '«\u00A0').replace(/ »/g, '\u00A0»'); }

  // ---------- minuteries (annulées quand on quitte un casse-tête) ----------
  var minuteries = [];
  function apres(ms, f) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, reduit ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }
  function annuler() { minuteries.forEach(clearTimeout); minuteries = []; }

  // ---------- la fête : des pétales qui volent ----------
  function petales(nb) {
    if (reduit) return;
    var boite = $('fete'), cs = ['#f59bb5', '#ffc83d', '#fff', '#9a7bd1', '#f2644e', '#7cc66a'], i;
    for (i = 0; i < nb; i++) {
      var p = el('i');
      p.style.cssText = 'left:' + (5 + Math.random() * 90) + '%;background:' + cs[i % cs.length] + ';--x:' + (Math.random() * 240 - 120) + 'px;--r:' + (Math.random() * 720 - 360) + 'deg;animation-delay:' + (Math.random() * 0.5) + 's;animation-duration:' + (1.8 + Math.random() * 1.4) + 's';
      boite.appendChild(p);
    }
    setTimeout(function () { boite.innerHTML = ''; }, 3800);
  }

  // ---------- les écrans ----------
  // Juste après un changement d'écran ou l'arrivée d'une énigme, les touchers sont ignorés un instant : un double toucher
  // sur « Suivant » ou sur une réponse ne doit pas répondre au hasard à ce qui vient d'apparaître sous le doigt.
  var gel = 0, GEL = 380;
  var gelMax = 0;
  function geler() { gel = Date.now() + GEL; gelMax = Date.now() + 1500; }
  // un enfant qui tambourine au même endroit : tant que les touchers s'enchaînent, on continue de les ignorer (1,5 s au plus)
  document.addEventListener('click', function (ev) { var t = Date.now(); if (t < gel) { ev.stopPropagation(); ev.preventDefault(); gel = Math.min(Math.max(gel, t + 300), gelMax); } }, true);
  function montrer(ecran) {
    geler();
    document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu', 'bravo', 'final'].forEach(function (id) { $(id).hidden = id !== ecran && !(id === 'jeu' && ecran === 'bravo'); });
    $('maison').hidden = ecran === 'accueil' || ecran === 'carte';
    var enJeu = ecran === 'jeu' || ecran === 'bravo';
    $('nomNiv').hidden = !enJeu; $('redire').hidden = !window.speechSynthesis;
    $('manches').hidden = !enJeu || (liste()[etat.niv].manches || 1) < 2;
  }
  function quitter(voixContinue) {
    annuler(); if (!voixContinue) taire(); lacher(); if (etat.mod && etat.mod.detruire) etat.mod.detruire(); etat.mod = null; pose.config = null; pose.choisi = null; surligne = [];
    $('zone').innerHTML = ''; $('pieces').innerHTML = ''; $('outil').innerHTML = ''; $('jeu').style.paddingBottom = '';
  }

  var ACCUEIL = 'Le jardin des énigmes. Tu as quatre ans ? Touche le lapin. Tu as sept ans ? Touche le renard.';
  function accueil() { clearTimeout(guet); quitter(); etat.age = null; delete document.body.dataset.age; etat.dit = ACCUEIL; montrer('accueil'); }
  function fleurDe(i) { return ['marguerite', 'tulipe', 'tournesol', 'violette'][i % 4]; }
  function carte(page) {
    clearTimeout(guet); quitter(); montrer('carte');
    var boite = $('allees'), k = 0, f = faits(), prochain, deux = grandes();
    boite.innerHTML = '';
    avance = joueur() ? JR.avance(N.ages[etat.age].slice(0, liste().length)) : 0; prochain = suite();
    auLoin = deux && (typeof page === 'boolean' ? page : prochain >= GRANDS);
    $('autrePage').hidden = !deux; $('autrePage').textContent = auLoin ? 'Premières énigmes' : 'Grandes énigmes';
    allees().forEach(function (nb, a) {
      if (deux && auLoin !== a >= ALLEES[7].length) { k += nb; return; }
      var rang = el('ol', 'allee'), complet = true, j;
      for (j = 0; j < nb; j++, k++) {
        var li = el('li'), b = el('button', 'plant'), fait = f.indexOf(k) >= 0;
        b.type = 'button'; b.dataset.i = k; b.disabled = !ouvert(k);
        b.setAttribute('aria-label', 'Parterre ' + (k + 1) + ' : ' + liste()[k].nom + (fait ? ' (fleuri)' : b.disabled ? ' (pas encore ouvert)' : ''));
        if (fait) { b.classList.add('fait'); b.innerHTML = '<span class="pousse">' + D.fleur(fleurDe(k)) + '</span><b>' + (k + 1) + '</b>'; }
        else { complet = false; b.innerHTML = '<b>' + (k + 1) + '</b>'; if (k === prochain) b.classList.add('ici'); }
        li.appendChild(b); rang.appendChild(li);
      }
      var cadeau = el('li', 'cadeau' + (complet ? ' gagne' : ''), '<span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span>');
      cadeau.setAttribute('aria-label', complet ? 'Paquet de cartes gagné' : 'Un paquet de cartes au bout de l’allée');
      rang.appendChild(cadeau); boite.appendChild(rang);
    });
    var reste = liste().length - f.length;
    $('carteTexte').textContent = etat.age === '4' ? '' : typo(reste ? 'Encore ' + reste + ' parterre' + (reste > 1 ? 's' : '') + ' à faire fleurir. Un paquet de cartes t’attend au bout de chaque allée.' : 'Tout est fleuri ! Tu peux rejouer : les énigmes changent à chaque fois.');
    etat.dit = etat.age !== '4' ? $('carteTexte').textContent : reste ? 'Touche le parterre numéro ' + (prochain + 1) + (reduit ? ' !' : ', celui qui bouge !') : 'Tout le jardin a fleuri ! Touche un parterre pour rejouer.';
    if (etat.age === '4') parler(etat.dit);
  }

  // ---------- la bulle de Lili ----------
  // « suite » : à voix haute, la phrase vient après celle qui est en train d'être dite
  function bulle(texte, mode, suite) {
    var c = $('consigne'), b = $('bulle');
    // réécouter après une aide redonne aussi la consigne
    if (!mode) etat.consigne = texte;
    etat.texte = texte; etat.dit = mode === 'aide' && !etat.fini && etat.consigne ? etat.consigne + ' ' + texte : texte; c.textContent = typo(texte); b.dataset.mode = mode || ''; b.scrollTop = 0; c.scrollTop = 0;
    b.classList.remove('hop'); void b.offsetWidth; b.classList.add('hop');
    if (etat.age === '4') parler(texte, suite);
    ajuster(); if (window.requestAnimationFrame) requestAnimationFrame(ajuster);   // la bulle a pu changer de hauteur
  }
  // Un texte long : on réduit un peu les lettres plutôt que de faire défiler la bulle (jamais en dessous de 12,5 px).
  function tasser() {
    var c = $('consigne'), b = $('bulle'), t, n = 0; c.style.fontSize = '';
    t = parseFloat(getComputedStyle(c).fontSize) || 16;
    while (n++ < 12 && t > 12.5 && (c.scrollHeight > c.clientHeight + 1 || b.scrollHeight > b.clientHeight + 1)) { t = Math.max(12.5, t - 0.5); c.style.fontSize = t + 'px'; }
  }
  var surligne = [];
  function montre(els, cls) { (els.length === undefined ? [els] : Array.prototype.slice.call(els)).forEach(function (e) { if (!e) return; e.classList.add(cls || 'montre'); surligne.push([e, cls || 'montre']); }); }
  function calme() { surligne.forEach(function (s) { s[0].classList.remove(s[1]); }); surligne = []; }

  // ---------- prendre et poser : toucher une pièce puis une case (ou l'inverse), ou faire glisser ----------
  var pose = { config: null, choisi: null, glisse: null, vientDeGlisser: 0 };
  function choisir(e) { if (pose.choisi) pose.choisi.classList.remove('choisi'); pose.choisi = e || null; if (e) e.classList.add('choisi'); }
  function poser(piece, cible) { var c = pose.config; if (!c || etat.fini || Date.now() < etat.verrou) return; calme(); c.poser(piece, cible); }
  $('jeu').addEventListener('click', function (ev) {
    var c = pose.config; if (!c || etat.fini || Date.now() - pose.vientDeGlisser < 80 || Date.now() < etat.verrou) return;
    var piece = ev.target.closest('.piece'), cible = ev.target.closest('.cible');
    if (piece && !piece.disabled) {
      son.reveil();
      if (pose.choisi && pose.choisi.classList.contains('cible')) { var k = pose.choisi; choisir(null); poser(piece, k); }
      else if (c.direct) poser(piece, null);
      else if (pose.choisi === piece) choisir(null);
      else { choisir(piece); son.prend(); }
    } else if (cible) {
      if (pose.choisi && pose.choisi.classList.contains('piece')) { var p = pose.choisi; if (!c.garde) choisir(null); poser(p, cible); }
      else if (c.toucher && c.toucher(cible)) { /* la case a réagi toute seule */ }
      else if (pose.choisi === cible) choisir(null);
      else if (!c.sansChoixCase) { choisir(cible); son.prend(); }
    }
  });
  $('jeu').addEventListener('pointerdown', function (ev) {
    var c = pose.config; if (!c || c.direct || etat.fini || ev.button > 0 || pose.glisse || ev.isPrimary === false) return;   // un seul doigt fait glisser
    var piece = ev.target.closest('.piece'); if (!piece || piece.disabled) return;
    pose.glisse = { piece: piece, x: ev.clientX, y: ev.clientY, id: ev.pointerId, fantome: null };
  });
  window.addEventListener('pointermove', function (ev) {
    var g = pose.glisse; if (!g || ev.pointerId !== g.id) return;
    var dx = ev.clientX - g.x, dy = ev.clientY - g.y;
    if (!g.fantome) {
      if (dx * dx + dy * dy < 100) return;
      var r = g.piece.getBoundingClientRect();
      g.fantome = g.piece.cloneNode(true); g.fantome.classList.add('fantome'); g.fantome.classList.remove('choisi');
      g.fantome.style.cssText = 'left:' + r.left + 'px;top:' + r.top + 'px;width:' + r.width + 'px;height:' + r.height + 'px';
      document.body.appendChild(g.fantome); g.piece.classList.add('partie'); son.prend();
    }
    g.fantome.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.12)';
  });
  function finGlisse(ev) {
    var g = pose.glisse; if (!g || (ev.pointerId !== undefined && ev.pointerId !== g.id)) return;
    pose.glisse = null;
    if (!g.fantome) return;
    g.fantome.remove(); g.piece.classList.remove('partie'); pose.vientDeGlisser = Date.now();
    var sous = document.elementFromPoint(ev.clientX, ev.clientY), cible = sous && sous.closest('.cible');
    if (cible && ev.type !== 'pointercancel') { choisir(null); poser(g.piece, cible); }
  }
  window.addEventListener('pointerup', finGlisse); window.addEventListener('pointercancel', finGlisse);
  // on lâche tout (changement d'écran, fenêtre qui perd la main) : pas de pièce fantôme oubliée à l'écran
  function lacher() {
    var g = pose.glisse; pose.glisse = null; if (g && g.fantome) { g.fantome.remove(); g.piece.classList.remove('partie'); }
    Array.prototype.forEach.call(document.querySelectorAll('.fantome'), function (e) { e.remove(); });
  }
  window.addEventListener('blur', lacher);
  // Pendant qu'on fait glisser une pièce (ou le doigt dans le labyrinthe), la page ne doit pas partir avec le doigt. On le dit
  // ici plutôt qu'avec « touch-action: none » : avec lui, Chrome ignore le toucher qui suit un glisser lâché en plein élan.
  document.addEventListener('touchmove', function (ev) {
    if ((pose.glisse || (ev.target.closest && ev.target.closest('.labyrinthe'))) && ev.cancelable) ev.preventDefault();
  }, { passive: false });

  // ---------- la mise à l'échelle : chaque casse-tête dit combien de « cases » il lui faut ----------
  var mesure = null;
  function ajuster() {
    var z = $('zone'); if (!mesure || $('jeu').hidden) return;
    if (document.body.dataset.ecran === 'jeu') tasser();
    var W = z.clientWidth, H = z.clientHeight, m = typeof mesure === 'function' ? mesure(W, H) : mesure;
    var serre = window.innerHeight <= 520 || window.innerWidth <= 640;
    // m.cadre : le casse-tête est dans un cadre de bois, dont l'épaisseur dépend de la taille de l'écran (voir style.css)
    var mx = m.mx || 0, my = m.my || 0;
    if (m.cadre) { mx = (serre ? 30 : 48) + (m.cols - 1) * (serre ? 4 : 6) + (m.regions ? (serre ? 9 : 14) : 0); my = (serre ? 30 : 48) + (m.rows - 1) * (serre ? 4 : 6) + (m.regions ? (serre ? 9 : 14) : 0); }
    var c = Math.floor(Math.min((W - mx) / m.cols, (H - my) / m.rows, m.max || 110));
    z.style.setProperty('--c', Math.max(c, 20) + 'px');
    if (document.body.dataset.ecran !== 'jeu') return;   // sous le carton de bravo, il n'y a plus de pièces à ranger
    // les pièces : sur une ligne si elles y tiennent à 44 px au moins, sinon sur deux ou trois
    var pl = $('pieces'), nbp = m.pieces || pl.children.length || 1, st = getComputedStyle(pl), gap = parseFloat(st.columnGap) || 8;
    var utile = pl.clientWidth - parseFloat(st.paddingLeft) - parseFloat(st.paddingRight), pmax = window.innerHeight <= 520 ? 58 : m.pmax || 84, p = 44, lignes, k;
    for (lignes = 1; lignes <= 3; lignes++) { k = m.parLigne || Math.ceil(nbp / lignes); p = Math.floor((utile - (k - 1) * gap) / k) - 1; if (p >= 44 || m.parLigne) break; }
    pl.style.setProperty('--p', Math.max(44, Math.min(pmax, p)) + 'px');
    if (etat.mod && etat.mod.ajuste) etat.mod.ajuste(W, H);
  }
  // Le carton de bravo : en bas de l'écran, et le casse-tête terminé remonte au-dessus de lui (téléphone couché : le carton
  // est dans la colonne de droite, voir style.css).
  function placerBravo() {
    var j = $('jeu'), c = $('bravo'); j.style.paddingBottom = '';
    if (document.body.dataset.ecran === 'bravo' && !(window.innerHeight <= 520 && window.innerWidth > window.innerHeight)) j.style.paddingBottom = Math.max(0, window.innerHeight - c.offsetTop + 44) + 'px';
    ajuster();
  }
  window.addEventListener('resize', placerBravo);

  // ---------- le déroulement d'un parterre ----------
  // Combien d'erreurs avant de replanter : assez pour apprendre de l'explication, trop peu pour réussir en tapant au hasard.
  function budget(niv) { var b = niv.type === 'grille' ? (etat.age === '4' && niv.trous <= 5 ? 1 : 2) : niv.type === 'tableau' ? 1 : 0; return Math.max(0, b - Math.min(1, etat.replants)); }
  var VERROU = 1300;   // après une erreur, le temps d'écouter Lili : les touches au hasard ne servent à rien
  var ctx = {
    L: L, D: D, el: el, son: son, typo: typo, apres: apres, montre: montre, calme: calme, reduit: reduit, parler: parler,
    zone: $('zone'), pieces: $('pieces'), outil: $('outil'),
    bulle: bulle,
    note: function (texte) { bulle(texte, 'aide'); },
    poseur: function (config) { pose.config = config; choisir(null); },
    choisir: choisir,
    mesure: function (m) { mesure = m; ajuster(); },
    ajuster: ajuster,
    portrait: function () { var z = $('zone'); return z.clientHeight > z.clientWidth * 1.05; },
    // Une erreur : Lili explique. Au-delà du nombre permis, on plante un nouveau casse-tête (pas moyen de réussir en tapant au hasard).
    faute: function (texte, o) {
      o = o || {}; etat.erreurs++; son.oups();
      var niv = liste()[etat.niv];
      etat.verrou = Date.now() + (reduit ? 400 : VERROU);
      if (etat.erreurs > budget(niv) || o.fin) {
        etat.fini = true; choisir(null); if (joueur()) JR.resultat(false);
        // dans un parterre à plusieurs manches, une manche ratée en redonne une à faire : il faut vraiment avoir compris
        var recule = (niv.manches || 1) > 1 && etat.manche > 0 && etat.replants < 2; if (recule) { etat.manche--; majManches(); }
        bulle(texte + (recule ? ' On en refait une de plus, pour être sûr.' + (etat.age === '4' ? ' Touche la flèche.' : '') : etat.age === '4' ? ' Touche la flèche pour en planter un nouveau.' : niv.type !== 'grille' && niv.type !== 'tableau' ? '' : ' Ce parterre est tout emmêlé : on en plante un nouveau.'), 'aide');
        var b = $('ok'); b.hidden = false; document.body.classList.add('attente'); ajuster(); b.innerHTML = etat.age === '4' ? '<span class="pic">➜</span>' : 'Un nouveau <span class="pic">➜</span>';
        b.setAttribute('aria-label', 'Planter un nouveau casse-tête'); return true;
      }
      bulle(texte, 'aide'); return false;
    },
    gagne: function () {
      if (etat.fini) return; etat.fini = true; choisir(null); calme();
      var niv = liste()[etat.niv], total = niv.manches || 1;
      if (joueur()) JR.resultat(!etat.erreurs || niv.type === 'grille');
      etat.manche++; majManches();
      if (etat.manche < total) {
        son.manche(); petales(10);
        bulle(etat.age === '4' ? 'Bien vu ! Encore un.' : etat.manche === total - 1 && niv.reglages ? 'Bien vu ! Encore une, la plus corsée.' : 'Bien vu ! Encore une.', 'bravo');
        apres(1500, function () { nouvelleManche(false, true); });
      } else victoire();
    }
  };
  ctx.age = function () { return etat.age; };
  var types = window.CasseTetes(ctx);

  function majManches() {
    var niv = liste()[etat.niv], total = niv.manches || 1, o = $('manches'), i;
    o.innerHTML = ''; for (i = 0; i < total; i++) o.appendChild(el('li', i < etat.manche ? 'fait' : ''));
    o.setAttribute('aria-label', etat.manche + ' manche(s) réussie(s) sur ' + total);
  }
  function lancer(i) {
    quitter(); etat.niv = i; etat.manche = 0; etat.replants = 0;
    $('numNiv').textContent = i + 1; $('titreNiv').textContent = liste()[i].nom;
    montrer('jeu'); nouvelleManche(false);
  }
  function nouvelleManche(avecAide, suite) {
    quitter(suite);
    var niv = liste()[etat.niv];
    etat.erreurs = 0; etat.fini = false; etat.verrou = Date.now() + GEL; $('ok').hidden = true; document.body.classList.remove('attente'); mesure = null; geler();
    document.body.dataset.type = niv.type;
    majManches();
    // après deux casse-tête ratés dans le même parterre, le suivant a une ou deux cases vides de moins (jamais moins de deux)
    if (etat.replants > 1 && niv.trous > 2) { var doux = {}, c; for (c in niv) doux[c] = niv[c]; doux.trous = Math.max(2, niv.trous - (niv.trous > 6 ? 2 : 1)); niv = doux; }
    var reglage = niv.reglages ? niv.reglages[etat.manche % niv.reglages.length] : niv;
    etat.mod = types[niv.type](niv, reglage, etat.manche);
    $('indice').hidden = false;
    bulle(etat.mod.consigne, '', suite);
    ajuster();
    // après un casse-tête raté, Lili montre par où commencer… sauf si l'enfant s'y est déjà mis
    if (avecAide) {
      var parti = false, note = function () { parti = true; };
      $('jeu').addEventListener('pointerdown', note, true);
      apres(1600, function () { ensuite(function () { $('jeu').removeEventListener('pointerdown', note, true); if (!parti && !etat.fini && etat.mod) etat.mod.indice(); }); });
    }
    veille();
  }
  // À 4 ans, si rien ne se passe pendant un moment, le bouton d'aide fait signe (utile surtout quand il n'y a pas de voix).
  var guet = 0;
  function veille() { clearTimeout(guet); $('indice').classList.remove('signe'); if (etat.age !== '4') return; guet = setTimeout(function () { if (document.body.dataset.ecran === 'jeu' && !etat.fini) $('indice').classList.add('signe'); }, 14000); }
  $('jeu').addEventListener('pointerdown', function () { if (etat.mod) veille(); }, true);
  $('ok').addEventListener('click', function () { if (Date.now() < etat.verrou) return; son.clic(); etat.replants++; nouvelleManche(true); });
  $('indice').addEventListener('click', function () { if (etat.fini || !etat.mod) return; son.reveil(); son.clic(); calme(); etat.mod.indice(); });
  $('redire').addEventListener('click', function () { son.reveil(); parler(etat.dit); });

  // Ce que chaque sorte d'énigme apprend : dit par Lili (4 ans) ou écrit sur le carton (7 ans) quand le parterre fleurit.
  var RETENIR = {
    grille: ['Quand il ne manque qu’un seul ami dans une ligne, tu sais lequel c’est.', 'À retenir : commence par les lignes, les colonnes ou les enclos presque pleins.'],
    tableau: ['Une case se lit avec sa ligne et avec sa colonne.', 'À retenir : une case se lit avec sa ligne et sa colonne.'],
    laby: ['Avant de partir, on suit le chemin avec les yeux.', 'À retenir : avant d’avancer, cherche ce qui barre la route. D’abord la clé, ensuite le portillon.'],
    maisons: ['Un indice dit où l’animal habite, ou bien où il n’habite pas.', ''],
    deduction: ['', 'À retenir : chaque indice barre des cases. Quand il n’en reste qu’une sur une ligne, c’est la bonne.'],
    formes: ['', 'À retenir : dans une suite, regarde une seule chose à la fois et cherche ce qui se répète.'],
    nombres: ['', 'À retenir : pour trouver la règle d’une suite, calcule le saut d’un nombre au suivant.'],
    matrice: ['', 'À retenir : regarde une seule chose à la fois : la forme, puis la couleur, puis le nombre.'],
    pesees: ['', 'À retenir : si la poire pèse plus que la pomme, et la pomme plus que le citron, alors la poire pèse plus que le citron.'],
    balance: ['', 'À retenir : une pesée a trois réponses (gauche, droite, équilibre). Avec trois tas égaux, chaque réponse désigne un tas.']
  };
  function victoire() {
    var i = etat.niv, f = faits(), premiere = f.indexOf(i) < 0, age = etat.age;
    if (premiere) { f.push(i); garder(); }
    son.bravo(); petales(36);
    // l'allée de ce parterre est-elle entièrement fleurie ? Alors un paquet de cartes, une seule fois pour cette allée.
    var debut = 0, a, adresse = '';
    var al = allees(); for (a = 0; a < al.length; a++) { if (i < debut + al[a]) break; debut += al[a]; }
    var complete = true, j; for (j = debut; j < debut + al[a]; j++) if (f.indexOf(j) < 0) complete = false;
    if (complete && premiere) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(age, 'jardin-enigmes-' + age + '-allee-' + (a + 1)) || ''; } catch (e) { adresse = ''; } }
    var tout = f.length >= liste().length;
    apres(1100, function () {
      montrer('bravo');
      var p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
      $('bravoTitre').textContent = typo(['Bravo !', 'Super !', 'Bien joué !', 'Magnifique !'][Math.floor(Math.random() * 4)]);
      var texte = complete && premiere ? 'Toute l’allée est fleurie !' : 'Le parterre « ' + liste()[i].nom + ' » a fleuri.';
      var lecon = (RETENIR[liste()[i].type] || ['', ''])[age === '4' ? 0 : 1];
      $('bravoTexte').textContent = age === '4' ? '' : typo(texte + (lecon ? ' ' + lecon : ''));
      $('suivant').hidden = false; $('suivant').dataset.vers = tout && premiere ? 'final' : i + 1 < liste().length ? 'suite' : 'carte';
      placerBravo();
      etat.dit = age !== '4' ? $('bravoTitre').textContent + ' ' + $('bravoTexte').textContent
        : (complete && premiere ? 'Bravo ! Toute l’allée est fleurie.' : 'Bravo ! Le parterre a fleuri.') + (lecon ? ' ' + lecon : '') + (adresse ? ' Tu gagnes un paquet de cartes ! Touche les cartes pour l’ouvrir, ou la flèche pour continuer.' : ' Touche la flèche pour continuer.');
      if (age === '4') parler(etat.dit, true);
    });
  }
  function finale() {
    quitter(); montrer('final');
    var age = etat.age, b = $('bouquet'); b.innerHTML = '';
    ['tulipe', 'marguerite', 'tournesol', 'violette', 'tulipe'].forEach(function (f, i) { var s = el('span', '', D.fleur(f)); s.style.setProperty('--i', i); b.appendChild(s); });
    var lili = el('span', 'reine', D.lili()); b.appendChild(lili);
    $('finalTexte').textContent = typo(age === '4' ? 'Tu as fait fleurir tous les parterres de Lili. Reviens jouer : les énigmes changent à chaque fois !'
      : 'Grilles, enquêtes, clés, suites et balances : aucune énigme ne t’a résisté. Reviens quand tu veux, elles changent à chaque partie !');
    son.fanfare(); petales(60); apres(1400, function () { petales(40); });
    etat.dit = 'Bravo ! Tout le jardin a fleuri ! ' + $('finalTexte').textContent + (age === '4' ? ' Touche le grand bouton pour rejouer.' : '');
    parler(age === '4' ? etat.dit : 'Bravo ! Tout le jardin a fleuri !');
  }

  // ---------- boutons ----------
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { son.reveil(); son.clic(); etat.age = b.dataset.age; document.body.dataset.age = etat.age; carte(); });
  });
  $('allees').addEventListener('click', function (ev) { var b = ev.target.closest('.plant'); if (!b || b.disabled) return; son.reveil(); son.clic(); lancer(+b.dataset.i); });
  $('autrePage').addEventListener('click', function () { son.clic(); carte(!auLoin); });
  $('changer').addEventListener('click', function () { son.clic(); accueil(); });
  $('maison').addEventListener('click', function () { son.clic(); carte(); });
  $('versCarte').addEventListener('click', function () { son.clic(); carte(); });
  $('refaire').addEventListener('click', function () { son.clic(); lancer(etat.niv); });
  $('suivant').addEventListener('click', function () {
    son.clic(); var v = $('suivant').dataset.vers;
    if (v === 'final') finale(); else if (v === 'suite') lancer(etat.niv + 1); else carte();
  });
  $('finCarte').addEventListener('click', function () { son.clic(); carte(); });
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', String(!memo.son)); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (!memo.son) taire(); else son.clic(); });
  window.addEventListener('pagehide', taire);
  // onglet caché ou tablette en veille : plus de voix, plus de son, et toutes les animations s'arrêtent (voir body.cache dans style.css)
  function veilleOnglet() { var cache = document.visibilityState === 'hidden'; document.body.classList.toggle('cache', cache); if (cache) { taire(); son.dors(); lacher(); } }
  document.addEventListener('visibilitychange', veilleOnglet);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }

  // ---------- au départ ----------
  $('decor').innerHTML = D.decor();
  $('lili').innerHTML = D.lili();
  $('portrait4').innerHTML = '<i style="--fond:' + D.ANIMAUX.lapin.fond + '">' + D.animal('lapin') + '</i><i style="--fond:' + D.FLEURS.marguerite.fond + '">' + D.fleur('marguerite') + '</i><i style="--fond:' + D.ANIMAUX.grenouille.fond + '">' + D.animal('grenouille') + '</i>';
  $('portrait7').innerHTML = '<i style="--fond:' + D.ANIMAUX.renard.fond + '">' + D.animal('renard') + '</i><i style="--fond:#fff">' + D.cle(0) + '</i><i style="--fond:' + D.ANIMAUX.chouette.fond + '">' + D.animal('chouette') + '</i>';
  if (cran() >= 8.8) document.querySelector('.age[data-age="7"] > span:last-child').textContent = 'Grandes enquêtes, suites, pesées et grilles';
  majSon(); etat.dit = ACCUEIL; montrer('accueil');

  // pour les essais automatiques (aucun effet sur le jeu)
  window.Jardin = { etat: etat, memo: memo, lancer: lancer, carte: carte, liste: liste };
})();
