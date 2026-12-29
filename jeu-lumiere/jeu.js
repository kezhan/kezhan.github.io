// Le phare et les ombres : le déroulé du jeu. La physique est dans lumiere.js, les défis et leurs règles dans defis.js,
// le dessin dans scenes.js. Rien ne sort du navigateur : la progression et le réglage du son restent dans localStorage.
// Le canvas n'est repeint que lorsqu'un geste ou une réponse change quelque chose (demande()).
(function () {
  'use strict';
  var L = window.Lum, D = window.Defis, S = window.Scenes;
  function $(s, r) { return (r || document).querySelector(s); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var CLE = 'phare-lumiere';

  /* le niveau suit l'enfant (joueurs/joueurs.js) : un niveau par défi ; sans joueur choisi, chaque porte garde sa série */
  var SERIES = ['4', '7', '9'], JR = window.Joueurs, ouvertes = {}, fautes = 0;
  var NIVEAUX = { '4': [3, 3.3, 3.6, 3.9, 4.2, 4.5, 4.8, 5.1, 5.4, 5.7], '7': [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.1, 8.4, 8.7], '9': [8.8, 9.3, 9.8, 10.3, 10.8, 11.2, 11.7, 12.2, 12.7, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  /* Le plan des défis (../joueurs/plan.js) : on voit tout avant d'entrer, dans l'ordre que l'on veut. reste : le premier défi pas encore réussi, ou -1. */
  var PLAN = window.PlanDuJeu;
  function reussis(a) { return PLAN ? PLAN.faits('jeu-lumiere', a, memo.fait[a]) : []; }
  function reste(a) { return PLAN ? PLAN.manque(reussis(a), D[a].length, dAvance(a)) : -1; }
  function finie(a) { return memo.fait[a] >= D[a].length && reste(a) < 0; }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && memo.fait['9'] > 0) ? '9' : p; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) ouvertes[porte] = JR.avance(porte === '4' ? NIVEAUX['4'] : NIVEAUX['7'].concat(NIVEAUX['9']));
    return Math.max(0, Math.min(9, (ouvertes[porte] || 0) - (a === '9' ? 10 : 0)));
  }
  function ouverts() { return finie(age) ? 9 : Math.max(memo.fait[age], dAvance(age)); }      // le dernier défi que l'on peut choisir
  function majSeries() {
    var i = SERIES.indexOf(age);
    $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || memo.fait['9'] > 0 || cran() >= 8.8);
  }

  var memo = { muet: false, fait: { '4': 0, '7': 0, '9': 0 } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.muet = lu.muet === true;
      SERIES.forEach(function (a) {      // une sauvegarde abîmée ne doit jamais donner un défi qui n'existe pas
        var n = lu.fait && typeof lu.fait === 'object' ? Math.floor(Number(lu.fait[a])) : 0;
        memo.fait[a] = n >= 0 && n <= D[a].length ? n : n > D[a].length && isFinite(n) ? D[a].length : 0;
      });
    }
  } catch (x) { /* navigation privée, ou sauvegarde illisible : on joue sans mémoire */ }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (x) { /* tant pis */ } }

  var age = '4', num = 0, etape = 0, defi = null, scene = null, env = { age: '4', actif: false, fini: false };
  var attente = false, rates = 0, prise = null, tGagne = 0, tCache = 0, minuteries = [];
  // Un écran vient de changer : pendant un court instant, les touchers sont ignorés. Sans cela, le deuxième toucher d'un
  // enfant qui tape deux fois tombe sur ce qui vient d'apparaître au même endroit (une réponse, « Défi suivant »…).
  var verrou = 0;
  function verrouille(ms) { verrou = Math.max(verrou, performance.now() + (ms || 380)); }
  document.addEventListener('click', function (ev) {
    if (performance.now() < verrou && ev.target.closest && ev.target.closest('main')) { ev.preventDefault(); ev.stopPropagation(); }
  }, true);
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; clearTimeout(tGagne); tGagne = 0; clearTimeout(tCache); if (window.speechSynthesis) speechSynthesis.cancel(); }

  /* ------------------------------------------------------------------ sons et voix */
  var ac = null;
  function audio() {
    if (!ac) { try { ac = new (window.AudioContext || window.webkitAudioContext)(); } catch (x) { return null; } }
    if (ac.state === 'suspended') ac.resume();
    return ac;
  }
  function note(f, quand, duree, forme, vol, f2) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.04);
  }
  function son(q) {
    if (memo.muet) return;
    if (q === 'tic') note(620, 0, 0.06, 'triangle', 0.1, 820);
    else if (q === 'pose') { note(320, 0, 0.09, 'sine', 0.14, 520); note(780, 0.05, 0.08, 'triangle', 0.06); }
    else if (q === 'oui') { note(660, 0, 0.12, 'sine', 0.12); note(990, 0.1, 0.18, 'sine', 0.1); }
    else if (q === 'hum') { note(330, 0, 0.16, 'sine', 0.1, 300); note(294, 0.15, 0.22, 'sine', 0.09, 270); }      // « essaie encore », tout doux
    else if (q === 'aide') { note(880, 0, 0.1, 'sine', 0.07); note(1320, 0.09, 0.14, 'sine', 0.06); }
    else if (q === 'etape') [659, 784, 1047].forEach(function (f, k) { note(f, k * 0.09, 0.26, 'triangle', 0.12); });
    else if (q === 'bravo') [523, 659, 784, 1047, 1319].forEach(function (f, k) { note(f, k * 0.09, 0.32, 'triangle', 0.13); note(f * 2, k * 0.09 + 0.02, 0.2, 'sine', 0.04); });
    else if (q === 'fin') [523, 659, 784, 659, 784, 1047, 1319, 1568].forEach(function (f, k) { note(f, k * 0.14, 0.4, 'triangle', 0.13); note(f / 2, k * 0.14, 0.4, 'sine', 0.06); });
  }
  var voix = null;
  function choisirVoix() {
    var l = window.Langues && Langues.active ? Langues.langue : 'fr', v = speechSynthesis.getVoices().filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === l; });      // la voix de la langue choisie : langues.js traduit ce qu'on dit
    var ici = v.filter(function (x) { return x.localService; });      // une voix de l'appareil, pas un service en ligne
    voix = ici.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || ici[0] || null;
    $('#redire').hidden = !voix;             // pas de voix française sur l'appareil : pas de bouton qui ne ferait rien
  }
  $('#redire').hidden = true;
  if (window.speechSynthesis) { try { choisirVoix(); speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (x) { voix = null; } }
  function dire(t) {
    if (memo.muet || !window.speechSynthesis || !voix || !t) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(t.replace(/’/g, "'").replace(/→/g, ' ').replace(/«|»/g, '').replace(/\u00a0/g, ' ').replace(/\(i, /, '(').replace(/\(r, /, '('));
      u.voice = voix; u.lang = /^fr/i.test(voix.lang) ? voix.lang : 'fr-FR'; u.rate = 0.95; u.pitch = 1.1;
      speechSynthesis.speak(u);
    } catch (x) { /* pas de voix : la consigne reste écrite et montrée */ }
  }

  /* ------------------------------------------------------------------ étincelles de fête (canvas à part) */
  var toileF = $('#etincelles'), tc = toileF.getContext('2d'), grains = [], tourne = false, avant = 0, dprF = 1;
  var COUL = ['#ffd76a', '#ff7f6e', '#7ef0c4', '#8fd0ff', '#ff9ad5', '#fff4dc'];
  function tailleF() { dprF = Math.min(1.5, window.devicePixelRatio || 1); toileF.width = Math.round(innerWidth * dprF); toileF.height = Math.round(innerHeight * dprF); }
  function eclats(x, y, n, feu) {
    if (CALME) return;
    for (var k = 0; k < n; k++) {
      var a = Math.random() * Math.PI * 2, v = feu ? 90 + Math.random() * 240 : 30 + Math.random() * 110;
      grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - (feu ? 0 : 70), vie: 0, max: 0.8 + Math.random() * 0.8, r: 2 + Math.random() * 3, c: COUL[Math.floor(Math.random() * COUL.length)] });
    }
    if (!tourne) { tourne = true; avant = 0; requestAnimationFrame(pasF); }
  }
  function pasF(t) {
    var dt = avant ? Math.min(0.05, (t - avant) / 1000) : 0.016; avant = t;
    tc.clearRect(0, 0, toileF.width, toileF.height);
    tc.globalCompositeOperation = 'lighter';
    grains = grains.filter(function (g) {
      g.vie += dt; if (g.vie > g.max) return false;
      g.vy += 160 * dt; g.vx *= 0.985; g.vy *= 0.985; g.x += g.vx * dt; g.y += g.vy * dt;
      var a = 1 - g.vie / g.max;
      tc.fillStyle = g.c; tc.globalAlpha = a; tc.beginPath(); tc.arc(g.x * dprF, g.y * dprF, g.r * dprF, 0, 7); tc.fill();
      return true;
    });
    tc.globalAlpha = 1;
    if (grains.length) requestAnimationFrame(pasF); else { tourne = false; tc.clearRect(0, 0, toileF.width, toileF.height); }
  }

  /* ------------------------------------------------------------------ le canvas du laboratoire */
  var toile = $('#toile'), ctx = toile.getContext('2d'), vue = { x0: 0, y0: 0, x1: 1000, y1: 600, ech: 1, ox: 0, oy: 0, dpr: 1 }, enAttente = 0, peintures = 0;
  function taille() {
    var r = $('#scene').getBoundingClientRect(), w = Math.max(50, r.width), h = Math.max(50, r.height), dpr = Math.min(2, window.devicePixelRatio || 1);
    if (w * h * dpr * dpr > 2.4e6) dpr = Math.sqrt(2.4e6 / (w * h));      // jamais plus de 2,4 millions de points à repeindre
    var W = Math.round(w * dpr), H = Math.round(h * dpr);
    if (toile.width !== W || toile.height !== H) { toile.width = W; toile.height = H; }
    var ech = Math.min(w / L.W, h / L.H), ox = (w - L.W * ech) / 2, oy = (h - L.H * ech) / 2;
    vue = { ech: ech, ox: ox, oy: oy, dpr: dpr, x0: -ox / ech, y0: -oy / ech, x1: (w - ox) / ech, y1: (h - oy) / ech };
  }
  function peindre() {
    enAttente = 0;
    if (!scene || document.body.getAttribute('data-ecran') !== 'jeu') return;
    peintures++;
    ctx.setTransform(1, 0, 0, 1, 0, 0); ctx.globalAlpha = 1; ctx.globalCompositeOperation = 'source-over';
    ctx.setTransform(vue.ech * vue.dpr, 0, 0, vue.ech * vue.dpr, vue.ox * vue.dpr, vue.oy * vue.dpr);
    vue.vite = !!prise;                      // dessin allégé tant que le doigt glisse
    scene.dessine(ctx, vue);
  }
  function demande() { if (!enAttente) enAttente = requestAnimationFrame(peindre); }
  function versLogique(ev) { var r = toile.getBoundingClientRect(); return { x: (ev.clientX - r.left - vue.ox) / vue.ech, y: (ev.clientY - r.top - vue.oy) / vue.ech }; }
  function versEcran(x, y) { var r = toile.getBoundingClientRect(); return { x: r.left + vue.ox + x * vue.ech, y: r.top + vue.oy + y * vue.ech }; }

  toile.addEventListener('pointerdown', function (ev) {
    if (!scene || env.fini || env.quiz || attente || prise) return;
    var p = versLogique(ev), mieux = null, dm = Infinity;
    scene.poignees().forEach(function (q) {
      var d = Math.hypot(q.x - p.x, q.y - p.y);
      if (d <= Math.max(q.r, 44 / vue.ech) && d < dm) { dm = d; mieux = q; }
    });
    if (!mieux) return;
    ev.preventDefault();
    audio(); fermeAide();
    prise = { id: mieux.id, pointeur: ev.pointerId };
    try { toile.setPointerCapture(ev.pointerId); } catch (x) { /* vieux navigateur */ }
    toile.classList.add('prise'); env.actif = true;
    scene.prise(mieux.id, p.x, p.y); son('tic'); demande();
  });
  toile.addEventListener('pointermove', function (ev) {
    if (!prise || ev.pointerId !== prise.pointeur) return;
    var p = versLogique(ev);
    scene.glisse(prise.id, p.x, p.y); demande(); verifie(false);
  });
  function lachePrise() {                    // le défi change sous le doigt : on rend le pointeur
    if (prise) { try { toile.releasePointerCapture(prise.pointeur); } catch (x) { /* rien */ } }
    prise = null; toile.classList.remove('prise');
  }
  function lacher(ev) {
    if (!prise || ev.pointerId !== prise.pointeur) return;
    var id = prise.id; prise = null; env.actif = false; toile.classList.remove('prise');
    scene.lache(id); demande(); verifie(true);
  }
  toile.addEventListener('pointerup', lacher);
  toile.addEventListener('pointercancel', lacher);
  toile.addEventListener('keydown', function (ev) {
    if (!scene || env.fini || env.quiz || attente || !scene.pousse) return;
    var sens = ev.key === 'ArrowLeft' || ev.key === 'ArrowDown' ? -1 : ev.key === 'ArrowRight' || ev.key === 'ArrowUp' ? 1 : 0;
    if (ev.key === 'Tab' && scene.suivant && !ev.shiftKey && scene.poignees().length > 1) { scene.suivant(); env.actif = true; demande(); return; }
    if (!sens) return;
    ev.preventDefault(); env.actif = true; scene.pousse(sens); demande(); verifie(false);
  });
  toile.addEventListener('blur', function () { if (!prise) { env.actif = false; demande(); } });

  /* ------------------------------------------------------------------ réussite, aide, bandeau */
  var bd = $('#bandeau');
  var ICONES = {
    aide: '<svg class="icone" viewBox="0 0 48 48" aria-hidden="true"><circle cx="24" cy="24" r="22" fill="#ffd76a"/><path d="M19 34h10M21 39h6M24 9a10 10 0 0 0-6 18c1 .9 1.6 2 1.6 3.4h8.8c0-1.4.6-2.5 1.6-3.4A10 10 0 0 0 24 9z" fill="none" stroke="#141a45" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    bravo: '<svg class="icone" viewBox="0 0 48 48" aria-hidden="true"><circle cx="24" cy="24" r="22" fill="#7ef0c4"/><path d="M24 8l4.7 9.6 10.6 1.5-7.7 7.4 1.8 10.5L24 32l-9.4 5 1.8-10.5-7.7-7.4 10.6-1.5z" fill="#ffd76a" stroke="#141a45" stroke-width="2.5" stroke-linejoin="round"/></svg>',
    etape: '<svg class="icone" viewBox="0 0 48 48" aria-hidden="true"><circle cx="24" cy="24" r="22" fill="#7ef0c4"/><path d="M14 25l7 7 14-15" fill="none" stroke="#141a45" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/></svg>'
  };
  var FLECHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h14M13 6l6 6-6 6"/></svg>';
  function bandeau(genre, texte, bouton) {
    bd.className = genre; bd.hidden = false; verrouille(genre === 'aide' ? 300 : 450);
    bd.innerHTML = ICONES[genre] + '<p></p><button type="button" class="gros" id="' + (genre === 'aide' ? 'compris' : 'suite') + '">' + bouton + (genre === 'aide' ? '' : FLECHE) + '</button>';
    $('p', bd).textContent = typo(texte);
  }
  function fermeAide() {
    if (!bd.hidden && bd.className === 'aide') { bd.hidden = true; }
    clearTimeout(tCache); if (scene && scene.cache) { scene.cache(); demande(); }
  }
  function aide(texte, montre) {
    if (!texte) return;
    clearTimeout(tCache);
    if (montre && scene.montre) { scene.montre(); tCache = setTimeout(function () { if (scene && scene.cache) { scene.cache(); demande(); } }, 5000); }
    bandeau('aide', texte, 'D’accord'); son('aide'); demande();
    if (age === '4') dire(texte);
  }
  function verifie(lache) {
    if (env.fini || env.quiz || attente) return;
    var st = scene.etat();
    if (st.gagne) {
      if (lache) { clearTimeout(tGagne); tGagne = 0; reussite(); }
      else if (!tGagne) tGagne = setTimeout(function () { tGagne = 0; if (scene && !env.fini && !attente && scene.etat().gagne) reussite(); }, 450);
      return;
    }
    clearTimeout(tGagne); tGagne = 0;
    if (!lache) return;
    rates++;
    // une aide qui explique arrive toute seule après deux essais, puis de temps en temps ; jamais de punition
    if (rates === 2 || (rates > 2 && rates % 4 === 2)) { fautes++; aide(defi.aides && defi.aides[st.aide], rates > 2); }
  }
  function reussite() {
    lachePrise();
    env.actif = false; clearTimeout(tCache); if (scene.cache) scene.cache();
    var etapes = defi.etapes; if (scene.reussi) scene.reussi();
    if (etapes && etape < etapes.length - 1) {
      attente = true; son('etape'); bandeau('etape', etapes[etape].bravo, 'Continuer');
      if (age === '4') dire(etapes[etape].bravo + ' Touche le bouton pour continuer.');
      demande(); return;
    }
    env.fini = true; attente = false;
    var dernier = num === D[age].length - 1, r = $('#scene').getBoundingClientRect();
    son('bravo');
    eclats(r.left + r.width / 2, r.top + r.height * 0.45, 40, true);
    plusTard(function () { eclats(r.left + r.width * 0.3, r.top + r.height * 0.4, 24, true); eclats(r.left + r.width * 0.7, r.top + r.height * 0.4, 24, true); }, 260);
    var deja = PLAN ? reussis(age).indexOf(num) >= 0 : num < memo.fait[age]; if (PLAN) PLAN.noter('jeu-lumiere', age, num, memo.fait[age]);
    if (joueur() && !deja) JR.resultat(fautes < 2);      // un défi déjà réussi ne compte pas deux fois
    if (memo.fait[age] < num + 1) { memo.fait[age] = num + 1; garde(); }
    majFil(num); construitChoix();
    bandeau('bravo', defi.bravo, !dernier ? 'Défi suivant' : reste(age) >= 0 ? 'Voir le plan' : 'Voir le phare');
    if (age === '4') dire(defi.bravo + ' Touche le bouton pour continuer.');
    demande();
  }
  bd.addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !scene) return;
    if (b.id === 'compris') { fermeAide(); return; }
    if (env.fini) { if (num === D[age].length - 1) { if (reste(age) >= 0) voirPlan(age); else final(); } else charge(num + 1); return; }
    // étape suivante du même défi
    attente = false; etape++; rates = 0; bd.hidden = true; verrouille();
    env.quiz = !!quiz(); if (scene.etape) scene.etape(etape);
    message(defi.etapes[etape - 1].dire); construitChoix(); demande();
    if (age === '4') dire(defi.etapes[etape - 1].dire);
  });

  /* ------------------------------------------------------------------ les réponses à choisir */
  var choix = $('#choix');
  function svgForme(nom) {
    var f = D.FORMES[nom], b = L.etendue(D.silhouette(nom)), m = 8, s = '';
    f.corps.concat(f.details).forEach(function (p) {
      s += '<polygon fill="' + p[p[0] === 'e' ? 6 : 2] + '" points="' + D.polygone(p).map(function (q) { return (q[0] - b.z0 + m).toFixed(1) + ',' + (b.y1 - q[1] + m).toFixed(1); }).join(' ') + '"/>';
    });
    return '<svg viewBox="0 0 ' + (b.z1 - b.z0 + 2 * m).toFixed(0) + ' ' + (b.y1 - b.y0 + 2 * m).toFixed(0) + '" aria-hidden="true">' + s + '</svg>';
  }
  function quiz() { var e = defi && defi.etapes && defi.etapes[etape]; return e && e.quiz ? e : null; }
  var TEINTES = { rouge: '#ff3b30', vert: '#3ad15a', violet: '#9a4dff' };
  function construitChoix() {
    var q = quiz(), c = scene && !env.fini ? q ? { genre: 'mots', liste: q.choix.map(function (v) { return { v: v, nom: v }; }) } : scene.choix ? scene.choix() : null : null, h = '';
    if (c) {
      c.liste.forEach(function (o) {
        var nom = o.nom.charAt(0).toUpperCase() + o.nom.slice(1);
        if (c.genre === 'formes') h += '<button type="button" class="rep image" data-v="' + o.v + '" aria-label="' + nom + '">' + svgForme(o.v) + '<span>' + nom + '</span></button>';
        else if (c.genre === 'matieres') h += '<button type="button" class="rep image' + (o.on ? ' on' : '') + '" data-v="' + o.v + '" aria-label="' + nom + '"><canvas width="184" height="184" data-matiere="' + o.v + '"></canvas><span>' + nom + '</span></button>';
        else if (c.genre === 'couleurs') h += '<button type="button" class="rep" data-v="' + o.v + '"><span class="pastille" style="background:' + TEINTES[o.v] + '"></span>' + nom + '</button>';
        else if (c.genre === 'melanges') h += '<button type="button" class="rep mot" data-v="' + o.v + '"><span class="taches">' + o.v.split('+').map(function (x) { return '<i style="background:' + D.COULEURS.teintes[x] + '"></i>'; }).join('') + '</span>' + nom + '</button>';
        else if (c.genre === 'mots') h += '<button type="button" class="rep mot" data-v="' + o.v + '">' + typo(nom) + '</button>';
        else h += '<button type="button" class="rep" data-v="' + o.v + '">' + nom + '</button>';
      });
    } else if (scene && !env.fini && scene.reglable && scene.pousse && age !== '4') {
      h = '<button type="button" class="fin" data-pousse="-1" aria-label="Réglage fin, dans un sens"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7"/></svg></button>' +
        '<span class="geste">réglage fin</span>' +
        '<button type="button" class="fin" data-pousse="1" aria-label="Réglage fin, dans l’autre sens"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7"/></svg></button>';
    }
    choix.innerHTML = h;
    $$('canvas[data-matiere]', choix).forEach(function (cv) {
      var x = cv.getContext('2d'); x.fillStyle = '#141a45'; x.beginPath(); x.arc(92, 92, 88, 0, 7); x.fill();
      x.save(); x.beginPath(); x.arc(92, 92, 88, 0, 7); x.clip();
      x.fillStyle = 'rgba(255,226,150,.5)'; x.beginPath(); x.moveTo(-20, 60); x.lineTo(200, 20); x.lineTo(200, 164); x.lineTo(-20, 124); x.fill();
      S.outils.chouette(x, 138, 96, 1.05, { eveil: 1, sombre: 0 });
      x.translate(70, 0); x.scale(1.5, 1); x.translate(-70, 0);
      S.outils.panneauMatiere(x, cv.getAttribute('data-matiere'), 70, 34, 150); x.restore();
    });
  }
  choix.addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !scene || env.fini || attente) return;
    audio();
    if (b.hasAttribute('data-pousse')) { fermeAide(); env.actif = true; scene.pousse(+b.getAttribute('data-pousse')); son('tic'); demande(); verifie(false); return; }
    var v = b.getAttribute('data-v'); if (/^\d+$/.test(v)) v = +v;
    fermeAide();
    var q = quiz(), r = q ? v === q.quiz ? { ok: true } : { ok: false, texte: q.aides[v] } : scene.repond(v);
    demande();
    if (r.ok && r.encore) { son('oui'); message(r.texte, 'oui'); construitChoix(); plusTard(function () { if (!env.fini) message(consigne()); }, 2600); return; }
    if (r.ok) { reussite(); return; }
    son('hum'); rates++; fautes++; construitChoix();
    bandeau('aide', r.texte, 'D’accord'); if (age === '4') dire(r.texte);
  });

  /* ------------------------------------------------------------------ déroulé */
  function ecran(nom) {
    document.body.setAttribute('data-ecran', nom);
    $('#accueil').hidden = nom !== 'accueil'; $('#jeu').hidden = nom !== 'jeu'; $('#final').hidden = nom !== 'final';
    $('#maison').hidden = nom === 'accueil';
  }
  // typographie française : espace insécable avant : ; ? ! », après «, et entre un nombre et son unité
  function typo(t) { return String(t).replace(/ ([:;?!»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (cm|h|%|fois|ans|jours)(?![a-zà-ÿ])/g, '$1\u00a0$2'); }
  function message(t, cl) { var c = $('#consigne'); c.textContent = typo(t); c.className = cl || ''; }
  function consigne() { return etape ? defi.etapes[etape - 1].dire : defi.dire; }
  // à voix haute, le nom des images à choisir est dit aussi : à 4 ans, on ne lit pas encore les étiquettes
  function consigneDite() {
    var c = age === '4' && scene && scene.choix ? scene.choix() : null, noms = c ? c.liste.map(function (o) { return o.nom; }) : [];
    return consigne() + (noms.length ? ' ' + (c.genre === 'formes' ? 'Est-ce ' : 'Il y a ') + noms.slice(0, -1).join(', ') + (c.genre === 'formes' ? ' ou ' : ' et ') + noms[noms.length - 1] + (c.genre === 'formes' ? ' ?' : '.') : '');
  }
  var fil = $('#fil');
  function construitFil() {
    var s = '', n = D[age].length;
    for (var k = 0; k < n; k++) s += '<button type="button" class="pas" data-n="' + k + '" aria-label="Défi ' + (k + 1) + '"></button>';
    fil.innerHTML = s;
  }
  function majFil(pop) {
    var l = PLAN ? reussis(age) : null;
    $$('.pas', fil).forEach(function (b, k) {
      b.classList.toggle('on', l ? l.indexOf(k) >= 0 : k < memo.fait[age]); b.classList.toggle('ici', k === num);
      if (k === pop) { b.classList.add('pop'); setTimeout(function () { b.classList.remove('pop'); }, 800); }
    });
  }
  fil.addEventListener('click', function (ev) { var b = ev.target.closest('.pas'); if (b && !b.disabled) charge(+b.getAttribute('data-n')); });
  function charge(n) {
    toutArreter(); grains = []; verrouille();
    num = n; etape = 0; rates = 0; fautes = 0; attente = false; lachePrise();
    defi = D.tirer(D[age][n]);                // une partie n'est jamais tout à fait la même
    env = { age: age, actif: false, fini: false, quiz: !!quiz() };
    scene = S[defi.type](defi, env);
    $('#num').textContent = age === '4' ? String(n + 1) : 'Défi ' + (n + 1) + '/' + D[age].length;
    $('#titre').textContent = typo(defi.titre); message(defi.dire);
    toile.setAttribute('aria-label', defi.titre + '. ' + defi.dire + ' Flèches du clavier pour régler.');
    bd.hidden = true;
    ecran('jeu'); construitChoix(); majFil(-1); majSeries();
    taille(); demande();
    if (age === '4') dire(consigneDite());
  }
  // la vraie scène de chaque défi, en petit
  function miniature(d) {
    var cv = document.createElement('canvas'), c, e = 0.32; cv.width = Math.round(L.W * e); cv.height = Math.round(L.H * e); c = cv.getContext('2d');
    try { c.setTransform(e, 0, 0, e, 0, 0); S[d.type](d, { age: d.serie, actif: false, fini: false, quiz: false }).dessine(c, { x0: 0, y0: 0, x1: L.W, y1: L.H, ech: e, ox: 0, oy: 0, dpr: 1, vite: true }); } catch (x) { /* la carte garde son nom */ }
    return cv;
  }
  function voirPlan(a) {
    var l = reussis(a), mot = 'Voici tous les défis. Touche une image : celle qui brille est la prochaine.'; toutArreter(); lachePrise();
    PLAN.ouvrir({ titre: 'Les défis du phare', phrase: mot, fond: 'linear-gradient(#0b1030,#3b3a7c)', faits: l, suite: reste(a),
      series: [['4', 'Ombres et reflets'], ['7', 'Miroirs et prisme'], ['9', 'Grand laboratoire']].map(function (s) { return { nom: s[1], ici: s[0] === a, ouvrir: function () { voirPlan(s[0]); } }; }),
      missions: D[a].map(function (m) { var d = D.tirer(m); d.serie = a; return { nom: typo(d.titre), image: miniature(d) }; }),
      choisir: function (i) { audio(); commence(a, i); }, retour: accueil });
    if (a === '4') dire(mot);
  }
  function commence(a, rang) {
    age = a; document.body.setAttribute('data-age', a);
    construitFil();
    charge(rang >= 0 ? rang : finie(a) ? 0 : ouverts());
  }
  var tFeux = [];
  function final() {
    toutArreter(); verrouille(600);
    ecran('final'); son('fin');
    $('#mot-fin').textContent = typo(age === '4' ? 'Tu sais faire grandir les ombres, tourner le miroir et faire le jour et la nuit. Plume te dit merci !' :
      age === '9' ? 'Périscope, filtres, saisons, éclipses et fibre optique : tu raisonnes comme dans un vrai laboratoire.' : 'Réflexion, ombres, cadran solaire, prisme et phases de la Lune : tu connais les secrets de la lumière.');
    var adresse = '', j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2);
    // un paquet de Cartes des sciences par âge et par jour : la raison empêche d'en regagner en boucle
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === '4' ? '4' : '7', 'lumiere-' + age + '-' + jour) || ''; } catch (x) { adresse = ''; }
    var lien = $('#paquet'); lien.hidden = !adresse; if (adresse) lien.href = adresse;
    dessineFin();
    tFeux.forEach(clearTimeout); tFeux = [];
    for (var k = 0; k < 10; k++) tFeux.push(setTimeout(function () {
      if (document.body.getAttribute('data-ecran') !== 'final') return;
      eclats(innerWidth * (0.1 + Math.random() * 0.8), innerHeight * (0.08 + Math.random() * 0.4), 40, true);
    }, 300 + k * 560));
    if (age === '4') dire('Bravo ! Le phare brille grâce à toi !');
  }
  function accueil() {
    toutArreter(); lachePrise(); verrouille(); scene = null; defi = null; ecran('accueil'); majAccueil();
  }
  function majAccueil() {
    ['4', '7'].forEach(function (a) {
      var b = choisirPorte(a), n = PLAN ? reussis(b).length : memo.fait[b], t = D[b].length;
      $('[data-fait="' + a + '"]').textContent = typo(n >= t ? 'Tous les défis sont réussis !' : n ? n + ' défi' + (n > 1 ? 's' : '') + ' sur ' + t : '');
    });
  }

  /* ------------------------------------------------------------------ petits dessins de l'accueil et de la fin */
  function dessineAges() {
    $$('canvas[data-dessin]').forEach(function (cv) {
      var c = cv.getContext('2d'), o = S.outils, quatre = cv.getAttribute('data-dessin') === '4';
      c.clearRect(0, 0, 400, 200);
      if (quatre) {
        var g = c.createRadialGradient(262, 104, 10, 262, 104, 104); g.addColorStop(0, 'rgba(255,236,180,.95)'); g.addColorStop(0.6, 'rgba(255,226,160,.55)'); g.addColorStop(1, 'rgba(255,220,150,0)');
        c.fillStyle = g; c.fillRect(0, 0, 400, 200);
        c.save(); c.globalAlpha = 0.6; c.translate(296, 176); c.scale(1.5, 1.5);
        D.silhouette('lapin').forEach(function (p) { c.fillStyle = '#141a45'; c.beginPath(); p.forEach(function (q, i) { if (i) c.lineTo(q[0], -q[1] * 0.7); else c.moveTo(q[0], -q[1] * 0.7); }); c.fill(); });
        c.restore();
        o.objetCouleur(c, 'lapin', 190, 184, 0.72, '#0a0e28');
        o.lanterne(c, 100, 102, 27, 1);
      } else {
        c.lineCap = 'round'; c.globalCompositeOperation = 'lighter';
        [[18, 0.12], [8, 0.3], [3, 1]].forEach(function (w) { c.strokeStyle = 'rgba(255,236,170,' + w[1] + ')'; c.lineWidth = w[0]; c.beginPath(); c.moveTo(20, 150); c.lineTo(120, 60); c.lineTo(214, 112); c.stroke(); });
        L.COULEURS.forEach(function (col, k) { c.strokeStyle = 'rgba(' + o.couleurNm(col.nm) + ',.95)'; c.lineWidth = 6; c.beginPath(); c.moveTo(258, 116); c.lineTo(392, 96 + k * 13); c.stroke(); });
        c.globalCompositeOperation = 'source-over';
        c.save(); c.translate(120, 56); c.rotate(-0.12); c.fillStyle = '#2b3470'; c.fillRect(-52, -8, 104, 14); c.fillStyle = '#dce8fb'; c.fillRect(-46, -3, 92, 7); c.restore();
        c.fillStyle = 'rgba(190,225,255,.3)'; c.strokeStyle = 'rgba(230,244,255,.95)'; c.lineWidth = 4; c.lineJoin = 'round'; c.beginPath(); c.moveTo(236, 62); c.lineTo(286, 150); c.lineTo(186, 150); c.closePath(); c.fill(); c.stroke();
      }
    });
  }
  function dessineFin() {
    var c = $('#fin-dessin').getContext('2d'), o = S.outils;
    c.clearRect(0, 0, 360, 200);
    var g = c.createRadialGradient(236, 96, 10, 236, 96, 170); g.addColorStop(0, 'rgba(255,215,106,.7)'); g.addColorStop(1, 'rgba(255,215,106,0)');
    c.fillStyle = g; c.fillRect(0, 0, 360, 200);
    o.lanterne(c, 244, 104, 52, 1);
    // la lueur s'éteint avant le bord du dessin : pas de rectangle visible sur la carte
    c.save(); c.globalCompositeOperation = 'destination-in'; c.translate(180, 100); c.scale(1.8, 1);
    var m = c.createRadialGradient(0, 0, 60, 0, 0, 100); m.addColorStop(0, '#000'); m.addColorStop(1, 'rgba(0,0,0,0)');
    c.fillStyle = m; c.fillRect(-100, -100, 200, 200); c.restore();
    o.chouette(c, 136, 112, 2, { eveil: 1, sombre: 0 });
  }

  /* ------------------------------------------------------------------ boutons et démarrage */
  $$('.age').forEach(function (b) { b.addEventListener('click', function () { audio(); var s = choisirPorte(b.getAttribute('data-age')); if (PLAN && !PLAN.direct()) voirPlan(s); else commence(s); }); });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(age) + x[1]]; if (s) { audio(); commence(s); } }); });
  $('#maison').addEventListener('click', function () { if (PLAN && !PLAN.direct() && document.body.getAttribute('data-ecran') === 'jeu') voirPlan(age); else accueil(); });
  $('#rejouer').addEventListener('click', function () { charge(0); });
  $('#changer').addEventListener('click', accueil);
  $('#refaire').addEventListener('click', function () { if (defi) { son('pose'); charge(num); } });
  $('#redire').addEventListener('click', function () { if (defi) { audio(); dire(bd.hidden ? consigneDite() : $('p', bd).textContent); } });
  $('#coup-de-pouce').addEventListener('click', function () {
    if (!scene || env.fini || attente) return;
    audio();
    fautes++;
    if (quiz()) { var qz = quiz(), faux = qz.choix.filter(function (v) { return v !== qz.quiz; }); aide(qz.aides[faux[0]], false); return; }
    var st = scene.etat(), t = (scene.indice && scene.indice()) || (defi.aides && defi.aides[st.aide]);
    aide(t, true);
  });
  var bSon = $('#son');
  function majSon() { bSon.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); bSon.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  bSon.addEventListener('click', function () { memo.muet = !memo.muet; garde(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else son('oui'); });
  majSon();

  (function etoilesDuDecor() {
    var g = $('#d-etoiles'), fond = $('#decor .fond'), s = '', k, a = 12345;
    function h() { a = (a * 16807) % 2147483647; return a / 2147483647; }
    for (k = 0; k < 70; k++) {
      var x = h() * 1200, y = h() * 560, r = 0.8 + h() * 1.8, o = 0.35 + h() * 0.6, d = h() * 3;
      if (k % 3) { s += '<circle cx="' + x.toFixed(0) + '" cy="' + y.toFixed(0) + '" r="' + r.toFixed(1) + '" fill="#fff" opacity="' + o.toFixed(2) + '"/>'; continue; }
      // une étoile sur trois scintille : un petit calque à elle, dont seule l'opacité change
      var e = document.createElement('i'); e.className = 'etoile';
      e.style.cssText = 'left:' + (x / 12).toFixed(2) + '%;top:' + (y / 8).toFixed(2) + '%;width:' + (r * 2.2).toFixed(1) + 'px;height:' + (r * 2.2).toFixed(1) + 'px;opacity:' + o.toFixed(2) + ';animation-delay:-' + d.toFixed(1) + 's';
      fond.insertBefore(e, fond.querySelector('.feu'));
    }
    g.innerHTML = s;
  })();

  document.addEventListener('visibilitychange', function () {
    if (!document.hidden) { if (scene) demande(); return; }
    grains = []; if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (x) { /* rien */ } }
    if (ac && ac.state === 'running' && ac.suspend) ac.suspend();
  });
  var tRedim = 0;
  function redimensionne() { tailleF(); if (scene) { taille(); demande(); } }
  window.addEventListener('resize', function () { clearTimeout(tRedim); tRedim = setTimeout(redimensionne, 60); });
  if (window.ResizeObserver) new ResizeObserver(function () { if (scene) { taille(); demande(); } }).observe($('#scene'));
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { demande(); });
  tailleF(); dessineAges(); majAccueil(); ecran('accueil');

  // pour les essais automatiques (Playwright) : où sont les poignées à l'écran, et ce que la scène sait d'elle-même
  window.Phare = {
    defi: function () { return defi; },
    etat: function () { return { age: age, num: num, etape: etape, fini: env.fini, attente: attente, type: defi && defi.type, peintures: peintures, gagne: scene ? scene.etat().gagne : false }; },
    scene: function () { return scene; },
    ecran: versEcran,
    poignees: function () { return scene ? scene.poignees().map(function (p) { var e = versEcran(p.x, p.y); return { id: p.id, x: e.x, y: e.y, lx: p.x, ly: p.y }; }) : []; }
  };
})();
