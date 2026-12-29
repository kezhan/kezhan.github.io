/* La machine à remonter le temps : six époques à visiter, pour les enfants de 4 et 7 ans.
 * Avec un joueur, la machine suit son niveau (Joueurs.difficulte) : petites missions à 3 ans (petits.js), grandes missions de 9 à 12 ans (grands.js).
 * Rien n'est envoyé nulle part : la progression et le carnet restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const H = window.Histoire, D = window.Dessins, SC = window.Scenes, EP = H.EPOQUES, OB = H.OBJETS;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const VITE = /[?&]vite\b/.test(location.search);   // pour les essais : les attentes sont raccourcies
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const maj = s => s.charAt(0).toUpperCase() + s.slice(1);
  const epDe = id => EP.find(e => e.id === id);
  const FLECHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-histoire-v1';
  const memo = { muet: false, fait: { 3: {}, 4: {}, 7: {}, 9: {} }, tampons: { 3: {}, 4: {}, 7: {}, 9: {} } };
  // On ne garde de la sauvegarde que ce qui a un sens : des missions et des époques qui existent, notées 1.
  // Une sauvegarde abîmée (autre chose que du JSON, valeurs absurdes) ou un localStorage interdit : on joue sans mémoire.
  try {
    const lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object' && !Array.isArray(lu)) {
      memo.muet = lu.muet === true;
      ['3', '4', '7', '9'].forEach(a => {
        const f = lu.fait && lu.fait[a], t = lu.tampons && lu.tampons[a];
        if (f && typeof f === 'object' && !Array.isArray(f)) H.MISSIONS[a].forEach(m => { if (f[m.id] === 1 || f[m.id] === true) memo.fait[a][m.id] = 1; });
        if (t && typeof t === 'object' && !Array.isArray(t)) EP.forEach(e => { if (t[e.id] === 1 || t[e.id] === true) memo.tampons[a][e.id] = 1; });
      });
    }
  } catch (e) { /* mode privé ou sauvegarde illisible */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '';
  const missions = () => H.MISSIONS[age] || [];
  const deEp = id => missions().filter(m => m.ep === id);
  const estFait = m => !!memo.fait[age][m.id];
  const epFinie = id => deEp(id).every(estFait);

  /* ---------- Le niveau du joueur (voir « le niveau » dans joueurs.js) ----------
   * Quatre séries : 3 et 9 ne s'ouvrent qu'avec un joueur, derrière les deux portes habituelles. Sans joueur, rien de tout cela ne sert. */
  const JR = window.Joueurs, SERIES = ['3', '4', '7', '9'];
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  const cran = () => joueur() ? JR.difficulte() : 0;
  const petit = () => age === '3' || age === '4';   // on ne lit pas encore : tout est dit, et la suite vient seule
  const jeune = () => { const j = joueur(); return !!j && +j.age < 6; };   // un bon niveau, mais pas encore l'âge de lire
  const parlant = () => petit() || jeune();
  const finie = a => H.MISSIONS[a].every(m => memo.fait[a][m.id]);
  const grands = () => !!joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && Object.keys(memo.fait[9]).length > 0);
  const choisirPorte = porte => !joueur() ? porte : porte === '4' && cran() < 4 && !finie('3') ? '3' : porte === '7' && grands() ? '9' : porte;
  const serieConseillee = () => choisirPorte(document.documentElement.getAttribute('data-palier') || (cran() < 6 ? '4' : '7'));
  // Combien de missions sont ouvertes d'avance. Le moteur garde un seul compte par porte : les deux séries d'une même porte forment donc une seule échelle.
  const ouvertes = {};
  function avance() {
    if (!joueur()) return 0;
    const porte = petit() ? '4' : '7', avant = age === '9' ? H.AGES[7].length : age === '4' ? H.AGES[3].length : 0;
    if (document.documentElement.getAttribute('data-palier') === porte) ouvertes[porte] = JR.avance(petit() ? H.AGES[3].concat(H.AGES[4]) : H.AGES[7].concat(H.AGES[9]));
    return Math.max(0, Math.min(missions().length, (ouvertes[porte] || 0) - avant));
  }
  const libre = () => true;      // tout est ouvert d’emblée ; l’époque conseillée brille
  const epOuverte = () => true;
  // la mission proposée : la première à faire, à partir de celles qui conviennent au joueur
  function proposee() { const ms = missions(), n = avance(); return ms.slice(n).concat(ms.slice(0, n)).find(m => !estFait(m)); }
  // Une question, un seul avis au moteur : faux dès la première erreur, vrai si elle est réussie du premier coup ; jamais pour une mission déjà réussie.
  const juges = {};
  function juge(ok, quoi) {
    if (!joueur() || !enCours || estFait(enCours)) return; const k = age + '/' + enCours.id + '/' + quoi;
    if (!juges[k]) { juges[k] = 1; JR.resultat(ok); }
  }

  /* ---------- Minuteries : tout s'arrête quand on change d'écran ---------- */
  let minuteries = [];
  const plusTard = (f, ms) => { const id = setTimeout(() => { minuteries = minuteries.filter(z => z !== id); f(); }, VITE ? Math.min(ms, 60) : ms); minuteries.push(id); return id; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; taire(); };

  /* ---------- Les sons (Web Audio) et la voix ---------- */
  let ctx = null;
  const audio = () => { if (memo.muet) return null; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; } return ctx; };
  function note(f, quand, duree, forme, vol, f2) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), o = a.createOscillator(), g = a.createGain();
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || .16, t + .012); g.gain.exponentialRampToValueAtTime(.0008, t + duree);
    o.connect(g).connect(a.destination); o.start(t); o.stop(t + duree + .03);
  }
  function souffle(quand, duree, f1, f2, vol) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), n = Math.floor(a.sampleRate * duree), buf = a.createBuffer(1, n, a.sampleRate), d = buf.getChannelData(0);
    for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n);
    const s = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(); s.buffer = buf; fl.type = 'bandpass'; fl.Q.value = 1.2;
    fl.frequency.setValueAtTime(f1, t); fl.frequency.exponentialRampToValueAtTime(f2 || f1, t + duree); g.gain.value = vol || .2;
    s.connect(fl).connect(g).connect(a.destination); s.start(t);
  }
  const sons = {
    clic() { note(520, 0, .09, 'triangle', .12, 700); },
    pop() { note(300, 0, .14, 'sine', .16, 620); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    oups() { note(392, 0, .16, 'sine', .11); note(330, .15, .26, 'sine', .11); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); },
    trouve() { [784, 988, 1175, 1568].forEach((f, i) => note(f, i * .07, .34, 'sine', .12)); note(2093, .3, .5, 'sine', .06); },
    tampon() { note(120, 0, .2, 'sine', .3, 50); souffle(0, .09, 900, 700, .3); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); },
    voyage(d) { souffle(0, d, 300, 3200, .22); note(110, 0, d, 'sawtooth', .04, 880); note(165, 0, d, 'sine', .08, 1320); for (let i = 0; i < 10; i++) note(1200 + i * 90, d * i / 10, .08, 'square', .025); note(1568, d, .5, 'sine', .12); note(2093, d + .1, .6, 'sine', .08); },
    tic() { note(1400, 0, .03, 'square', .04); }
  };
  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); try { speechSynthesis.addEventListener('voiceschanged', chercherVoix); } catch (e) { /* rien */ } }
  // ce qui s'écrit n'est pas toujours ce qui se dit : « XV<sup>e</sup> siècle avant J.-C. »
  const rang = t => t.split('').reduce((n, c, i, l) => { const V = { I: 1, V: 5, X: 10 }; return n + (V[c] < V[l[i + 1]] ? -V[c] : V[c]); }, 0);
  const oral = t => t.replace(/\b([IVX]+)<sup>(er|e)<\/sup>/g, (x, n, e) => rang(n) + e).replace(/<br>/g, ', ').replace(/<\/(td|th|p)>/g, '. ').replace(/<[^>]+>/g, '').replace(/avant\u00a0J\.-C\.|avant J\.-C\./g, 'avant Jésus-Christ').replace(/après J\.-C\./g, 'après Jésus-Christ').replace(/\u2212/g, ' moins ').replace(/[«»]/g, ' ');
  let tour = 0;
  const taire = () => { tour++; $$('.lue').forEach(e => e.classList.remove('lue')); try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(texte) {
    if (memo.muet || !('speechSynthesis' in window) || !texte) return;
    taire(); parler(texte);
  }
  function parler(texte, fin) {
    try { const u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(texte.replace(/<t[hd]><\/t[hd]>/g, '').replace(/\.?<\/t[hd]>/g, '. ').replace(/(J\.-C\.|[!?…])\.$/, '$1'), oral(texte)) : oral(texte)); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = petit() ? .88 : .96; u.pitch = 1.1; if (fin) u.onend = fin; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }
  // Plusieurs phrases à la suite ; chaque réponse s'éclaire pendant qu'on la lit. liste : [{ t: texte, e: élément ou rien }]
  function direSuite(liste) {
    if (memo.muet || !('speechSynthesis' in window)) return;
    taire(); const ici = tour; let i = 0;
    (function suite() {
      if (ici !== tour) return; if (i) { const a = liste[i - 1].e; if (a) a.classList.remove('lue'); }
      const x = liste[i++]; if (!x) return; if (x.e) x.e.classList.add('lue'); parler(x.t, suite);
    })();
  }
  const duree = texte => 1500 + texte.length * 72;   // le temps de dire (ou de lire) une phrase

  /* ---------- Confettis ---------- */
  const Fete = (() => {
    // Les confettis n'ont pas besoin de la finesse d'un écran « retina » : un point de dessin par point d'écran suffit.
    const c = $('#fete'), x = c.getContext('2d'); let L = 0, Ht = 0, p = [], marche = 0;
    const taille = () => { if (L === innerWidth && Ht === innerHeight) return; L = innerWidth; Ht = innerHeight; c.width = L; c.height = Ht; };
    function image() {
      marche = 0; x.setTransform(1, 0, 0, 1, 0, 0); x.clearRect(0, 0, L, Ht); p = p.filter(g => g.y < Ht + 30 && g.vie > 0);
      if (!p.length || document.hidden) return;   // plus rien ne bouge, ou l'onglet est caché : la boucle s'arrête
      for (const g of p) { g.vy += .16; g.x += g.vx; g.y += g.vy; g.vx *= .99; g.a += g.va; g.vie--; const co = Math.cos(g.a), si = Math.sin(g.a); x.setTransform(co, si, -si, co, g.x, g.y); x.fillStyle = g.c; x.globalAlpha = Math.min(1, g.vie / 30); x.fillRect(-g.r, -g.r * .5, g.r * 2, g.r); }
      marche = requestAnimationFrame(image);
    }
    return {
      lancer(n) { if (calme.matches) return; taille(); const T = ['#d9a441', '#3fc1b0', '#e2574c', '#fdf3dc', '#7a5fd0', '#f2c14e']; for (let i = 0; i < n; i++) p.push({ x: L / 2 + (Math.random() - .5) * L * .5, y: Ht * .35, vx: (Math.random() - .5) * 13, vy: -4 - Math.random() * 9, a: Math.random() * 6, va: (Math.random() - .5) * .4, r: 4 + Math.random() * 6, c: T[i % T.length], vie: 150 + Math.random() * 60 }); if (!marche) marche = requestAnimationFrame(image); },
      reprendre() { if (!marche && p.length) marche = requestAnimationFrame(image); },
      vider() { p = []; cancelAnimationFrame(marche); marche = 0; x.setTransform(1, 0, 0, 1, 0, 0); x.clearRect(0, 0, c.width, c.height); }
    };
  })();

  /* ---------- Le tunnel du temps ---------- */
  const Vortex = (() => {
    // Le tunnel est flou par nature : on le dessine dans une image réduite, que le navigateur agrandit.
    // Le fond (un dégradé fixe) est laissé à la feuille de style : rien à repeindre à chaque image.
    const c = $('#vortex'), x = c.getContext('2d'); let L = 0, Ht = 0, t0 = 0, marche = 0, grains = [], actif = false;
    const CH = ['XII', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X', 'XI'];
    const taille = () => { L = innerWidth; Ht = innerHeight; const d = Math.min(1, 640 / Math.max(L, Ht)); c.width = Math.round(L * d); c.height = Math.round(Ht * d); x.setTransform(d, 0, 0, d, 0, 0); };
    function dessiner(t) {
      const cx = L / 2, cy = Ht / 2, R = Math.hypot(L, Ht) / 2;
      x.setLineDash([]); x.clearRect(0, 0, L, Ht);
      x.lineCap = 'butt';
      for (let i = 0; i < 26; i++) { const a = i / 26 * 6.283 + t * .5, r1 = R * (.12 + (i % 3) * .05), r2 = R * 1.1; x.strokeStyle = 'rgba(255,225,150,' + (.04 + (i % 4) * .02) + ')'; x.lineWidth = 3 + (i % 3) * 4; x.beginPath(); x.moveTo(cx + Math.cos(a) * r1, cy + Math.sin(a) * r1); x.lineTo(cx + Math.cos(a) * r2, cy + Math.sin(a) * r2); x.stroke(); }
      x.lineCap = 'round';
      for (let i = 0; i < 9; i++) {
        const p = (i / 9 + t * .42) % 1, r = R * p * p * 1.15 + 6, al = Math.min(1, p / .12) * (1 - p * .45);
        x.strokeStyle = i % 2 ? 'rgba(217,164,65,' + al + ')' : 'rgba(63,193,176,' + al + ')'; x.lineWidth = 2 + p * 12;
        x.setLineDash([r * .2, r * .1]); x.lineDashOffset = (i % 2 ? 1 : -1) * t * r * 1.4; x.beginPath(); x.arc(cx, cy, r, 0, 6.283); x.stroke();
        if (i % 3 === 0 && r > 40) {
          x.setLineDash([]); x.fillStyle = 'rgba(253,243,220,' + al * .9 + ')'; x.font = '800 ' + Math.round(r * .16) + 'px "Baloo 2", sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle';
          for (let k = 0; k < 12; k++) { const a = k / 12 * 6.283 - 1.571 - t * 1.3, co = Math.cos(a), si = Math.sin(a); if (Math.abs(co * r * .8) > L / 2 + r * .2 || Math.abs(si * r * .8) > Ht / 2 + r * .2) continue; x.save(); x.translate(cx + co * r * .8, cy + si * r * .8); x.rotate(a + 1.571); x.fillText(CH[k], 0, 0); x.restore(); }
        }
      }
      x.setLineDash([]); x.fillStyle = '#fff';
      for (const g of grains) { const p = (g.p + t * g.v) % 1, r = R * p * p, a = g.a + t * .8, l = 2 + p * 5; x.globalAlpha = Math.min(1, p * 3) * .85; x.fillRect(cx + Math.cos(a) * r - l / 2, cy + Math.sin(a) * r - l / 2, l, l); }
      x.globalAlpha = 1;
    }
    function image(now) { if (document.hidden) { marche = 0; return; } marche = requestAnimationFrame(image); dessiner((now - t0) / 1000); }
    return {
      lancer() { taille(); actif = true; grains = []; for (let i = 0; i < 60; i++) grains.push({ p: Math.random(), v: .3 + Math.random() * .5, a: Math.random() * 6.283 }); t0 = performance.now(); cancelAnimationFrame(marche); marche = 0; if (calme.matches) dessiner(.8); else marche = requestAnimationFrame(image); },
      reprendre() { if (actif && !marche && !calme.matches) marche = requestAnimationFrame(image); },
      arreter() { actif = false; cancelAnimationFrame(marche); marche = 0; }
    };
  })();

  /* ---------- Les écrans ---------- */
  let ecran = 'accueil', enCours = null, epAffichee = '';
  let choixDits = [];   // les réponses proposées, à lire après la question
  let question = '';   // la question de l'étape en cours, quand elle s'ajoute à la consigne : elle est dite à voix haute, elle aussi
  const parole = () => { const c = enCours.dit || enCours.consigne; return question ? c + ' ' + question : c; };
  const direTout = () => direSuite([{ t: parole() }].concat(choixDits));
  // une nouvelle question, avec ses boutons : gardée pour le bouton « écouter », et dite tout de suite à qui ne lit pas encore
  function poserQuestion(q, choix, premiere) { if (!joueur()) return; question = q; choixDits = choix; if (!premiere && parlant()) direSuite([{ t: q }].concat(choix)); }
  function montrer(nom) {
    ecran = nom; document.body.dataset.ecran = nom; document.body.dataset.age = petit() ? '4' : age === '9' ? '7' : age; document.body.dataset.serie = age;
    ['accueil', 'machine', 'jeu'].forEach(e => { $('#' + e).hidden = e !== nom; });
    $('#lien-jeux').hidden = nom === 'jeu'; $('#btn-machine').hidden = nom !== 'jeu';
    $('#btn-age').hidden = nom !== 'machine'; $('#btn-carnet').hidden = nom === 'accueil'; $('#reecouter').hidden = nom !== 'machine' || !parlant() || !window.speechSynthesis;
    if (nom !== 'jeu') { $('#barre-centre').textContent = ''; document.body.dataset.ep = ''; }
    if (nom === 'jeu') ajuster();
  }
  function majCarnet() { $('#compte-carnet').textContent = missions().filter(estFait).length; }
  // Sous un voile (voyage, fin de mission, carnet), le décor ne s'anime plus : il ne coûte rien.
  const couvrir = () => document.body.classList.toggle('couvert', !$('#fin').hidden || !$('#carnet').hidden || !$('#voyage').hidden);

  function accueil() { toutArreter(); enCours = null; montrer('accueil'); }
  const MAISON = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 11.500 12 4.500l8 7M6.500 10v9.500h11V10" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  function choisirAge(a) {
    age = a; const b = $('#btn-age'), j = joueur(); b.innerHTML = j ? MAISON : '<b>' + a + '</b> ans'; b.setAttribute('aria-label', j ? 'Retour à l’accueil' : 'Changer d’âge');
    majCarnet(); machine(true);
  }
  // les deux boutons discrets : la série d'avant, toujours ; celle d'après, quand elle convient ou quand celle-ci est finie
  function majSeries() {
    const i = SERIES.indexOf(age), j = joueur(), avant = $('#serie-avant'), apres = $('#serie-apres');
    avant.hidden = !j || i < 1; apres.hidden = !j || i > 2 || !(i === 0 || finie(age) || SERIES.indexOf(serieConseillee()) > i); $('#series').hidden = avant.hidden && apres.hidden;
    avant.onclick = () => { sons.clic(); choisirAge(SERIES[i - 1]); }; apres.onclick = () => { sons.clic(); choisirAge(SERIES[i + 1]); };
  }

  /* ---------- Le tableau de bord de la machine ---------- */
  let epoquesPretes = false;
  function preparerEpoques() {
    if (epoquesPretes) return; epoquesPretes = true;
    $('#epoques').innerHTML = EP.map(e => '<div class="epoque" data-ep="' + e.id + '"><button class="epoque-bouton" data-ep="' + e.id + '">' +
      '<span class="hublot-mini">' + SC.scene(e.id, { mini: 1 }) + '<span class="verrou" hidden>' + D.icone('cadenas') + '</span><span class="tampon-mini" hidden>Visité</span></span>' +
      '<span class="epoque-nom">' + e.nom + '</span><span class="epoque-quand">' + e.quand + '</span></button><div class="pastilles"></div></div>').join('');
  }
  let ditMachine = '';
  $('#reecouter').onclick = () => { sons.clic(); dire(ditMachine); };
  function machine(parle) {
    toutArreter(); enCours = null; preparerEpoques(); montrer('machine'); majSeries(); couvrir(); const j = joueur(), offre = j && proposee();
    const tout = EP.every(e => epFinie(e.id));
    $('#titre-machine').textContent = tout ? 'Tu as visité toutes les époques\u00a0!' : 'Où allons-nous\u00a0?';
    EP.forEach((e, i) => {
      const ms = deEp(e.id), ouverte = epOuverte(i), finie = epFinie(e.id), prochaine = j ? offre : ms.find(m => !estFait(m)), el = $('.epoque[data-ep="' + e.id + '"]');
      el.className = 'epoque' + (ouverte ? '' : ' fermee') + (finie ? ' finie' : '') + (ouverte && !finie && (!j || ms.indexOf(offre) >= 0) ? ' active' : '');
      $('.epoque-bouton', el).setAttribute('aria-label', e.nom + ', ' + e.quand + (ouverte ? '' : ' (pas encore ouverte)'));
      $('.verrou', el).hidden = ouverte; $('.tampon-mini', el).hidden = !finie;
      $('.pastilles', el).innerHTML = ms.map((m, k) => { const ok = true; return '<button class="pastille' + (estFait(m) ? ' faite' : '') + (m === prochaine && ouverte ? ' prochaine' : '') + '" data-mission="' + m.id + '"' + (ok ? '' : ' disabled') + ' aria-label="Mission ' + (k + 1) + '\u00a0: ' + m.titre + (estFait(m) ? ' (réussie)' : '') + '">' + (estFait(m) ? '<svg viewBox="0 0 24 24"><path d="M5 12.500l4.500 4.500L19 7" fill="none" stroke="currentColor" stroke-width="3.6" stroke-linecap="round" stroke-linejoin="round"/></svg>' : (k + 1)) + '</button>'; }).join('');
    });
    if (parle && parlant()) plusTard(() => dire(ditMachine = tout ? 'Tu as visité toutes les époques\u00a0! Tu peux rejouer.' : 'Où allons-nous\u00a0? Touche une époque.' + (j ? ' Celle qui brille, c’est\u00a0: ' + epDe(offre.ep).nom + '.' : '')), 300);
  }
  $('#epoques').addEventListener('click', e => {
    const p = e.target.closest('.pastille'), b = e.target.closest('.epoque-bouton');
    if (p && !p.disabled) { sons.clic(); const m = missions().find(z => z.id === p.dataset.mission); partir(m); return; }
    if (!b) return;
    const i = EP.findIndex(z => z.id === b.dataset.ep), ep = EP[i];
    // époque fermée : on nomme la première époque à finir, celle que l'enfant peut jouer
    if (!epOuverte(i)) { sons.oups(); const t = 'Pour aller plus loin, termine d’abord\u00a0: ' + (joueur() ? epDe(proposee().ep) : EP.find(e => !epFinie(e.id)) || EP[i - 1]).nom + '.'; bulleMachine(t); return; }
    sons.clic(); const ms = deEp(ep.id), offre = joueur() && proposee(); partir(ms.indexOf(offre) >= 0 ? offre : ms.find(m => !estFait(m)) || ms[0]);
  });
  function bulleMachine(t) { const b = $('#bulle-machine'); b.innerHTML = '<span class="aide-tete">' + D.mascotte() + '</span><p>' + t + '</p>'; b.hidden = false; b.classList.remove('visible'); void b.offsetWidth; b.classList.add('visible'); if (parlant()) dire(t); plusTard(() => { b.hidden = true; }, duree(t) + 1200); }

  /* ---------- Le voyage dans le temps ---------- */
  let voyageN = 0;
  function partir(m) { if (ecran === 'jeu' && epAffichee === m.ep) lancer(m); else voyager(epDe(m.ep), () => lancer(m)); }
  function voyager(ep, puis) {
    toutArreter(); $('#bulle-machine').hidden = true;
    const v = $('#voyage'), T = VITE ? 260 : calme.matches ? 1300 : 2900;
    $('#voyage-nom').textContent = ep.nom; const cpt = $('#voyage-compteur'); cpt.textContent = 'Aujourd’hui';
    v.hidden = false; v.className = 'voile voyage part'; couvrir(); Vortex.lancer(); sons.voyage(T / 1000 * .8);
    const t0 = performance.now(), n = ++voyageN; let dernier = 0;
    (function compte(now) {
      const p = Math.min(1, (now - t0) / (T * .72));
      if (p > .1) { const n = Math.round(ep.ans * Math.pow((p - .1) / .9, 2.2) / (ep.ans > 900 ? 100 : 10)) * (ep.ans > 900 ? 100 : 10); if (n !== dernier) { dernier = n; cpt.textContent = n ? 'il y a ' + n.toLocaleString('fr-FR') + '\u00a0ans' : 'Aujourd’hui'; } }
      if (p < 1 && !v.hidden && n === voyageN) requestAnimationFrame(compte); else if (n === voyageN) cpt.textContent = maj(ep.quand);
    })(t0);
    // minuteries à part : lancer() arrête toutes les autres
    setTimeout(() => { if (n !== voyageN) return; $('#fin').hidden = true; puis(); v.classList.add('arrive'); }, T * .8);
    setTimeout(() => { if (n !== voyageN) return; v.hidden = true; Vortex.arreter(); couvrir(); if (parlant() && enCours) direTout(); }, T + (VITE ? 0 : 450));
  }

  /* ---------- La scène et ses objets ---------- */
  const hublot = $('#hublot'), tableau = $('#tableau');
  function ajuster() {
    const c = $('#cadre'), w = c.clientWidth, h = c.clientHeight; if (!w || !h) return;
    // sur un écran très bas (téléphone couché), le hublot s'élargit : la scène est alors un peu rognée en haut, jamais en bas
    const r = Math.max(.75, Math.min(h < 340 ? 2 : 1.5, w / h)); let W = w, Hh = w / r; if (Hh > h) { Hh = h; W = h * r; }
    hublot.style.width = Math.floor(W) + 'px'; hublot.style.height = Math.floor(Hh) + 'px';
  }
  window.addEventListener('resize', ajuster);
  // la place laissée à la scène change aussi quand la consigne passe sur deux lignes ou quand la police arrive
  if (window.ResizeObserver) new ResizeObserver(() => ajuster()).observe($('#cadre'));
  let surObjet = null, verrou = false, modeTableau = false, tDepart = 0;
  function poser(liste) {
    // sur un petit hublot, les objets grossissent pour rester faciles à toucher (44 px au moins)
    const u = Math.max(hublot.clientWidth / 1200, hublot.clientHeight / 800) || 1, gros = Math.min(1.5, Math.max(1, 47 / (96 * u)));
    const places = melange(SC.PLACES).slice(0, liste.length), g = $('.objets', hublot);
    const t = liste.map((o, i) => ({ o: o, p: places[i] })).sort((a, b) => a.p[1] - b.p[1]);
    g.innerHTML = t.map((z, i) => '<g class="objet" data-id="' + z.o.id + '" tabindex="0" role="button" aria-label="' + OB[z.o.id].un + '" transform="translate(' + z.p[0] + ' ' + z.p[1] + ') scale(' + +(z.p[2] * gros).toFixed(3) + ')">' +
      '<circle class="halo" r="62" fill="url(#hg-indice)"/><g class="corps-objet" style="animation-delay:' + i * 70 + 'ms"><ellipse cx="0" cy="44" rx="34" ry="7" fill="#000" opacity=".16"/>' + D.g(z.o.id) + '</g>' + (z.o.cache ? '<g class="cachette">' + SC.CACHES[enCours.ep] + '</g>' : '') + '<circle class="touche" r="60" fill="transparent"/></g>').join('');
  }
  const viderObjets = () => { const g = $('.objets', hublot); if (g) g.innerHTML = ''; };
  hublot.addEventListener('click', e => { const o = e.target.closest('.objet'); if (o && surObjet && !verrou) surObjet(o.dataset.id, o); });
  hublot.addEventListener('keydown', e => { if (e.key !== 'Enter' && e.key !== ' ') return; const o = e.target.closest('.objet'); if (o && surObjet && !verrou) { e.preventDefault(); surObjet(o.dataset.id, o); } });
  const secouer = el => { const c = el.classList.contains('carte') ? 'secoue' : 'non'; el.classList.remove(c); void el.getBoundingClientRect(); el.classList.add(c); };
  const indice = el => { if (el) el.classList.add('indice'); };

  /* ---------- La bulle d'aide : elle explique, elle ne gronde jamais ---------- */
  let aideN = 0;
  function cacherAide() { aideN++; ['#aide-scene', '#aide-tableau'].forEach(s => { const a = $(s); if (!a) return; a.classList.remove('visible'); a.innerHTML = ''; if (s === '#aide-scene') a.hidden = true; }); }
  function aide(texte, o) {
    o = o || {}; cacherAide(); const n = aideN, hote = $(modeTableau ? '#aide-tableau' : '#aide-scene');
    hote.className = 'aide ' + (o.bon ? 'bon' : 'astuce'); hote.hidden = false;
    hote.innerHTML = '<span class="aide-tete">' + D.mascotte() + '</span><div class="aide-texte"><p>' + texte + '</p>' + (o.plus || '') + '</div>' +
      (o.suite ? '<button class="gros moyen" id="aide-suite">' + (o.etiquette || 'Continuer') + FLECHE + '</button>' : o.reste ? '' : '<button class="fermer" aria-label="Fermer l’aide"><svg viewBox="0 0 24 24"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round"/></svg></button>');
    void hote.offsetWidth; hote.classList.add('visible');
    if (modeTableau) hote.scrollIntoView({ block: 'nearest' });
    if (parlant() && !o.muette) dire(texte);
    if (o.suite) {
      const b = $('#aide-suite', hote); b.onclick = () => { if (n !== aideN) return; sons.clic(); cacherAide(); taire(); o.suite(); };
      if (petit()) plusTard(() => { if (n === aideN) b.click(); }, duree(texte) + 900); else plusTard(() => { if (n === aideN) b.focus(); }, 300);
    } else if (!o.reste) {
      $('.fermer', hote).onclick = () => { if (n === aideN) cacherAide(); };
      if (petit()) plusTard(() => { if (n === aideN) cacherAide(); }, duree(texte) + 600);
    }
    return hote;
  }
  function pions(i, n) { $('#plateau').innerHTML = '<div class="pions" aria-label="Étape ' + Math.min(i + 1, n) + ' sur ' + n + '">' + Array.from({ length: n }, (_, k) => '<i class="' + (k < i ? 'fait' : k === i ? 'ici' : '') + '"></i>').join('') + '</div>'; }

  /* ---------- Lancer une mission ---------- */
  function lancer(m) {
    toutArreter(); cacherAide(); Fete.vider(); $('#fin').hidden = true;
    enCours = m; question = ''; choixDits = []; const ep = epDe(m.ep); verrou = false; surObjet = null;
    montrer('jeu'); document.body.dataset.ep = m.ep;
    if (epAffichee !== m.ep || !$('.scene', hublot)) { hublot.innerHTML = SC.scene(m.ep) + '<div class="aide" id="aide-scene" hidden></div>'; epAffichee = m.ep; }
    viderObjets();
    $('#barre-centre').innerHTML = '<b>' + ep.nom + '</b><span>' + m.titre + '</span>';
    $('#consigne-txt').textContent = m.consigne; $('#plateau').innerHTML = '';
    modeTableau = m.type !== 'intrus' && m.type !== 'cache';
    tableau.hidden = !modeTableau; tableau.className = 'tableau t-' + m.type; $('#tableau-dedans').innerHTML = ''; hublot.classList.toggle('derriere', modeTableau);
    ajuster(); JEUX[m.type](m, ep); ajuster(); couvrir();
    // le deuxième toucher d'un double toucher sur « Mission suivante » ne doit pas tomber sur la nouvelle mission
    const j = $('#jeu'); j.classList.add('depart'); clearTimeout(tDepart); tDepart = setTimeout(() => j.classList.remove('depart'), 350);
    if (parlant() && $('#voyage').hidden) plusTard(direTout, 350);
  }
  $('#redire').onclick = () => { if (enCours) { sons.clic(); direTout(); } };

  const JEUX = {};

  /* ----- L'intrus : à 4 ans on le touche ; à 7 ans on explique pourquoi ----- */
  JEUX.intrus = (m, ep) => {
    // l'ordre des intrus change d'une partie à l'autre ; la scène, elle, reste de plus en plus fournie
    const tirage = melange(m.manches), manches = m.manches.map((z, k) => Object.assign({}, tirage[k], { n: z.n }));
    let i = 0, erreurs = 0, mm;
    const manche = () => {
      mm = manches[i]; erreurs = 0; verrou = false; pions(i, manches.length);
      poser(melange(melange(ep.objets).slice(0, mm.n).concat(mm.intrus)).map(id => ({ id: id })));
    };
    const suivant = () => { i++; if (i < manches.length) { cacherAide(); manche(); } else { pions(i, i); terminer(m); } };
    surObjet = (id, el) => {
      const o = OB[id];
      if (id === mm.intrus) {
        verrou = true; sons.trouve(); el.classList.remove('indice'); el.classList.add('trouve');
        if (petit()) { juge(true, id); plusTard(() => el.classList.add('repart'), 500); aide('Oui\u00a0! ' + maj(o.le) + ' n’existait pas encore ' + ep.au + '.', { bon: 1, suite: suivant }); }
        else raisons(mm, el, suivant);
      } else {
        erreurs++; sons.oups(); secouer(el); juge(false, mm.intrus);
        aide(petit() ? maj(o.le) + '\u00a0? ' + o.dit + ' C’est bien de cette époque. Cherche un objet d’aujourd’hui\u00a0!' : '<b>' + maj(o.le) + '</b> est bien de cette époque. ' + o.fait + ' Cherche encore l’intrus\u00a0!');
        if (erreurs >= 2) indice($('.objet[data-id="' + mm.intrus + '"]', hublot));
      }
    };
    manche();
  };
  function raisons(mm, el, suivant) {
    const liste = melange(mm.raisons);   // la bonne raison n'est jamais deux fois de suite à la même place… sauf par hasard
    const hote = aide(mm.q, { bon: 1, reste: 1, plus: '<div class="raisons">' + liste.map((r, k) => '<button class="raison" data-k="' + k + '">' + r.t + '</button>').join('') + '</div><p class="reponse" id="reponse" aria-live="polite"></p>', muette: 1 });
    hote.classList.add('question');
    poserQuestion(mm.q, $$('.raison', hote).map(b => ({ t: liste[+b.dataset.k].t + '.', e: b })));
    $$('.raison', hote).forEach(b => { b.onclick = () => {
      const r = liste[+b.dataset.k];
      if (r.ok) { juge(true, mm.intrus); question = ''; choixDits = []; sons.bon(); el.classList.add('repart'); aide(mm.bravo, { bon: 1, suite: suivant }); }
      else { juge(false, mm.intrus); sons.oups(); b.disabled = true; b.classList.add('non'); $('#reponse', hote).textContent = r.non; if (parlant()) dire(r.non); }
    }; });
  }

  /* ----- Cherche et trouve ----- */
  JEUX.cache = (m, ep) => {
    // les objets à chercher sont tirés au sort parmi ceux de l'époque (m.garde : ceux qu'on cherche toujours)
    const garde = m.garde || [], lot = melange(m.chercher.concat(m.leurres || [], m.reserve || []).filter(id => garde.indexOf(id) < 0)), nb = m.chercher.length - garde.length;
    const chercher = melange(garde.concat(lot.slice(0, nb))), leurres = lot.slice(nb, nb + (m.leurres || []).length);
    const reste = chercher.slice(); let erreurs = 0, veille = 0;
    const plateau = () => { $('#plateau').innerHTML = '<div class="a-trouver">' + chercher.map(id => '<span class="' + (reste.indexOf(id) < 0 ? 'trouve' : '') + '" title="' + OB[id].un + '">' + D.icone(id) + '</span>').join('') + '</div>'; };
    const coupDePouce = () => indice($('.objet[data-id="' + reste[0] + '"]', hublot));
    const veiller = () => { clearTimeout(veille); veille = plusTard(coupDePouce, 16000); };
    poser(melange(chercher.map(id => ({ id: id, cache: !!m.caches })).concat(leurres.map(id => ({ id: id }))))); plateau(); veiller();
    surObjet = (id, el) => {
      const o = OB[id], k = reste.indexOf(id);
      if (k >= 0) {
        reste.splice(k, 1); sons.trouve(); el.classList.remove('indice'); el.classList.add('trouve', 'pris'); plateau(); veiller();
        if (!reste.length) { juge(true, 'tout'); verrou = true; aide('Bravo\u00a0! ' + maj(o.un) + '. ' + (petit() ? o.dit : o.fait), { bon: 1, suite: () => terminer(m) }); }
        else aide('Bravo\u00a0! ' + maj(o.un) + '. ' + (petit() ? o.dit : o.fait), { bon: 1 });
      } else if (chercher.indexOf(id) < 0) {
        erreurs++; sons.oups(); secouer(el); juge(false, 'tout');
        aide(maj(o.le) + '\u00a0? ' + o.dit + ' Mais ce n’est pas dans ta liste\u00a0: regarde les images en haut.');
        if (erreurs >= 2) coupDePouce();
      }
    };
  };

  /* ----- Habiller un personnage de l'époque ----- */
  JEUX.habille = m => {
    const tenue = {}; let k = 0;
    $('#tableau-dedans').innerHTML = '<div class="habille"><div class="mannequin" id="mannequin"></div><div class="choix-zone"><h3 id="q-habille"></h3><div class="choix" id="choix"></div></div></div>';
    const dessiner = () => { $('#mannequin').innerHTML = D.perso(tenue); };
    const etape = () => {
      const e = m.etapes[k]; pions(k, m.etapes.length); $('#q-habille').textContent = e.q; question = e.q;
      if (k && petit()) dire(e.q);   // à 4 ans, on ne sait pas lire la question
      $('#choix').innerHTML = melange(e.choix).map(id => '<button class="carte piece p-' + e.partie + '" data-id="' + id + '">' + D.piece(e.partie, id) + '</button>').join('');
      $$('#choix .carte').forEach(b => { b.onclick = () => {
        const id = b.dataset.id;
        juge(id === e.bon, e.partie);
        if (id === e.bon) {
          sons.bon(); tenue[e.partie] = id; dessiner(); $('#mannequin').classList.remove('pop'); void $('#mannequin').offsetWidth; $('#mannequin').classList.add('pop');
          $$('#choix .carte').forEach(z => { z.disabled = true; }); b.classList.add('oui');
          aide(e.oui, { bon: 1, suite: () => { k++; if (k < m.etapes.length) etape(); else { pions(k, k); $('#choix').innerHTML = ''; $('#q-habille').textContent = m.qui + ' est prêt\u00a0!'; $('#mannequin').classList.add('danse'); plusTard(() => terminer(m), 1300); } } });
        } else { sons.oups(); b.disabled = true; b.classList.add('non'); aide(e.non[id]); }
      }; });
    };
    dessiner(); etape();
  };

  /* ----- Avant / après : toucher les images de la plus ancienne à la plus récente ----- */
  JEUX.ordre = m => {
    const manches = melange(m.manches); let i = 0;
    const manche = () => {
      const mm = manches[i], n = mm.cartes.length; let k = 0, erreurs = 0; pions(i, manches.length);
      let ordre = melange(mm.cartes); if (ordre.join() === mm.cartes.join()) ordre = ordre.reverse();
      $('#tableau-dedans').innerHTML = '<div class="ordre"><div class="pioche" id="pioche">' + ordre.map(id => '<button class="carte image" data-id="' + id + '" aria-label="' + OB[id].un + '">' + D.icone(id) + '<span>' + maj(OB[id].un) + '</span></button>').join('') + '</div>' +
        '<div class="rangee"><span class="borne">Avant</span>' + mm.cartes.map((c, j) => '<div class="case" data-j="' + j + '"><b>' + (j + 1) + '</b></div>').join('<span class="vers">' + FLECHE + '</span>') + '<span class="borne">Après</span></div></div>';
      $$('#pioche .carte').forEach(b => { b.onclick = () => {
        if (b.dataset.id === mm.cartes[k]) {
          sons.pose(); const c = $('.case[data-j="' + k + '"]'); c.innerHTML = D.icone(b.dataset.id) + '<span>' + maj(OB[b.dataset.id].un) + '</span>'; c.classList.add('pleine'); b.classList.add('partie'); b.disabled = true; k++; cacherAide();
          if (k === n) { juge(true, mm.cartes.join()); sons.bon(); aide('Bravo\u00a0! ' + mm.aide, { bon: 1, suite: () => { i++; if (i < manches.length) manche(); else { pions(i, i); terminer(m); } } }); }
        } else { juge(false, mm.cartes.join()); erreurs++; sons.oups(); secouer(b); aide((k === 0 ? 'Pas tout à fait. ' : 'Presque\u00a0! ') + mm.aide); if (erreurs >= 2) indice($('#pioche .carte[data-id="' + mm.cartes[k] + '"]')); }
      }; });
    };
    manche();
  };

  /* ----- Comment on vivait : maison, nourriture, écriture, déplacements ----- */
  JEUX.vie = m => {
    const questions = melange(m.questions); let i = 0;   // les questions et leurs réponses sont mélangées à chaque partie
    const poser = () => {
      const q = questions[i], choix = melange(q.choix); pions(i, questions.length);
      $('#tableau-dedans').innerHTML = '<div class="vie"><h3 class="question-vie"><span class="ic-cat">' + D.icone(q.ic) + '</span>' + q.q + '</h3><div class="reponses">' +
        choix.map((c, k) => '<button class="carte reponse' + (c.ic ? '' : ' sans') + '" data-k="' + k + '">' + (c.ic ? D.icone(c.ic) : '') + '<span>' + c.t + '</span></button>').join('') + '</div></div>';
      poserQuestion(q.q, $$('.reponse', tableau).map(b => ({ t: choix[+b.dataset.k].t + '.', e: b })), !i);
      $$('.reponse', tableau).forEach(b => { b.onclick = () => {
        const c = choix[+b.dataset.k]; juge(!!c.ok, q.q);
        if (c.ok) { sons.bon(); b.classList.add('oui'); $$('.reponse', tableau).forEach(z => { z.disabled = true; }); aide(c.plus, { bon: 1, suite: () => { i++; if (i < questions.length) poser(); else { pions(i, i); terminer(m); } } }); }
        else { sons.oups(); b.disabled = true; b.classList.add('non'); aide(c.non); }
      }; });
    };
    poser();
  };

  /* ----- 3 ans : deux images, une question dite ----- */
  JEUX.deux = m => {
    const questions = melange(m.questions).slice(0, m.n); let i = 0;
    const poser = () => {
      const q = questions[i]; let fini = false; pions(i, questions.length);
      $('#tableau-dedans').innerHTML = '<div class="deux"><h3 class="question-vie">' + q.q + '</h3><div class="choix2">' + melange([q.bon, q.faux]).map(id => '<button class="carte grande" data-id="' + id + '" aria-label="' + OB[id].un + '">' + D.icone(id) + '</button>').join('') + '</div></div>';
      poserQuestion(q.q, [], !i);
      $$('.carte', tableau).forEach(b => { b.onclick = () => {
        if (fini) return; const ok = b.dataset.id === q.bon; juge(ok, q.bon);
        if (ok) { fini = true; sons.bon(); b.classList.remove('indice'); b.classList.add('oui'); $$('.carte', tableau).forEach(z => { z.disabled = true; }); aide(q.oui, { bon: 1, suite: () => { i++; if (i < questions.length) poser(); else { pions(i, i); terminer(m); } } }); }
        else { sons.oups(); b.disabled = true; b.classList.add('non'); indice($('.carte[data-id="' + q.bon + '"]', tableau)); aide(q.non); }
      }; });
    };
    poser();
  };

  /* ----- 9 à 12 ans : l'enquête, avec ou sans document ----- */
  JEUX.enquete = m => {
    // des questions tirées au sort, mais toujours de la plus simple à la plus difficile
    const questions = melange(m.questions.map((q, k) => k)).slice(0, m.n).sort((a, b) => a - b).map(k => m.questions[k]); let i = 0;
    $('#tableau-dedans').innerHTML = '<div class="enquete' + (m.doc ? ' avec-doc' : '') + '">' + (m.doc ? '<section class="document" tabindex="0" aria-label="Document"><h3>' + m.doc.titre + '</h3>' + m.doc.html + '<small>' + m.doc.source + '</small></section>' : '') + '<div class="cote-question"></div></div>';
    const poser = () => {
      const q = questions[i], choix = melange(q.choix); pions(i, questions.length);
      $('.cote-question', tableau).innerHTML = '<h3 class="question-vie">' + '<span>' + q.q + '</span></h3><div class="reponses r' + choix.length + '">' + choix.map((c, k) => '<button class="carte reponse sans" data-k="' + k + '"><span>' + maj(c.t) + '</span></button>').join('') + '</div>';
      tableau.scrollTop = 0;
      poserQuestion((m.doc && !i ? m.doc.titre + '. ' + m.doc.html + ' ' : '') + q.q, $$('.reponse', tableau).map(b => ({ t: choix[+b.dataset.k].t + '.', e: b })), !i);
      $$('.reponse', tableau).forEach(b => { b.onclick = () => {
        const c = choix[+b.dataset.k]; juge(!!c.ok, q.q);
        if (c.ok) { sons.bon(); b.classList.add('oui'); $$('.reponse', tableau).forEach(z => { z.disabled = true; }); aide(c.plus, { bon: 1, suite: () => { i++; if (i < questions.length) poser(); else { pions(i, i); terminer(m); } } }); }
        else { sons.oups(); b.disabled = true; b.classList.add('non'); aide(c.non); }
      }; });
    };
    poser();
  };

  /* ----- La frise des époques et l'ordre des inventions : on glisse (ou on touche) chaque carte vers sa case ----- */
  function ranger(m, def) {
    const n = m.cartes.length, places = {}; let choisie = null, doigt = null, dernierDoigt = 0;
    const memeAge = (a, b) => (m.egaux || []).some(g => g.indexOf(a) >= 0 && g.indexOf(b) >= 0);
    $('#tableau-dedans').innerHTML = '<div class="frise n' + n + (m.type === 'reperes' ? ' repere' : '') + '"><div class="ligne"><span class="borne">Le plus ancien</span><div class="cases">' + m.cartes.map((c, j) => '<button class="case" data-j="' + j + '" aria-label="Case ' + (j + 1) + '"><b>' + (j + 1) + '</b></button>').join('') + '</div><span class="borne">Le plus récent</span></div>' +
      '<div class="pioche" id="pioche">' + melange(m.cartes).map(id => '<button class="carte image a-ranger" data-id="' + id + '" aria-label="' + def(id).nom + '">' + def(id).image + '<span>' + def(id).nom + '</span>' + (m.dates ? '<small>' + def(id).quand.replace('J.-C.', '<span style="white-space:nowrap">J.-C.</span>') + '</small>' : '') + '</button>').join('') + '</div></div>';
    pions(0, n);
    const choisir = b => { $$('#pioche .carte').forEach(z => z.classList.toggle('choisie', z === b && choisie !== b)); choisie = choisie === b ? null : b; $('.cases', tableau).classList.toggle('attend', !!choisie); if (choisie && jeune()) dire(def(b.dataset.id).nom + (m.dates ? ', ' + def(b.dataset.id).quand : '') + '.'); };
    const tenter = (b, c) => {
      const id = b.dataset.id, vrai = m.cartes.indexOf(id); let j = +c.dataset.j; if (c.classList.contains('pleine')) return;
      // deux inventions « presque du même âge » : la carte est acceptée dans l'une ou l'autre case, puis rangée à sa vraie place
      if (j !== vrai && memeAge(id, m.cartes[j]) && places[vrai] == null) { j = vrai; c = $('.case[data-j="' + j + '"]', tableau); }
      if (j === vrai) {
        places[j] = id; sons.pose(); c.classList.add('pleine'); c.innerHTML = def(id).image + '<span>' + def(id).nom + '</span><small>' + def(id).quand.replace('J.-C.', '<span style="white-space:nowrap">J.-C.</span>') + '</small>'; c.disabled = true; b.remove(); choisie = null; $('.cases', tableau).classList.remove('attend'); cacherAide();
        const fait = Object.keys(places).length; pions(fait, n);
        if (fait === n) { juge(true, 'tout'); sons.bon(); aide('Bravo, tout est à sa place\u00a0! ' + (m.egaux ? 'La roue et l’écriture ont presque le même âge\u00a0: un peu plus de 5\u00a0000\u00a0ans.' : ''), { bon: 1, suite: () => terminer(m) }); }
      } else {
        juge(false, 'tout'); sons.oups(); secouer(b);
        aide((j > vrai ? 'Cette case est trop tard sur la frise\u00a0! ' : 'Cette case est trop tôt sur la frise\u00a0! ') + def(id).repere);
      }
    };
    const surCase = c => { if (choisie) tenter(choisie, c); else if (!c.classList.contains('pleine')) aide('Choisis d’abord une carte, puis touche sa case sur la frise. Tu peux aussi la faire glisser.'); };
    // Au doigt, tout se décide quand le doigt se lève (le « clic » qui suit n'arrive pas toujours, par exemple juste après un glisser) ;
    // le clic ne sert donc qu'au clavier. Un seul doigt à la fois : le deuxième est ignoré.
    const recent = () => performance.now() - dernierDoigt < 700;
    $$('#pioche .carte').forEach(b => {
      b.addEventListener('click', () => { if (recent()) return; sons.clic(); choisir(b); });
      // Sans ceci, une carte lâchée d'un geste vif (un « lancer ») fait avaler par le navigateur les touchers de la seconde qui suit.
      b.addEventListener('touchstart', e => { if (e.cancelable) e.preventDefault(); }, { passive: false });
      b.addEventListener('pointerdown', e => {
        if (e.button || doigt !== null) return; doigt = e.pointerId;
        const x0 = e.clientX, y0 = e.clientY; let bouge = false;
        const mv = z => { if (z.pointerId !== doigt) return; if (!bouge && Math.hypot(z.clientX - x0, z.clientY - y0) < 10) return; bouge = true; b.classList.add('vole'); b.style.transform = 'translate(' + (z.clientX - x0) + 'px,' + (z.clientY - y0) + 'px) scale(1.06)'; z.preventDefault(); };
        const fin = z => {
          if (z.pointerId !== doigt) return;
          window.removeEventListener('pointermove', mv); window.removeEventListener('pointerup', fin); window.removeEventListener('pointercancel', fin);
          doigt = null; dernierDoigt = performance.now(); b.classList.remove('vole'); b.style.transform = '';
          if (z.type === 'pointercancel' || !b.isConnected) return;
          if (!bouge) { sons.clic(); choisir(b); return; }
          b.style.pointerEvents = 'none'; const sous = document.elementFromPoint(z.clientX, z.clientY); b.style.pointerEvents = '';
          const c = sous && sous.closest('.case'); if (c) tenter(b, c);
        };
        window.addEventListener('pointermove', mv, { passive: false }); window.addEventListener('pointerup', fin); window.addEventListener('pointercancel', fin);
      });
    });
    $$('.case', tableau).forEach(c => {
      c.addEventListener('click', () => { if (!recent()) surCase(c); });
      c.addEventListener('pointerup', e => { if (e.button || doigt !== null) return; dernierDoigt = performance.now(); surCase(c); });
    });
  }
  JEUX.frise = m => ranger(m, id => { const e = epDe(id); return { nom: e.court, quand: e.quand, repere: e.repere, image: '<span class="vignette">' + SC.scene(id, { mini: 1 }) + '</span>' }; });
  JEUX.inventions = m => ranger(m, id => { const v = H.INVENTIONS[id]; return { nom: v.nom, quand: v.quand, repere: v.repere, image: D.icone(v.ic) }; });

  JEUX.reperes = m => ranger(m, id => { const v = H.REPERES[id]; return { nom: v.nom, quand: v.quand, repere: v.repere, image: D.icone(v.ic) }; });

  /* ---------- Mission réussie ---------- */
  function terminer(m) {
    toutArreter(); cacherAide(); verrou = true;
    const deja = estFait(m), ep = epDe(m.ep); memo.fait[age][m.id] = 1;
    const tampon = epFinie(ep.id) && !memo.tampons[age][ep.id]; let paquet = '';
    if (tampon) {
      memo.tampons[age][ep.id] = 1;
      // Un paquet de cartes par époque terminée, une seule fois par album ; sans paquet.js, on s'en passe.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(petit() ? '4' : '7', 'histoire-' + (age === '3' || age === '9' ? age + '-' : '') + ep.id) || ''; } catch (e) { paquet = ''; }
    }
    noter(); majCarnet();
    const suivante = joueur() ? proposee() : missions().find(z => !estFait(z)), serie = joueur() && !suivante && age !== '9' ? SERIES[SERIES.indexOf(age) + 1] : '', tout = !suivante, f = $('#fin'), d = $('#fin-dedans');
    d.innerHTML = '<div class="carte-fin arrive' + (deja ? '' : ' nouvelle') + (tout && tampon ? ' final' : '') + '"><div class="souvenir">' + D.icone(m.souvenir) + '</div>' +
      '<h3>' + (tout && tampon ? 'Voyage terminé\u00a0!' : tampon ? 'Époque visitée\u00a0!' : 'Mission réussie\u00a0!') + '</h3><p class="note-fin">' + m.note + '</p>' +
      (tampon ? '<div class="tampon-fin"><span class="hublot-mini">' + SC.scene(ep.id, { mini: 1 }) + '</span><span class="tampon"><b>' + ep.court + '</b><i>Visité</i></span></div>' : '') +
      (tout && tampon ? '<p class="note-fin fort">Tu as visité les six époques\u00a0: quel grand voyage dans le temps\u00a0!</p>' : '') +
      (paquet ? '<a class="petit paquet" href="' + paquet + '">Un paquet de cartes t’attend dans ton album</a>' : '') +
      '<div class="actions"><button class="gros" id="fin-suite">' + (serie ? 'D’autres missions' : !suivante ? 'Retour à la machine' : suivante.ep === m.ep ? 'Mission suivante' : 'Époque suivante') + FLECHE + '</button>' +
      (suivante ? '<button class="petit" id="fin-machine">La machine</button>' : '') + (!petit() ? '<button class="petit" id="fin-carnet">Mon carnet</button>' : '') + '</div></div>';
    f.hidden = false; f.className = 'voile ouvert'; couvrir();
    sons.fanfare(); plusTard(() => { if (tampon) sons.tampon(); Fete.lancer(tampon ? 150 : 80); }, 700);
    if (parlant()) plusTard(() => dire('Bravo\u00a0! ' + m.note + (tampon ? ' Tu gagnes le tampon\u00a0: ' + ep.court + '.' : '') + ' Touche le gros bouton pour continuer.'), 900);
    $('#fin-suite').onclick = () => { sons.clic(); if (suivante) { Fete.vider(); if (suivante.ep === m.ep) lancer(suivante); else voyager(epDe(suivante.ep), () => lancer(suivante)); } else { fermerFin(); if (serie) choisirAge(serie); else machine(true); } };
    const fm = $('#fin-machine'); if (fm) fm.onclick = () => { sons.clic(); fermerFin(); machine(true); };
    const fc = $('#fin-carnet'); if (fc) fc.onclick = () => { sons.clic(); ouvrirCarnet(ep.id); };
    plusTard(() => { const b = $('#fin-suite'); if (b) b.focus(); }, 900);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; couvrir(); };

  /* ---------- Le carnet de voyage ---------- */
  function ouvrirCarnet(versEp) {
    const c = $('#carnet'), d = $('#carnet-dedans'), n = missions().filter(estFait).length;
    d.innerHTML = '<div class="cahier"><header><h2>Mon carnet de voyage</h2><p>' + (n ? n + ' mission' + (n > 1 ? 's' : '') + ' sur ' + missions().length : 'Il se remplira à chaque mission réussie.') + '</p><button class="fermer" id="carnet-fermer" aria-label="Fermer le carnet"><svg viewBox="0 0 24 24"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round"/></svg></button></header><div class="pages">' +
      EP.map(e => { const ms = deEp(e.id), faites = ms.filter(estFait);
        return '<section class="page' + (faites.length ? '' : ' vide') + '" id="page-' + e.id + '"><div class="page-tete"><span class="hublot-mini">' + SC.scene(e.id, { mini: 1 }) + '</span><div><h3>' + e.nom + '</h3><small>' + maj(e.quand) + '</small><small>' + e.sous + '</small></div>' + (memo.tampons[age][e.id] ? '<span class="tampon"><b>' + e.court + '</b><i>Visité</i></span>' : '') + '</div>' +
          '<div class="souvenirs">' + ms.map(m => '<span class="' + (estFait(m) ? 'gagne' : '') + '" title="' + m.titre + '">' + (estFait(m) ? D.icone(m.souvenir) : '?') + '</span>').join('') + '</div>' +
          (faites.length ? '<ul class="notes">' + faites.map(m => '<li>' + m.note + '</li>').join('') + '</ul>' : '<p class="a-venir">Pas encore visité.</p>') + '</section>'; }).join('') + '</div></div>';
    c.hidden = false; c.className = 'voile ouvert'; couvrir(); $('#carnet-fermer').onclick = fermerCarnet; $('#carnet-fermer').focus();
    if (versEp) { const p = $('#page-' + versEp); if (p) p.scrollIntoView({ block: 'start' }); }
  }
  const fermerCarnet = () => { $('#carnet').hidden = true; couvrir(); };
  $('#carnet').addEventListener('click', e => { if (e.target.id === 'carnet') fermerCarnet(); });
  document.addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#carnet').hidden) fermerCarnet(); });

  /* ---------- La barre ---------- */
  $('#btn-carnet').onclick = () => { sons.clic(); ouvrirCarnet(enCours && enCours.ep); };
  $('#btn-machine').onclick = () => { sons.clic(); fermerFin(); machine(true); };
  $('#btn-age').onclick = () => { sons.clic(); accueil(); };
  const majSon = () => { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); };
  $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else sons.clic(); };
  document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); else { Fete.reprendre(); Vortex.reprendre(); } });
  document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', taire);

  /* ---------- Départ ---------- */
  document.body.insertAdjacentHTML('afterbegin', SC.defs());
  $('#vedette').innerHTML = D.machine();
  $('#mascotte-consigne').innerHTML = D.mascotte();
  $$('.age').forEach(b => { b.onclick = () => { sons.clic(); choisirAge(choisirPorte(b.dataset.age)); }; });
  majSon(); montrer('accueil');
  // les six hublots du tableau de bord sont préparés pendant que l'enfant regarde l'accueil : le premier toucher répond vite
  (window.requestIdleCallback || (f => setTimeout(f, 300)))(preparerEpoques);
})();
