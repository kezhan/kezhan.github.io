/* Le potager des saisons : plantes et saisons, pour les enfants de 4 et 7 ans.
 * Rien n'est envoyé nulle part : la progression reste dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const P = window.Potager, D = window.Dessins, C = P.C;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const maj = s => s.charAt(0).toUpperCase() + s.slice(1);
  const echappe = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-potager-v1';
  let memo = { muet: false, fait: { 4: {}, 7: {} } };
  try {
    // On ne garde d'une sauvegarde que ce qui a un sens : les missions connues, avec 1, 2 ou 3 graines d'or.
    const lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      memo.muet = lu.muet === true;
      ['4', '7'].forEach(a => { const f = lu.fait && lu.fait[a]; if (f && typeof f === 'object') P.MISSIONS[a].forEach(m => { const v = Object.prototype.hasOwnProperty.call(f, m.id) ? f[m.id] : 0; if (v === 1 || v === 2 || v === 3) memo.fait[a][m.id] = v; }); });
    }
  } catch (e) { /* mode privé ou sauvegarde illisible : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '';
  const missions = () => P.MISSIONS[age] || [];
  const etoiles = m => memo.fait[age][m.id] || 0;
  const ouverte = i => i === 0 || etoiles(missions()[i - 1]) > 0;

  /* ---------- Le jardin du fond : clôture, sillons, touffes d'herbe ---------- */
  function planter() {
    let g = 20261223; const r = () => (g = (g * 16807) % 2147483647) / 2147483647;
    let s = '<path class="lisse" d="M0 508H1200M0 536H1200"/>';
    for (let x = 8; x < 1200; x += 38) s += '<path class="piquet" d="M' + x + ' 560V' + (494 + Math.round(r() * 6)) + 'l9-10 9 10V560Z"/>';
    $('#cloture').innerHTML = s;
    s = '';
    for (let k = 0; k < 5; k++) { const y = 610 + k * 44; s += '<path class="sillon' + (k % 2 ? ' fonce' : '') + '" d="M-20 ' + y + 'Q600 ' + (y - 26 - k * 3) + ' 1220 ' + y + 'V' + (y + 50) + 'H-20Z"/>'; }
    $('#sillons').innerHTML = s;
    s = '';
    for (let x = 10; x < 1200; x += 60 + r() * 60) {
      const y = 566 + r() * 22;
      s += '<path class="touffe" d="M' + x + ' ' + y + 'q-3-20-11-27 11 6 13 27ZM' + (x + 4) + ' ' + y + 'q2-26 11-35-4 17-5 35ZM' + (x + 9) + ' ' + y + 'q7-17 16-20-9 9-11 20Z"/>';
      if (r() < .5) s += '<g class="fleurette c' + (1 + Math.floor(r() * 3)) + '"><path d="M' + (x + 26) + ' ' + (y + 2) + 'v-18"/><circle cx="' + (x + 26) + '" cy="' + (y - 18) + '" r="6"/><circle class="coeur" cx="' + (x + 26) + '" cy="' + (y - 18) + '" r="2.400"/></g>';
    }
    $('#touffes').innerHTML = s;
  }
  const mettreSaison = s => { document.body.dataset.saison = s; };

  /* ---------- La fête de fin de mission : une pluie de pétales et de feuilles ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, H = 0;
    const TEINTES = ['#ff9ec4', '#ffd447', '#8fd07a', '#fff', '#f58a2c', '#e5392f'];
    function image() {
      marche = 0; x.clearRect(0, 0, L, H); if (!bouts.length) return;
      bouts = bouts.filter(b => b.vie > 0 && b.y < H + 30);
      for (const b of bouts) {
        b.vy += .16; b.vx *= .99; b.x += b.vx; b.y += b.vy; b.a += b.va; b.vie--;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f) { x.moveTo(-b.r, 0); x.quadraticCurveTo(0, -b.r, b.r, 0); x.quadraticCurveTo(0, b.r * .8, -b.r, 0); } else x.arc(0, 0, b.r * .5, 0, 6.28);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; x.clearRect(0, 0, L, H); }, lancer(n) {
      if (calme.matches) return;
      const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0);
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: H * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 6 + Math.random() * 9, c: TEINTES[i % TEINTES.length], f: i % 4 !== 0, vie: 150 + Math.random() * 60 }); }
      if (!marche) marche = requestAnimationFrame(image);
    } };
  })();

  /* ---------- Les sons (Web Audio) et la voix ---------- */
  let ctx = null;
  const audio = () => { if (memo.muet) return null; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; } return ctx; };
  function note(f, quand, duree, forme, vol, f2) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), o = a.createOscillator(), g = a.createGain();
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || .16, t + .012); g.gain.exponentialRampToValueAtTime(.0008, t + duree);
    o.connect(g).connect(a.destination); o.start(t); o.stop(t + duree + .03);
  }
  function souffle(quand, duree, freq, vol) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), n = Math.floor(a.sampleRate * duree), buf = a.createBuffer(1, n, a.sampleRate), d = buf.getChannelData(0);
    for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    const s = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(); s.buffer = buf; fl.type = 'bandpass'; fl.frequency.value = freq; fl.Q.value = .8; g.gain.value = vol || .2;
    s.connect(fl).connect(g).connect(a.destination); s.start(t);
  }
  const sons = {
    clic() { note(520, 0, .09, 'triangle', .12, 700); },
    plop() { note(420, 0, .13, 'sine', .18, 190); },
    eau() { souffle(0, .5, 3200, .16); for (let i = 0; i < 5; i++) note(1400 + Math.random() * 900, .05 + i * .09, .06, 'sine', .05, 700); },
    pousse() { note(330, 0, .5, 'sine', .12, 880); note(660, .28, .3, 'triangle', .07, 1320); },
    soleil() { [659, 784, 988].forEach((f, i) => note(f, i * .1, .5, 'sine', .09)); },
    oups() { note(392, 0, .16, 'sine', .11); note(330, .15, .26, 'sine', .11); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .13)); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    bzz() { for (let i = 0; i < 6; i++) note(190 + (i % 2) * 22, i * .13, .13, 'sawtooth', .035); },
    jour() { note(880, 0, .05, 'square', .03); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); }
  };
  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  /* debut() : la voix a commencé ; fin(dit) : appelé une seule fois, quand la phrase est finie (vrai) ou n'a pas pu être dite (faux). */
  let phrase = null;
  function dire(texte, debut, fin) {
    let clos = false; const clore = dit => { if (!clos) { clos = true; if (fin) fin(dit); } };
    if (memo.muet || !texte || !('speechSynthesis' in window) || typeof window.SpeechSynthesisUtterance !== 'function') return clore(false);
    try {
      speechSynthesis.cancel();
      const u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === '4' ? .88 : .95; u.pitch = 1.1;
      u.onstart = () => { if (debut) debut(); }; u.onend = () => clore(true); u.onerror = () => clore(false);
      phrase = u;   // gardée en vie : sinon certains navigateurs perdent « onend » en route
      speechSynthesis.speak(u);
    } catch (e) { clore(false); }
  }
  /* Le temps qu'il faut, à peu près, pour dire une phrase : le filet de sécurité si la voix ne dit jamais qu'elle a fini. */
  const duree = t => Math.min(12000, 1500 + t.length * 75);

  /* ---------- Minuteries : tout s'arrête quand on quitte une mission ---------- */
  let tour = 0, jeton = 0; const minuteries = new Set();
  function apres(ms, fn, fixe) {
    const t = tour, id = setTimeout(() => { minuteries.delete(id); if (t === tour) fn(); }, calme.matches && !fixe ? Math.min(ms, 200) : ms);
    minuteries.add(id); return id;
  }
  const toutArreter = () => { tour++; jeton++; minuteries.forEach(clearTimeout); minuteries.clear(); taire(); };

  /* ---------- Écrans ---------- */
  /* Quand un écran ou la fenêtre de fin vient d'apparaître, les touchers encore en route (double toucher, doigt qui traîne)
   * ne doivent pas choisir à la place de l'enfant : on les ignore un court instant. */
  let garde = 0, gel = 0;
  const maintenant = () => performance.now();
  document.addEventListener('click', e => { if (maintenant() < garde) { e.stopPropagation(); e.preventDefault(); } }, true);
  function montrer(ecran) {
    garde = maintenant() + 450; document.body.classList.remove('fin-ouverte');
    document.body.dataset.ecran = ecran;
    $$('.ecran').forEach(e => { e.hidden = e.id !== ecran; });
    $('#lien-jeux').hidden = ecran === 'jeu'; $('#btn-potager').hidden = ecran !== 'jeu'; $('#btn-age').hidden = ecran !== 'potager';
    $('#fin').hidden = true; Fete.vider();
    if (ecran !== 'jeu') { $('#barre-centre').innerHTML = ''; mettreSaison('ete'); }
  }
  const majSon = () => { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); };

  function accueil() {
    toutArreter(); montrer('accueil');
    const v = $('#vedette'); v.innerHTML = '<div class="bac-vedette">' + D.plante('tomate', calme.matches ? 5 : 1) + D.plante('tournesol', calme.matches ? 5 : 1) + D.plante('carotte', calme.matches ? 5 : 1) + '</div>';
    if (calme.matches) return;
    let st = 1; const pousse = () => { st = st >= 5 ? 5 : st + 1; $$('.plante', v).forEach((p, i) => apres(i * 260, () => { p.dataset.stade = st; })); if (st < 5) apres(1500, pousse); };
    apres(250, pousse);
  }

  /* ---------- Le potager : une parcelle par mission, la plante y pousse quand la mission est réussie ---------- */
  function potager(vientDe) {
    toutArreter(); montrer('potager');
    $('#txt-age').textContent = age + ' ans';
    const ms = missions(), faites = ms.filter(m => etoiles(m)).length;
    $('#titre-potager').textContent = faites === ms.length ? 'Ton potager est magnifique\u00a0!' : faites ? 'Ton potager grandit\u00a0: choisis une mission' : 'Ton potager\u00a0: choisis une mission';
    $('#parcelles').innerHTML = ms.map((m, i) => {
      const e = etoiles(m), ok = ouverte(i), neuf = m.id === vientDe;
      return '<button class="parcelle' + (e ? ' faite' : '') + (ok ? '' : ' fermee') + (ok && !e ? ' suivante' : '') + '" data-i="' + i + '"' + (ok ? '' : ' aria-disabled="true"') + ' aria-label="Mission ' + (i + 1) + '\u00a0: ' + echappe(m.titre) + (e ? ', réussie' : ok ? '' : ', pas encore ouverte') + '">' +
        '<span class="carre">' + D.plante(m.plante, e ? (neuf ? 1 : 5) : ok ? 0 : 0) + (ok ? '' : '<span class="cadenas"><svg viewBox="0 0 24 24"><path d="M7 11V8a5 5 0 0 1 10 0v3" fill="none" stroke="currentColor" stroke-width="2.600" stroke-linecap="round"/><rect x="5" y="11" width="14" height="10" rx="3" fill="currentColor"/></svg></span>') + '</span>' +
        '<span class="pancarte"><i>' + (i + 1) + '</i><b>' + echappe(m.titre) + '</b><span class="graines-or" aria-hidden="true">' + [1, 2, 3].map(k => '<u class="' + (k <= e ? 'or' : '') + '"></u>').join('') + '</span></span></button>';
    }).join('');
    if (vientDe) { const p = $('.parcelle[data-i="' + ms.findIndex(m => m.id === vientDe) + '"] .plante'); if (p) [2, 3, 4, 5].forEach((s, k) => apres(500 + k * 650, () => { p.dataset.stade = s; if (s === 5) sons.pousse(); })); }
    // Dit tout de suite, dans le geste de l'enfant : certains navigateurs refusent une première phrase lancée plus tard.
    if (age === '4') dire(faites === ms.length ? 'Ton potager est magnifique\u00a0!' : 'Touche une parcelle pour jouer.');
  }
  $('#parcelles').addEventListener('click', e => {
    const b = e.target.closest('.parcelle'); if (!b) return;
    const i = +b.dataset.i;
    if (!ouverte(i)) { sons.oups(); const t = 'Cette parcelle s’ouvrira quand tu auras réussi la mission ' + i + '.'; b.classList.remove('secoue'); void b.offsetWidth; b.classList.add('secoue'); $('#titre-potager').textContent = t; if (age === '4') dire(t); return; }
    sons.clic(); lancer(i);
  });

  /* ---------- Une mission : une suite d'étapes ---------- */
  let scene = $('#scene'); const boite = $('#consigne'), txt = $('#consigne-txt'), btnSuivant = $('#suivant');
  let cours = null, consigneIci = '', suiteIci = null;
  function lancer(i) {
    toutArreter(); cours = { i: i, m: missions()[i], e: 0, erreurs: 0 };
    montrer('jeu'); etape();
  }
  function etape() {
    const et = cours.m.etapes[cours.e], n = cours.m.etapes.length;
    $('#barre-centre').innerHTML = '<span class="titre-mission">' + echappe(cours.m.titre) + '</span>' + (n > 1 ? '<span class="pas">' + cours.m.etapes.map((_, k) => '<i class="' + (k < cours.e ? 'fait' : k === cours.e ? 'ici' : '') + '"></i>').join('') + '</span>' : '');
    // Une scène neuve à chaque étape : les écouteurs de l'étape précédente partent avec l'ancienne.
    const neuve = document.createElement('div'); neuve.id = 'scene'; neuve.className = 'scene s-' + et.type; scene.replaceWith(neuve); scene = neuve;
    cours.pret = true;
    MECA[et.type](et, scene);
  }
  function suite() {
    if (!cours || !cours.pret) return; cours.pret = false;
    cours.e++;
    if (cours.e < cours.m.etapes.length) { sons.bon(); etape(); } else finMission();
  }
  /* La bande du rouge-gorge : la consigne, l'aide après une erreur (elle explique, sans punir), ou un « le sais-tu ». */
  function bande(mode, t, fn) {
    const j = ++jeton; boite.dataset.mode = mode; txt.textContent = t; suiteIci = null; btnSuivant.hidden = true;
    boite.classList.remove('saute'); void boite.offsetWidth; boite.classList.add('saute');
    if (!fn) { if (age === '4') dire(t); return; }
    /* Un « le sais-tu » : à 7 ans on le lit, puis on touche « Continuer ». À 4 ans la voix le dit et la suite arrive quand
     * elle a fini ; sans voix (son coupé, pas de synthèse, voix en panne) le bouton « Continuer » apparaît : la phrase
     * reste alors à l'écran le temps qu'un grand la lise. */
    let fait = false, parti = false;
    const va = () => { if (fait || j !== jeton) return; fait = true; suiteIci = null; btnSuivant.hidden = true; fn(); };
    const bouton = () => { if (fait || j !== jeton) return; suiteIci = va; btnSuivant.hidden = false; };
    if (age !== '4') return bouton();
    dire(t, () => { parti = true; }, dit => { if (dit) apres(550, va, true); else bouton(); });
    apres(2500, () => { if (!parti) bouton(); }, true);
    apres(duree(t) + 4000, bouton, true);
  }
  function consigne(t) { consigneIci = t; bande('consigne', t); }
  /* Après une erreur, l'aide explique. Les touchers sont ignorés un court instant : marteler l'écran ne fait pas gagner,
   * et l'aide a le temps d'être vue. Elle reste affichée jusqu'au geste suivant. */
  function aide(t) {
    if (cours) cours.erreurs++;
    sons.oups(); gel = maintenant() + 700; bande('aide', t);
  }
  const souffler = ms => { gel = Math.max(gel, maintenant() + (ms || 300)); };   // après un bon geste : le double toucher ne compte pas
  const info = (t, fn) => bande('info', t, fn);
  function retour() { if (boite.dataset.mode === 'aide') { jeton++; boite.dataset.mode = 'consigne'; txt.textContent = consigneIci; } }
  btnSuivant.addEventListener('click', () => { const f = suiteIci; suiteIci = null; btnSuivant.hidden = true; sons.clic(); if (f) f(); });
  $('#redire').addEventListener('click', () => { const m = memo.muet; memo.muet = false; dire(txt.textContent); memo.muet = m; });
  $('#jeu').addEventListener('pointerdown', e => { if (maintenant() >= gel && e.target.closest('#scene')) retour(); }, true);
  $('#jeu').addEventListener('click', e => { if (maintenant() < gel && e.target.closest('#scene')) { e.stopPropagation(); e.preventDefault(); } }, true);

  const nomDe = it => it.nom || maj(C[it.id].le);
  const question = (q, it) => q.replace('{le}', it.nom ? it.nom.charAt(0).toLowerCase() + it.nom.slice(1) : C[it.id].le).replace('{Le}', nomDe(it));
  const secoue = el => { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); };

  const MECA = {};

  /* --- Semer, arroser, donner du soleil, récolter --- */
  MECA.soin = (et, sc) => {
    const n = et.n || 3, noms = P.PLANTES[et.plante];
    sc.innerHTML = '<div class="jardin"><button class="astre-j" id="astre" aria-label="Le soleil, caché par un nuage">' + D.i('soleil') + '<span class="nuage-j">' + D.i('nuage') + '</span></button>' +
      '<span class="rayons"></span><div class="rang n' + n + '">' + Array.from({ length: n }, (_, i) => '<button class="plot" data-i="' + i + '" aria-label="Emplacement ' + (i + 1) + '"><span class="bulle-b"></span><span class="arro">' + D.i('arrosoir') + '<i></i><i></i><i></i></span>' + D.plante(et.plante, et.depart || 0) + '</button>').join('') + '</div>' +
      '<div class="panier-j" id="panier">' + D.i('panier') + '<b>0</b></div></div>' +
      (et.besoins ? '<div class="outils"><button class="outil" data-o="eau" aria-label="L’arrosoir">' + D.i('arrosoir') + '</button><button class="outil" data-o="soleil" aria-label="Le soleil">' + D.i('soleil') + '</button></div>' : '');
    const jardin = $('.jardin', sc), plots = $$('.plot', sc), astre = $('#astre', sc), st = plots.map(() => et.depart || 0);
    const peindre = i => { $('.plante', plots[i]).dataset.stade = st[i]; };
    const phases = (et.phases || []).slice(), besoins = et.hasard ? melange(et.besoins) : (et.besoins || []).slice(), faits = new Set();
    let ph = '', veut = '', bloque = false, recolte = 0;
    function phase() {
      faits.clear(); ph = phases.shift() || '';
      if (!ph) { if (besoins.length || (et.besoins && !recolte && st[0] < 5)) return besoin(); bloque = true; return info(et.fin, suite); }
      sc.dataset.phase = ph; astre.classList.toggle('degage', ph === 'recolter');
      consigne(ph === 'semer' ? 'Touche chaque trou pour y semer une graine.'
        : ph === 'arroser' ? (st[0] > 1 ? 'Les plantes ont encore soif. Touche-les pour les arroser.' : 'Les graines ont soif\u00a0! Touche-les pour les arroser.')
        : ph === 'soleil' ? 'Il manque le soleil\u00a0! Touche le nuage pour le chasser.'
        : noms.les + ' sont ' + noms.prets + '\u00a0! Touche-les pour les récolter.');
    }
    function besoin() {
      veut = besoins.shift() || '';
      if (!veut) { phases.push('recolter'); return phase(); }
      ph = 'besoin'; sc.dataset.phase = ph; astre.classList.remove('degage');
      plots.forEach(p => { $('.bulle-b', p).innerHTML = D.i(veut === 'eau' ? 'goutte' : 'soleil'); p.classList.add('demande'); });
      consigne(veut === 'eau' ? 'Regarde les bulles\u00a0: les plantes ont soif. Que faut-il leur donner\u00a0?' : 'Regarde les bulles\u00a0: les plantes veulent de la lumière. Que faut-il leur donner\u00a0?');
    }
    function arroser(p) { p.classList.add('arrose'); apres(1100, () => p.classList.remove('arrose')); }
    function toutPousse() { st.forEach((_, i) => { st[i]++; peindre(i); }); apres(500, sons.pousse); }
    sc.addEventListener('click', e => {
      const p = e.target.closest('.plot'), o = e.target.closest('.outil'), a = e.target.closest('.astre-j');
      if (bloque || !(p || o || a)) return;
      if (a) {
        if (ph !== 'soleil') return aide(ph === 'besoin' ? 'Choisis en bas\u00a0: l’arrosoir ou le soleil.' : ph === 'recolter' ? 'Le soleil brille déjà. Touche les plantes pour les récolter.' : 'Pas tout de suite\u00a0: touche d’abord les trous, en bas.');
        bloque = true; astre.classList.add('degage'); jardin.classList.add('ensoleille'); sons.soleil(); toutPousse();
        return void apres(2000, () => { jardin.classList.remove('ensoleille'); bloque = false; phase(); });
      }
      if (o) {
        if (ph !== 'besoin') return;
        if (o.dataset.o !== veut) { secoue(o); return aide(veut === 'eau' ? 'Regarde la bulle\u00a0: c’est une goutte d’eau. La plante a soif\u00a0! Touche l’arrosoir.' : 'Regarde la bulle\u00a0: c’est un soleil. La plante veut de la lumière\u00a0! Touche le soleil.'); }
        bloque = true; plots.forEach(q => q.classList.remove('demande'));
        if (veut === 'eau') { plots.forEach(arroser); sons.eau(); } else { astre.classList.add('degage'); jardin.classList.add('ensoleille'); sons.soleil(); }
        toutPousse();
        return void apres(2100, () => { jardin.classList.remove('ensoleille'); bloque = false; besoin(); });
      }
      const i = +p.dataset.i;
      if (ph === 'soleil') return aide('Les plantes attendent le soleil. Touche le nuage, tout en haut.');
      if (ph === 'besoin') return aide('Choisis en bas\u00a0: l’arrosoir ou le soleil.');
      if (faits.has(i)) return;
      if (ph === 'semer') { st[i] = 1; sons.plop(); p.classList.add('seme'); }
      else if (ph === 'arroser') { st[i]++; arroser(p); sons.eau(); apres(600, sons.pousse); }
      else if (ph === 'recolter') { recolte++; p.classList.add('cueilli'); sons.plop(); $('#panier b', sc).textContent = recolte; secoue($('#panier', sc)); if (et.compter && age === '4') dire(String(recolte)); }
      faits.add(i); peindre(i);
      if (faits.size === n) { bloque = true; apres(ph === 'recolter' ? 900 : 1500, () => { bloque = false; phase(); }); }
    });
    phase();
  };

  /* --- Reconnaître : toucher le bon parmi trois --- */
  MECA.trouve = (et, sc) => {
    // Les tours viennent dans le désordre ; à chaque tour, deux intrus tirés au hasard, et la bonne image n'importe où.
    const tours = melange(et.tours); let k = 0;
    function tourSuivant() {
      const t = tours[k];
      sc.innerHTML = '<div class="cartes">' + melange([t.cible].concat(melange(t.intrus).slice(0, 2))).map(id => '<button class="carte" data-id="' + id + '" aria-label="' + echappe(maj(C[id].le)) + '">' + D.i(id) + '</button>').join('') + '</div><div class="points">' + tours.map((_, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div>';
      consigne('Touche ' + C[t.cible].le + '.');
    }
    sc.addEventListener('click', e => {
      const b = e.target.closest('.carte'); if (!b || b.disabled) return;
      const t = tours[k];
      if (b.dataset.id !== t.cible) { secoue(b); b.classList.add('pas'); return aide('Ça, c’est ' + C[b.dataset.id].le + '. Cherche ' + C[t.cible].le + '\u00a0: ' + t.indice); }
      $$('.carte', sc).forEach(c => { c.disabled = true; }); b.classList.add('bonne'); sons.bon();
      info(t.bravo, () => { k++; if (k < tours.length) tourSuivant(); else suite(); });
    });
    tourSuivant();
  };

  /* --- Trier : un objet à la fois, à ranger dans le bon panier --- */
  MECA.tri = (et, sc) => {
    let items = et.melange === false ? et.items.slice() : melange(et.items), k = 0, bloque = false;
    if (et.dernier) items = items.filter(it => it.id !== et.dernier).concat(items.filter(it => it.id === et.dernier));
    sc.innerHTML = '<div class="tri"><div class="a-trier"><div class="objet" id="objet"></div><p class="nom-objet" id="nom-objet"></p><p class="fait-tri" id="fait-tri"></p></div>' +
      '<div class="bacs n' + et.bacs.length + '">' + et.bacs.map(b => '<button class="bac" data-b="' + b.id + '"><span class="bac-img">' + D.i(b.dessin) + '</span><b>' + b.nom + '</b><span class="contenu"></span></button>').join('') + '</div>' +
      '<div class="points">' + items.map(() => '<i></i>').join('') + '</div></div>';
    const pts = $$('.points i', sc);
    function poser() {
      const it = items[k]; pts.forEach((p, j) => { p.className = j < k ? 'fait' : j === k ? 'ici' : ''; });
      const o = $('#objet', sc); o.innerHTML = D.i(it.dessin || it.id); o.classList.remove('arrive'); void o.offsetWidth; o.classList.add('arrive');
      $('#nom-objet', sc).textContent = nomDe(it);
      consigne(question(et.q, it));
    }
    sc.addEventListener('click', e => {
      const b = e.target.closest('.bac'); if (!b || bloque) return;
      const it = items[k]; if (!it) return;
      if ([].concat(it.bac).indexOf(b.dataset.b) < 0) { secoue(b); return aide(it.aide || it.fait); }
      souffler(); sons.pose(); $('.contenu', b).insertAdjacentHTML('beforeend', '<span>' + D.i(it.dessin || it.id) + '</span>'); b.classList.remove('gagne'); void b.offsetWidth; b.classList.add('gagne');
      if (et.saisons) mettreSaison(b.dataset.b);
      k++; pts[k - 1].className = 'fait';
      const fini = k >= items.length, apresFait = () => { bloque = false; if (!fini) return poser(); if (et.fin) info(et.fin, suite); else suite(); };
      if (age === '4') { bloque = true; $('#objet', sc).innerHTML = ''; $('#nom-objet', sc).textContent = ''; return info(it.fait, apresFait); }
      $('#fait-tri', sc).textContent = it.fait;
      if (fini) { $('#objet', sc).innerHTML = ''; $('#nom-objet', sc).textContent = ''; bloque = true; return info(et.fin || it.fait, suite); }
      poser();
    });
    poser();
  };

  /* --- Remettre dans l'ordre : toucher l'étape qui vient ensuite --- */
  MECA.ordre = (et, sc) => {
    const n = et.cartes.length; let k = 0, ordre = melange(et.cartes.map((_, i) => i));
    if (ordre.every((v, i) => v === i)) ordre.reverse();
    const img = c => typeof c.dessin === 'string' ? D.i(c.dessin) : D.plante(c.dessin.plante, c.dessin.stade, 'fige');
    sc.innerHTML = '<div class="ordre' + (et.boucle ? ' boucle' : '') + ' n' + n + '"><div class="cases">' + et.cartes.map((_, i) => '<div class="case" data-i="' + i + '"><i>' + (i + 1) + '</i></div>').join('') + '</div>' +
      '<div class="pioche">' + ordre.map(i => '<button class="etape-c" data-i="' + i + '">' + img(et.cartes[i]) + '<b>' + et.cartes[i].nom + '</b></button>').join('') + '</div></div>';
    sc.addEventListener('click', e => {
      const b = e.target.closest('.etape-c'); if (!b || b.disabled) return;
      const i = +b.dataset.i;
      if (i !== k) { secoue(b); return aide(et.cartes[i].tot); }
      souffler(); b.disabled = true; b.classList.add('posee'); const c = $('.case[data-i="' + k + '"]', sc); c.classList.add('pleine'); c.appendChild(b); sons.pose(); k++;
      if (k === n) { sons.bon(); $('.ordre', sc).classList.add('complet'); return info(et.fin, suite); }
      consigne(et.ensuite);
    });
    consigne(et.q);
  };

  /* --- L'abeille : de fleur en fleur (et, à 7 ans, de la fleur mâle à la fleur femelle) --- */
  MECA.abeille = (et, sc) => {
    // À 7 ans, les fleurs mâles et femelles ne sont pas toujours aux mêmes places.
    const sexes = et.hasard ? melange(et.fleurs.map(f => f.g)) : null, fl = sexes ? et.fleurs.map((f, i) => ({ x: f.x, y: f.y, g: sexes[i] })) : et.fleurs, genre = fl.some(f => f.g);
    sc.innerHTML = '<div class="tableau t-' + et.decor + '">' + D.decor(et.decor, fl) + fl.map((f, i) => '<button class="fleur-b' + (f.g ? ' ' + f.g : '') + '" data-i="' + i + '" style="left:' + f.x + '%;top:' + f.y + '%" aria-label="Une fleur">' + (et.decor === 'fraisier' ? D.fleurFraise() : D.fleurCourgette(f.g)) + '</button>').join('') +
      '<div class="abeille" id="abeille" style="transform:translate(6%,8%)"><div class="insecte">' + D.abeille() + '</div></div></div>';
    const bee = $('#abeille', sc), vues = new Set(); let vol = false, pollen = false, xIci = 6;
    function voler(f, cb) {
      vol = true; bee.classList.toggle('droite', f.x > xIci); xIci = f.x; bee.style.transform = 'translate(' + f.x + '%,' + (f.y - (genre ? 2 : 6)) + '%)'; sons.bzz();
      apres(1050, () => { vol = false; cb(); });
    }
    sc.addEventListener('click', e => {
      const b = e.target.closest('.fleur-b'); if (!b || vol) return;
      const i = +b.dataset.i, f = fl[i];
      if (!genre) {
        if (vues.has(i)) return;
        return voler(f, () => {
          vues.add(i); b.classList.add('visitee'); bee.classList.add('charge'); sons.pose();
          if (vues.size < fl.length) return;
          vol = true; apres(500, () => { $$('.fleur-b', sc).forEach((q, j) => apres(j * 180, () => q.classList.add('fruit'))); sons.pousse(); info(et.fin, suite); });
        });
      }
      if (f.g === 'f' && !pollen) { secoue(b); return aide(et.aideF); }
      if (vues.has(i)) return;
      voler(f, () => {
        if (f.g === 'm') { if (!pollen) { pollen = true; bee.classList.add('charge'); sons.pose(); consigne(et.apresM); } return; }
        vues.add(i); b.classList.add('fait'); sons.pousse();
        if (vues.size === fl.filter(q => q.g === 'f').length) { vol = true; info(et.fin, suite); }
      });
    });
    consigne(et.q);
  };

  /* --- Cueillir les tomates mûres, laisser les vertes au soleil --- */
  MECA.recolte = (et, sc) => {
    // Les tomates encore vertes ne sont pas les mêmes d'une partie à l'autre.
    const vertes0 = new Set(melange(et.fruits.map((_, i) => i)).slice(0, et.vertes));
    sc.innerHTML = '<div class="tableau t-tomates">' + D.decor('tomates') + et.fruits.map((f, i) => '<button class="tomate-b' + (vertes0.has(i) ? ' verte' : '') + '" data-i="' + i + '" style="left:' + f.x + '%;top:' + f.y + '%" aria-label="' + (vertes0.has(i) ? 'Une tomate verte' : 'Une tomate rouge') + '">' + D.tomateB() + '</button>').join('') +
      '<div class="panier-j" id="panier">' + D.i('panier') + '<b>0</b></div></div>';
    let pris = 0, reste = et.fruits.length - et.vertes, mures = false, murit = false;
    sc.addEventListener('click', e => {
      const b = e.target.closest('.tomate-b'); if (!b || murit || b.classList.contains('cueillie')) return;
      if (b.classList.contains('verte')) { secoue(b); return aide('Cette tomate est encore verte\u00a0: elle n’est pas mûre. Laisse-la encore sur la plante, et cueille une tomate rouge.'); }
      // La tomate file vers le panier (un déplacement par « transform », sans recalcul de la page).
      const a = b.getBoundingClientRect(), c = $('#panier', sc).getBoundingClientRect();
      b.style.transform = 'translate(calc(-50% + ' + Math.round(c.left + c.width / 2 - a.left - a.width / 2) + 'px), calc(-50% + ' + Math.round(c.top + c.height / 2 - a.top - a.height / 2) + 'px)) scale(.3)';
      b.classList.add('cueillie'); pris++; reste--; sons.plop(); $('#panier b', sc).textContent = pris; secoue($('#panier', sc));
      if (reste) return;
      if (mures) return void info(et.fin, suite);
      mures = true; murit = true; consigne('Regarde\u00a0: bien au chaud, les tomates vertes mûrissent à leur tour…'); sons.soleil();
      const vertes = $$('.tomate-b.verte', sc); vertes.forEach(v => v.classList.add('murit'));
      apres(2400, () => { vertes.forEach(v => { v.classList.remove('verte', 'murit'); v.setAttribute('aria-label', 'Une tomate rouge'); }); reste = vertes.length; murit = false; consigne('Elles sont rouges maintenant\u00a0! Cueille-les aussi.'); });
    });
    consigne(et.q);
  };

  /* --- Les expériences : on change une seule chose, on prévoit, on observe --- */
  MECA.experience = (et, sc) => {
    const tests = et.hasard ? melange(et.tests) : et.tests; let k = 0;
    const sujet = (cond, nom, detail) => '<figure class="sujet" data-cond="' + cond + '" data-etat="debut"><div class="cadre">' + (et.sujet === 'graine' ? D.bocal() : D.pot()) + '<span class="badge">' + D.i(cond === 'noir' ? 'lune' : cond === 'froid' ? 'flocon' : 'soleil') + '</span></div><figcaption><b>' + nom + '</b><span>' + detail + '</span></figcaption></figure>';
    function test() {
      const t = tests[k];
      sc.innerHTML = '<div class="labo"><div class="paillasse">' + sujet('temoin', et.temoinNom, et.temoinDetail) + '<div class="jours"><span class="astre-l">' + D.i('soleil') + '</span><b id="jour">Jour 1</b><span class="points">' + tests.map((_, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</span></div>' + sujet(t.cond, t.nom, t.detail) + '</div>' +
        '<div class="reponses">' + melange(t.choix.map((c, i) => i)).map(i => '<button class="rep" data-i="' + i + '">' + t.choix[i] + '</button>').join('') + '</div></div>';
      consigne('Expérience ' + (k + 1) + ' sur ' + tests.length + '\u00a0: ' + t.nom.toLowerCase() + '. ' + t.q);
    }
    sc.addEventListener('click', e => {
      const b = e.target.closest('.rep'); if (!b || b.disabled) return;
      const t = tests[k], choisi = +b.dataset.i, sujets = $$('.sujet', sc), N = 8;
      $$('.rep', sc).forEach(r => { r.disabled = true; }); b.classList.add('choisie'); sons.clic();
      consigne('Laissons passer les jours, et observons…');
      $('.labo', sc).classList.add('tourne'); sujets[0].dataset.etat = et.temoin; sujets[1].dataset.etat = t.etat;
      for (let j = 2; j <= N; j++) apres((j - 1) * 380, () => { $('#jour', sc).textContent = 'Jour ' + j; sons.jour(); });
      apres(N * 380 + 300, () => {
        $('.labo', sc).classList.remove('tourne');
        $$('.rep', sc).forEach(r => { if (+r.dataset.i === t.bon) r.classList.add('bonne'); else if (r === b) r.classList.add('pas'); });
        if (choisi === t.bon) sons.bon(); else sons.oups();
        info((choisi === t.bon ? 'Bien prévu\u00a0! ' : 'Surprise\u00a0! ') + t.expl, () => { k++; if (k < tests.length) test(); else suite(); });
      });
    });
    test();
  };

  /* --- La conclusion : cocher tout ce qui est vrai --- */
  MECA.coche = (et, sc) => {
    sc.innerHTML = '<div class="coche"><div class="options n' + et.options.length + '">' + melange(et.options).map(o => '<button class="option" data-id="' + o.id + '" aria-pressed="false">' + D.i(o.dessin) + '<b>' + o.nom + '</b></button>').join('') + '</div><button class="bouton" id="valider">Valider</button></div>';
    let fini = false;
    sc.addEventListener('click', e => {
      if (fini) return;
      const o = e.target.closest('.option');
      if (o) { souffler(280); o.setAttribute('aria-pressed', o.getAttribute('aria-pressed') === 'true' ? 'false' : 'true'); sons.clic(); return; }
      if (!e.target.closest('#valider')) return;
      const pris = new Set($$('.option[aria-pressed="true"]', sc).map(b => b.dataset.id));
      const faux = et.options.find(q => !q.bon && pris.has(q.id)), manque = et.options.find(q => q.bon && !pris.has(q.id));
      if (faux) { const b = $('.option[data-id="' + faux.id + '"]', sc); b.setAttribute('aria-pressed', 'false'); secoue(b); return aide(faux.aide); }
      if (manque) return aide(manque.aide);
      fini = true; $$('.option[aria-pressed="true"]', sc).forEach(b => b.classList.add('bonne')); $('#valider', sc).hidden = true; sons.bon(); info(et.fin, suite);
    });
    consigne(et.q);
  };

  /* --- Les questions --- */
  MECA.qcm = (et, sc) => {
    // « tire » : autant de questions prises au hasard dans la liste ; les réponses sont mélangées à chaque fois.
    const questions = et.tire ? melange(et.questions).slice(0, et.tire) : et.questions; let k = 0;
    function poser() {
      const Q = questions[k], ordre = melange(Q.choix.map((_, i) => i));
      sc.innerHTML = '<div class="qcm">' + (Q.dessin ? '<div class="qcm-img">' + D.i(Q.dessin) + '</div>' : '<div class="qcm-img">' + D.i('oiseau') + '</div>') + '<div class="reponses col">' + ordre.map(i => '<button class="rep" data-i="' + i + '">' + Q.choix[i].t + '</button>').join('') + '</div></div>';
      consigne(Q.q);
    }
    sc.addEventListener('click', e => {
      const b = e.target.closest('.rep'); if (!b || b.disabled) return;
      const Q = questions[k], c = Q.choix[+b.dataset.i];
      if (!c.bon) { b.disabled = true; b.classList.add('pas'); secoue(b); return aide(c.aide); }
      $$('.rep', sc).forEach(r => { r.disabled = true; }); b.classList.add('bonne'); sons.bon();
      info(Q.expl, () => { k++; if (k < questions.length) poser(); else suite(); });
    });
    poser();
  };

  /* --- Les parties de la plante : toucher la partie demandée sur la planche --- */
  MECA.parties = (et, sc) => {
    sc.innerHTML = '<div class="planche">' + D.planche() + '</div>';
    const parties = et.hasard ? melange(et.parties) : et.parties; let k = 0, attend = false;
    const demander = () => consigne('Touche ' + parties[k].le + ' sur le plant de tomate.');
    function toucher(z) {
      if (attend || z.classList.contains('trouvee')) return;
      const p = parties[k], autre = et.parties.find(q => q.id === z.dataset.partie);
      if (autre.id !== p.id) { secoue(z); return aide('Tu as touché ' + autre.le + '. ' + p.indice); }
      z.classList.add('trouvee'); z.setAttribute('aria-label', maj(p.le)); sons.bon(); attend = true;
      info(p.role, () => { attend = false; k++; if (k < parties.length) demander(); else suite(); });
    }
    sc.addEventListener('click', e => { const z = e.target.closest('.zone'); if (z) toucher(z); });
    sc.addEventListener('keydown', e => { const z = e.target.closest('.zone'); if (z && (e.key === 'Enter' || e.key === ' ')) { e.preventDefault(); toucher(z); } });
    demander();
  };

  /* ---------- Fin de mission ---------- */
  function finMission() {
    const m = cours.m, e = age === '4' ? 3 : cours.erreurs === 0 ? 3 : cours.erreurs <= 2 ? 2 : 1, avant = etoiles(m);
    let paquet = '';
    if (!avant) {
      // Un paquet de Cartes des sciences par mission réussie, une seule fois par album.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(age, 'potager-' + age + '-' + m.id) || ''; } catch (err) { paquet = ''; }
    }
    if (e > avant) { memo.fait[age][m.id] = e; noter(); }
    const ms = missions(), prochaine = cours.i + 1 < ms.length ? cours.i + 1 : -1, tout = ms.every(x => etoiles(x));
    const appris = [].concat(m.appris);
    const titre = tout && !avant ? 'Tout ton potager a poussé\u00a0!' : 'Mission réussie\u00a0!';
    $('#fin-dedans').innerHTML = '<div class="fin-plante">' + D.plante(m.plante, calme.matches ? 5 : 1) + '</div><div class="fin-texte"><h2>' + titre + '</h2>' +
      '<p class="graines-or grand" aria-label="' + e + ' graines d’or sur 3">' + [1, 2, 3].map(k => '<u class="' + (k <= e ? 'or' : '') + '"></u>').join('') + '</p>' +
      (age === '7' && e < 3 ? '<p class="conseil">Rejoue la mission sans te tromper pour gagner les 3 graines d’or.</p>' : '') +
      '<div class="appris"><b>' + (age === '4' ? 'Tu as appris' : 'À retenir') + '</b><ul>' + appris.map(a => '<li>' + echappe(a) + '</li>').join('') + '</ul></div>' +
      (paquet ? '<a class="paquet" id="lien-paquet" href="' + paquet + '"><svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e8743b" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3f78c4" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fbf3e0" stroke="#4b2e1e" stroke-width="3"/><path d="M40 30l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2c14e" stroke="#4b2e1e" stroke-width="2.400" stroke-linejoin="round"/></svg><span><b>Un paquet de Cartes des sciences\u00a0!</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="fin-boutons">' + (prochaine >= 0 ? '<button class="bouton" id="fin-suite">Mission suivante</button>' : '') + '<button class="bouton clair" id="fin-potager">Voir le potager</button></div></div>';
    garde = maintenant() + 600; document.body.classList.add('fin-ouverte');
    $('#fin').hidden = false; sons.fanfare(); Fete.lancer(tout && !avant ? 160 : 90);
    const p = $('#fin-dedans .plante'); [2, 3, 4, 5].forEach((s, k) => apres(350 + k * 500, () => { p.dataset.stade = s; }));
    apres(600, () => dire(titre + ' ' + (age === '4' ? appris[0] : '') + (paquet ? ' Tu gagnes un paquet de cartes des sciences\u00a0!' : '')), true);
    const id = m.id;
    // Au retour de l'album de cartes, l'enfant retrouvera son potager (et non l'accueil).
    if (paquet) $('#lien-paquet').onclick = () => { try { sessionStorage.setItem(CLE + '-retour', age); } catch (err) { /* rien */ } };
    $('#fin-potager').onclick = () => { sons.clic(); potager(id); };
    if (prochaine >= 0) $('#fin-suite').onclick = () => { sons.clic(); lancer(prochaine); };
  }

  /* ---------- Boutons ---------- */
  $$('.age').forEach(b => b.addEventListener('click', () => { age = b.dataset.age; sons.clic(); potager(); }));
  $('#btn-potager').addEventListener('click', () => { sons.clic(); potager(); });
  $('#btn-age').addEventListener('click', () => { sons.clic(); accueil(); });
  $('#btn-son').addEventListener('click', () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else sons.clic(); });
  window.addEventListener('pagehide', taire);
  document.addEventListener('keydown', e => { if (e.key === 'Escape' && document.body.dataset.ecran === 'jeu') potager(); });

  document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });

  $('#oiseau').innerHTML = D.i('oiseau');
  planter(); majSon(); accueil(); garde = 0;
  try { const a = sessionStorage.getItem(CLE + '-retour'); sessionStorage.removeItem(CLE + '-retour'); if (a === '4' || a === '7') { age = a; potager(); } } catch (e) { /* rien */ }
})();
