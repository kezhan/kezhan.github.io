/* Le moulin à mots : syllabes, sons et mots à moudre, pour les enfants de 4 et 7 ans.
 * Avec un joueur, le moulin suit son âge exact : de petits sacs à 3 ans (petits.js), de grands sacs de 9 à 12 ans (grands.js).
 * Les mots et la fabrique des questions sont dans donnees.js, les dessins dans dessins.js.
 * Rien n'est envoyé nulle part : la progression et l'étal du boulanger restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const M = window.MOULIN_DONNEES, D = window.MoulinDessins, MOTS = M.mots, P = window.MOULIN_PETITS, G = window.MOULIN_GRANDS;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const maj = s => s.charAt(0).toLocaleUpperCase('fr-FR') + s.slice(1);
  const g = s => '« ' + s + ' »';   // entre guillemets français
  // Typographie : pas de retour à la ligne avant ! ? : ; ni à l'intérieur des guillemets.
  const nb = t => String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\s)-(?=[a-zé])/g, '$1-\u2060');
  const NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'];

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-moulin-v1';
  let memo = { muet: false, age: '', niv: { 4: {}, 7: {} }, vu: { 4: {}, 7: {} } };   // et aussi 3 et 9 : les petits et les grands sacs
  try { const lu = JSON.parse(localStorage.getItem(CLE) || '{}'); memo = Object.assign(memo, lu); memo.niv = Object.assign({ 4: {}, 7: {} }, lu.niv); memo.vu = Object.assign({ 4: {}, 7: {} }, lu.vu);
    ['niv', 'vu'].forEach(q => [3, 4, 7, 9].forEach(a => { if (!memo[q][a] || typeof memo[q][a] !== 'object') memo[q][a] = {}; })); }   // une sauvegarde abîmée ne casse pas le jeu
   catch (e) { /* mode privé : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '';
  // L'âge exact du joueur, quand il y en a un : il choisit les petits sacs (3 ans), les grands sacs (9 ans et plus) et le sac qui brille.
  const JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  const cran = () => joueur() ? JR.difficulte() : 0;
  const AGES = { 4: [3, 3.6, 4, 4.4, 4.8, 5.2], 7: [5.4, 6, 6.4, 6.7, 7, 7.4, 7.8], 9: G.ages };   // l'âge où chaque sac convient
  const petit = () => age === '3' || age === '4';   // on ne lit pas encore : tout est dit
  const sacs = () => age === '3' ? P.sacs : age === '9' ? G.sacs : M.activites[age] || [];
  const fabriquer = (id, niveau) => age === '3' ? P.fabriques[id](niveau, Math.random) : age === '9' ? G.fabriques[id](niveau, Math.random) : M.fabriquer(id, niveau);
  const avance = () => joueur() && AGES[age] ? JR.avance(AGES[age]) : 0;
  const grands = () => !!joueur() && (cran() >= 8.8 || Object.keys(memo.niv[9]).length > 0 || M.activites[7].every(a => (+memo.niv[7][a.id] || 0) >= 3));
  function choisirPorte(porte) { return porte === '4' && joueur() && cran() < 4 ? '3' : porte === '7' && grands() ? '9' : porte; }
  const nivFait = id => Math.min(3, Math.max(0, +memo.niv[age][id] || 0));
  const painsCuits = () => sacs().filter(a => nivFait(a.id) > 0).length;

  /* ---------- Le décor : les épis du premier plan ---------- */
  function planter() {
    let gr = 20261223; const r = () => (gr = (gr * 16807) % 2147483647) / 2147483647;
    let s = '';
    for (let x = 6; x < 1200; x += 20 + r() * 26) {
      const y = 808 - r() * 14, h = 58 + r() * 60, p = (r() - .5) * 26, c = r() < .5 ? '#e2a528' : '#d99a1e';
      s += '<g class="ble" style="--d:' + (r() * -5).toFixed(2) + 's"><path d="M' + x.toFixed(0) + ' ' + y.toFixed(0) + 'q' + (p * .3).toFixed(0) + ' ' + (-h * .6).toFixed(0) + ' ' + p.toFixed(0) + ' ' + (-h).toFixed(0) + '" fill="none" stroke="' + c + '" stroke-width="4" stroke-linecap="round"/>' +
        '<ellipse cx="' + (x + p).toFixed(0) + '" cy="' + (y - h - 12).toFixed(0) + '" rx="7" ry="17" fill="' + c + '" transform="rotate(' + (p * .8).toFixed(0) + ' ' + (x + p).toFixed(0) + ' ' + (y - h).toFixed(0) + ')"/></g>';
    }
    $('#bles').innerHTML = s;
  }

  // Le grand moulin de l'accueil (ses ailes tournent) et le petit de la barre (il tourne quand on a juste).
  function moulin(petit) {
    const aile = a => '<g transform="rotate(' + a + ')"><path d="M0 0V-118" stroke="#6b4a2f" stroke-width="6" stroke-linecap="round"/><rect x="2" y="-118" width="30" height="84" rx="3" fill="#fffaf0" stroke="#6b4a2f" stroke-width="4"/>' +
      (petit ? '' : '<path d="M2-97h30M2-76h30M2-55h30M17-118v84" stroke="#6b4a2f" stroke-width="2.4"/>') + '</g>';
    return '<svg class="moulin' + (petit ? ' mini' : '') + '" viewBox="0 0 300 340" aria-hidden="true"><g stroke="#4a3526" stroke-width="' + (petit ? 9 : 5) + '" stroke-linejoin="round" stroke-linecap="round">' +
      (petit ? '' : '<ellipse cx="150" cy="328" rx="120" ry="10" fill="#d9a93a" stroke="none" opacity=".6"/>') +
      '<path d="M92 328 114 138h72l22 190Z" fill="#fbe7b8"/>' + (petit ? '' : '<path d="M97 286h106M102 240h96M107 194h86" stroke="#e9cf96" stroke-width="3"/>') +
      '<path d="M100 142 150 70l50 72Z" fill="#e5503f"/><path d="M134 328v-44a16 16 0 0 1 32 0v44Z" fill="#a0683a"/>' + (petit ? '' : '<circle cx="158" cy="306" r="2.6" fill="#f6c33c" stroke="none"/><rect x="138" y="196" width="24" height="28" rx="12" fill="#8fd0f0"/><path d="M150 196v28M138 212h24" stroke-width="2.6"/>') +
      (petit ? '' : '<g transform="translate(222 286)"><path d="M-22 42c-9-16-9-34 0-48h44c9 14 9 32 0 48Z" fill="#f3e2bd"/><path d="M-18-6c-5-7-3-12 2-14 6 3 12 3 16 0 4 3 10 3 16 0 5 2 7 7 2 14Z" fill="#f3e2bd"/><path d="M-18-6h36" stroke="#b5793f" stroke-width="4"/></g>' +
        '<g transform="translate(60 300)"><path d="M-18 28c-7-12-7-26 0-36h36c7 10 7 24 0 36Z" fill="#f3e2bd"/><path d="M-14-8c-4-6-2-10 2-12 8 4 16 4 24 0 4 2 6 6 2 12Z" fill="#f3e2bd"/></g>') +
      '<g transform="translate(150 128)"><g class="ailes">' + [0, 90, 180, 270].map(aile).join('') + '</g><circle r="9" fill="#4a3526" stroke="none"/></g></g></svg>';
  }

  /* ---------- La fête : un nuage de farine et de grains dorés ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, H = 0;
    const TEINTES = ['#fff', '#f2b01e', '#ffe08a', '#e5503f', '#fff', '#5ab0e8'];
    function image() {
      marche = 0; x.clearRect(0, 0, L, H); if (!bouts.length) return;
      bouts = bouts.filter(b => b.y < H + 40 && b.vie > 0);
      for (const b of bouts) {
        b.vy += .15; b.vx *= .99; b.x += b.vx; b.y += b.vy; b.a += b.va; b.vie--;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f) x.ellipse(0, 0, b.r * .45, b.r, 0, 0, 6.28); else x.arc(0, 0, b.r * .45, 0, 6.28);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; }, lancer(n) {
      if (calme.matches) return;
      const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0);
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: H * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 5 + Math.random() * 8, c: TEINTES[i % TEINTES.length], f: i % 3 !== 0, vie: 150 + Math.random() * 60 }); }
      if (!marche) marche = requestAnimationFrame(image);
    } };
  })();

  /* ---------- Les sons (Web Audio) et la voix ---------- */
  let ctx = null;
  const audio = () => { if (memo.muet) return null; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; } return ctx; };
  function note(f, quand, duree, forme, vol, f2) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), o = a.createOscillator(), gn = a.createGain();
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    gn.gain.setValueAtTime(0, t); gn.gain.linearRampToValueAtTime(vol || .16, t + .012); gn.gain.exponentialRampToValueAtTime(.0008, t + duree);
    o.connect(gn).connect(a.destination); o.start(t); o.stop(t + duree + .03);
  }
  function souffle(quand, duree, freq, vol) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), n = Math.floor(a.sampleRate * duree), buf = a.createBuffer(1, n, a.sampleRate), d = buf.getChannelData(0);
    for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    const s = a.createBufferSource(), fl = a.createBiquadFilter(), gn = a.createGain(); s.buffer = buf; fl.type = 'bandpass'; fl.frequency.value = freq; fl.Q.value = .8; gn.gain.value = vol || .2;
    s.connect(fl).connect(gn).connect(a.destination); s.start(t);
  }
  const sons = {
    clic() { note(520, 0, .09, 'triangle', .12, 700); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    ote() { note(560, 0, .09, 'triangle', .1, 380); },
    tam() { note(150, 0, .22, 'sine', .34, 70); souffle(0, .08, 1100, .25); },
    pop() { note(300, 0, .14, 'sine', .16, 620); },
    oups() { note(392, 0, .16, 'sine', .12); note(330, .15, .26, 'sine', .12); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); souffle(.1, .5, 500, .12); },
    four() { note(120, 0, .2, 'sine', .3, 50); souffle(0, .12, 900, .3); note(1568, .12, .5, 'sine', .08); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); }
  };

  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  // Dit un texte. « fin » est appelée une seule fois, quand la voix a fini — ou, sans voix, après le temps de lire.
  let tour = 0, sourd = false;   // sourd : l’étal est ouvert par-dessus la question, la voix de la question attend
  function dire(texte, fin) {
    const ici = tour, debut = Date.now(), mini = fin ? 650 + (texte || '').length * (petit() ? 38 : 30) : 0; let fait = false;
    const clore = () => { if (fait) return; fait = true; if (fin && ici === tour) plusTard(fin, Math.max(60, mini - (Date.now() - debut))); };
    if (memo.muet || sourd || document.hidden || !('speechSynthesis' in window) || !texte) { clore(); return; }
    try {
      speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(texte.replace(/[«»]/g, ' ').replace(/___/g, ' ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = petit() ? .86 : .95; u.pitch = 1.08;
      u.onend = clore; u.onerror = clore; speechSynthesis.speak(u);
      if (fin) setTimeout(clore, 1600 + texte.length * 95);   // filet de sécurité : certaines tablettes n'annoncent jamais la fin
    } catch (e) { clore(); }
  }
  // Dit plusieurs textes à la suite, en faisant briller l'élément qui va avec chacun.
  function enchainer(etapes, fin) {
    let i = 0;
    const suite = () => {
      $$('.dite').forEach(e => e.classList.remove('dite'));
      if (i >= etapes.length) { if (fin) fin(); return; }
      const e = etapes[i++]; if (e.e) e.e.classList.add('dite'); if (e.avant) e.avant();
      dire(e.t, suite);
    };
    suite();
  }

  /* ---------- Écrans ---------- */
  let minuteries = [];
  const plusTard = (f, ms) => { const m = setTimeout(f, ms); minuteries.push(m); return m; };
  const toutArreter = () => { tour++; minuteries.forEach(clearTimeout); minuteries = []; taire(); $$('.dite').forEach(e => e.classList.remove('dite')); };
  const ICONES = {
    coche: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.5 4.5L19 7" fill="none" stroke="currentColor" stroke-width="3.6" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    fleche: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    retour: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    croix: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.2" stroke-linecap="round"/></svg>',
    paquet: '<svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e5503f" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3b7bd6" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fdf6e3" stroke="#4a3526" stroke-width="3"/><path d="M40 28l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2b01e" stroke="#4a3526" stroke-width="2.4" stroke-linejoin="round"/><path d="M24 78h32" stroke="#4a3526" stroke-width="3" stroke-linecap="round"/></svg>'
  };
  const IMAGE_SAC = { tape: 'tambour', debut: 'bateau', rime: 'chat', son: 'oreille', lettre: 'cube', assemble: 'moulin', syllabes: 'papillon', anagramme: 'tuiles', cache: 'hibou', famille: 'fleur', phrase: 'crayon', genre: 'lune', pluriel: 'etoile',
    ecoute: 'oreille', bruits: 'canard', moud: 'moulin', echo: 'chat', tete: 'bateau', long: 'elephant',
    dico: 'cube', morceaux: 'tuiles', homo: 'perroquet', contraire: 'montagne', nuance: 'feu', figure: 'loup', racine: 'carotte', voyage: 'ballon', presque: 'champignon' };
  const epis = (n, sur) => '<span class="epis" aria-hidden="true">' + [1, 2, 3].slice(0, sur || 3).map(i => '<i class="' + (i <= n ? 'plein' : '') + '">' + D.objet('epi') + '</i>').join('') + '</span>';

  function montrer(ecran) {
    toutArreter();
    document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(e => { $('#' + e).hidden = e !== ecran; });
    const r = $('#btn-retour'); r.hidden = ecran === 'accueil'; $('#btn-etal').hidden = ecran === 'accueil';
    $('span', r).textContent = ecran === 'carte' ? joueur() ? 'Accueil' : 'Âge' : 'Moulin';
    r.setAttribute('aria-label', ecran === 'carte' ? joueur() ? 'Retour à l’accueil' : 'Changer d’âge' : 'Retour au moulin');
    if (ecran !== 'jeu') $('#barre-centre').innerHTML = ecran === 'carte' && !joueur() ? '<span class="pastille">' + age + ' ans</span>' : '';
    majEtal();
  }
  const majEtal = () => { if (age) { $('#compte-etal').textContent = painsCuits() + '/' + sacs().length; $('#btn-etal').setAttribute('aria-label', 'Voir l’étal du boulanger : ' + painsCuits() + ' sur ' + sacs().length); } };

  function carte() {
    montrer('carte');
    document.body.dataset.age = petit() ? '4' : '7'; document.body.classList.toggle('grands-sacs', age === '9');
    const autre = $('#autrePage'); autre.hidden = !(age === '9' || age === '7' && grands()); autre.textContent = age === '9' ? 'Premiers sacs' : 'Grands sacs';
    // celui qui brille : le premier pas encore moulu, à partir de ceux qui conviennent au joueur
    const file = sacs().slice(avance()).concat(sacs().slice(0, avance())), prochain = file.find(a => nivFait(a.id) === 0) || file.find(a => nivFait(a.id) < 3);
    $('#sacs').innerHTML = sacs().map((a, i) => {
      const n = nivFait(a.id);
      return '<button type="button" class="sac' + (n >= 3 ? ' fini' : '') + (a === prochain ? ' prochain' : '') + '" data-id="' + a.id + '" style="--i:' + i + '" aria-label="' + a.titre + ' : ' + a.quoi + '. ' + (n >= 3 ? 'Les trois niveaux sont réussis.' : 'Niveau ' + (n + 1) + ' sur 3.') + '">' +
        '<span class="sac-img">' + D.objet(IMAGE_SAC[a.id]) + '</span><span class="sac-texte"><b>' + nb(a.titre) + '</b><small>' + nb(a.quoi) + '</small></span>' + epis(n) +
        (n > 0 ? '<span class="sac-pain">' + D.pain(a.pain) + '</span>' : '') + '</button>';
    }).join('');
    $$('#sacs .sac').forEach(b => { b.onclick = () => { audio(); sons.clic(); const a = sacs().find(z => z.id === b.dataset.id); lancer(a, Math.min(3, nivFait(a.id) + 1)); }; });
    const mot = 'Choisis un sac de mots à moudre !' + (prochain ? ' Celui qui brille, c’est : ' + prochain.titre.replace(/ !$/, '') + '.' : '');
    $('#redire-carte').onclick = () => { audio(); dire(mot); };
    if (petit()) plusTard(() => dire(mot), 400);
  }

  /* ---------- Une série : cinq ou six questions tirées d'un sac ---------- */
  let S = null, scene = null, redire = null;
  function lancer(act, niveau) {
    S = { act: act, niv: niveau, serie: fabriquer(act.id, niveau), i: 0, fautes: 0, avant: 0, premiere: !memo.vu[age][act.id] };
    memo.vu[age][act.id] = 1; noter();
    montrer('jeu'); scene = $('#scene');
    $('#barre-centre').innerHTML = '<span class="pastille en-jeu"><span class="mini-moulin" id="mini-moulin">' + moulin(true) + '</span><b>' + nb(act.titre) + '</b><i>niveau ' + niveau + '</i></span>' +
      '<span class="grains" role="img" id="grains" aria-label="Question 1 sur ' + S.serie.length + '">' + S.serie.map(() => '<i></i>').join('') + '</span>';
    question();
  }
  function question() {
    toutArreter();
    const q = S.serie[S.i]; S.gagne = false; S.avant = S.fautes;
    $$('#grains i').forEach((e, k) => { e.className = k < S.i ? 'fait' : k === S.i ? 'ici' : ''; });
    $('#grains').setAttribute('aria-label', 'Question ' + (S.i + 1) + ' sur ' + S.serie.length);
    scene.className = 'scene'; scene.innerHTML = ''; redire = null;
    ({ tape: jeuTape, images: jeuImages, chasse: jeuChasse, qcm: jeuQcm, ordre: jeuOrdre })[q.t](q);
    void scene.offsetWidth; scene.classList.add('entre');
  }
  // Le texte du meunier ; on le dit à voix haute, sauf si « voix » vaut false (ou un autre texte à dire).
  function consigne(texte, voix, fin) {
    $('#consigne-txt').textContent = nb(texte);
    const c = $('#consigne'); c.classList.remove('saute'); void c.offsetWidth; c.classList.add('saute');
    if (voix !== false) dire(typeof voix === 'string' ? voix : texte, fin);
  }
  function faute() { S.fautes++; sons.oups(); }
  // Bonne réponse : le moulin tourne, un grain de plus, et on passe à la suite (seul, ou avec la flèche s'il y a une règle à lire).
  function reussi(texte, attendre, voix) {
    sons.bon(); S.gagne = true;
    if (joueur() && S.niv > nivFait(S.act.id)) JR.resultat(S.fautes === S.avant);   // un niveau déjà réussi ne compte plus
    const g1 = $$('#grains i')[S.i]; if (g1) g1.className = 'fait neuf';
    const mm = $('#mini-moulin'); if (mm) { mm.classList.remove('tourne'); void mm.offsetWidth; mm.classList.add('tourne'); }
    scene.classList.add('gagne');
    const suite = () => { S.i++; if (S.i < S.serie.length) question(); else finSerie(); };
    if (attendre) {
      consigne(texte, voix);
      const b = document.createElement('button'); b.type = 'button'; b.className = 'continuer'; b.id = 'continuer'; b.setAttribute('aria-label', 'Continuer'); b.innerHTML = ICONES.fleche;
      scene.appendChild(b); b.onclick = () => { sons.clic(); suite(); }; plusTard(() => b.focus({ preventScroll: true }), 300);
    } else consigne(texte, voix, () => plusTard(suite, petit() ? 500 : 350));
  }
  // Une image de mot, en bouton. o.cible : la grande image de la question ; o.choix : une réponse possible ; l'étiquette (le mot écrit) reste cachée jusqu'à la bonne réponse.
  const carteMot = (k, o) => '<button type="button" class="carte-mot' + (o.choix ? ' choix" data-k="' + k : '') + '"' + (o.cible ? ' id="cible"' : '') + ' aria-label="' + (o.label || MOTS[k].m) + '">' +
    D.mot(k) + '<span class="etiquette" hidden>' + (o.etiquette || MOTS[k].m) + '</span></button>';
  const montrerEtiquettes = quoi => $$(quoi, scene).forEach(e => { e.hidden = false; });

  /* ---------- 4 ans : taper les syllabes ---------- */
  function jeuTape(q) {
    const mot = MOTS[q.mot].m; let coups = 0, fautes = 0, fini = false, occupe = false;
    scene.classList.add('sc-tape');
    scene.innerHTML = '<div class="duo"><div class="cote-image">' + carteMot(q.mot, { cible: true, label: 'Écouter le mot', etiquette: q.parts.join('<i>·</i>') }) + '</div>' +
      '<div class="cote-jeu"><div class="coups" id="coups" role="status" aria-label="Aucun coup"></div><div class="rang">' +
      '<button type="button" class="tambour" id="tambour" aria-label="Taper un coup de tambour">' + D.objet('tambour') + '</button>' +
      '<button type="button" class="valider" id="valider" disabled aria-label="J’ai fini de taper">' + ICONES.coche + '</button></div></div></div>';
    const zone = $('#coups'), tambour = $('#tambour'), valider = $('#valider');
    const grain = classe => { const i = document.createElement('i'); i.className = classe || ''; zone.appendChild(i); return i; };
    const vider = () => { coups = 0; zone.innerHTML = ''; valider.disabled = true; zone.setAttribute('aria-label', 'Aucun coup'); };
    const texte = 'Tape les syllabes du mot ' + g(mot) + '.';
    redire = entier => consigne(texte, maj(mot) + '. ' + (S.i === 0 || entier ? 'Tape sur le tambour : un coup pour chaque syllabe. Ensuite, touche le bouton vert.' : 'Tape les syllabes, puis touche le bouton vert !'));
    redire();
    // Le meunier montre : une syllabe, un coup.
    const montre = fin => { vider(); enchainer(q.parts.map(p => ({ t: M.dit(p), avant: () => { grain('montre'); sons.tam(); tambour.classList.remove('frappe'); void tambour.offsetWidth; tambour.classList.add('frappe'); } })), fin); };
    tambour.onclick = () => {
      if (fini || occupe) return; audio(); taire();
      if (coups >= 6) vider();
      coups++; const f = $('.fantome', zone); if (f) f.className = ''; else grain();   // avec l'aide, on remplit les grains dessinés d'avance
      sons.tam(); valider.disabled = false; zone.setAttribute('aria-label', coups + (coups > 1 ? ' coups' : ' coup'));
      tambour.classList.remove('frappe'); void tambour.offsetWidth; tambour.classList.add('frappe');
    };
    valider.onclick = () => {
      if (fini || occupe || !coups) return; audio();
      if (coups === q.n) {
        fini = true; tambour.disabled = valider.disabled = true; montrerEtiquettes('.etiquette');
        sons.pop(); plusTard(() => montre(() => reussi('Bravo ! ' + g(mot) + ' : ' + q.n + (q.n > 1 ? ' syllabes.' : ' syllabe.'), false, 'Bravo ! ' + maj(mot) + ' : ' + NOMBRES[q.n] + (q.n > 1 ? ' syllabes.' : ' syllabe.'))), 250);
        return;
      }
      fautes++; faute(); occupe = true; valider.disabled = true; zone.classList.add('faux');
      consigne('Écoute bien : je tape ' + g(mot) + '.', 'Écoute bien.', () => { zone.classList.remove('faux'); montre(() => plusTard(() => {
        vider(); occupe = false;
        if (fautes >= 2) for (let k = 0; k < q.n; k++) grain('fantome');
        consigne('À toi ! Tape les syllabes de ' + g(mot) + '.', 'À toi !');
      }, 500)); });
    };
    $('#cible').onclick = () => { if (!occupe) { audio(); dire(mot); } };
  }

  /* ---------- 4 ans : ça commence pareil, ça rime ---------- */
  function jeuImages(q) {
    if (q.genre === 'petit') { jeuDeux(q); return; }
    const debut = q.genre === 'debut', mot = MOTS[q.cible].m; let fini = false, fautes = 0;
    scene.classList.add('sc-images');
    scene.innerHTML = '<div class="duo"><div class="cote-image">' + carteMot(q.cible, { cible: true, label: 'Écouter le mot : ' + mot }) + '</div>' +
      '<div class="cote-jeu"><div class="choix-images n' + q.choix.length + '">' + q.choix.map(k => carteMot(k, { choix: true })).join('') + '</div></div></div>';
    const texte = debut ? 'Quel mot commence comme ' + g(mot) + ' ?' : 'Quel mot rime avec ' + g(mot) + ' ?';
    redire = () => { consigne(texte, false); enchainer([{ t: texte, e: $('#cible') }].concat(q.choix.map(k => ({ t: MOTS[k].m, e: $('.choix[data-k="' + k + '"]', scene) })))); };
    redire();
    $('#cible').onclick = () => { audio(); dire(mot); };
    $$('.choix', scene).forEach(b => {
      b.onclick = () => {
        if (fini || b.classList.contains('eteinte')) return; audio(); toutArreter();
        const k = b.dataset.k, m = MOTS[k].m;
        if (k === q.bon) {
          fini = true; b.classList.remove('aide'); b.classList.add('juste'); $('#cible').classList.add('juste'); montrerEtiquettes('#cible .etiquette, .juste .etiquette');
          $$('.choix', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); });
          reussi(maj(mot) + ', ' + m + (debut ? ' : ça commence pareil !' : ' : ça rime !'));
          return;
        }
        fautes++; faute(); b.classList.add('faux'); plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); b.disabled = true; }, 600);
        if (fautes >= 2 || q.choix.length === 2) $('.choix[data-k="' + q.bon + '"]', scene).classList.add('aide');
        consigne(debut ? g(maj(m)) + ' ne commence pas comme ' + g(mot) + '. Essaie encore !' : g(maj(m)) + ' ne rime pas avec ' + g(mot) + '. Essaie encore !');
      };
    });
  }

  /* ---------- 3 ans : deux images, une question dite ---------- */
  const ecrit = t => Array.isArray(t) ? t[0] : t, dit = t => Array.isArray(t) ? t[1] : t;   // [ce qui s'écrit, ce qui se dit]
  function jeuDeux(q) {
    let fini = false;
    scene.classList.add('sc-images', 'sc-deux');
    scene.innerHTML = '<div class="duo"><div class="cote-image">' + (q.cible ? carteMot(q.cible, { cible: true, label: 'Écouter le mot : ' + MOTS[q.cible].m }) : '<button type="button" class="carte-mot ecouter" id="cible" aria-label="Écouter la question">' + D.objet(IMAGE_SAC[S.act.id] === 'moulin' ? 'moulin' : 'oreille') + '</button>') + '</div>' +
      '<div class="cote-jeu"><div class="choix-images n2">' + q.choix.map(k => carteMot(k, { choix: true })).join('') + '</div></div></div>';
    const image = k => $('.choix[data-k="' + k + '"]', scene);
    // la question d'abord ; puis chaque image dit son nom (sauf quand il faut justement trouver le mot soi-même)
    redire = () => { consigne(ecrit(q.texte), false); enchainer([{ t: dit(q.texte), e: $('#cible') }].concat(q.cible || q.epele ? q.choix.map(k => ({ t: q.epele ? P.epele(k, true) : maj(MOTS[k].m) + '.', e: image(k) })) : [])); };
    redire();
    $('#cible').onclick = () => { if (fini) return; audio(); toutArreter(); if (q.cible) dire(MOTS[q.cible].m); else redire(); };
    $$('.choix', scene).forEach(b => {
      b.onclick = () => {
        if (fini || b.classList.contains('eteinte')) return; audio(); toutArreter();
        if (b.dataset.k === q.bon) {
          fini = true; b.classList.remove('aide'); b.classList.add('juste'); montrerEtiquettes('.juste .etiquette');
          $$('.choix', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); });
          reussi(ecrit(q.oui), false, dit(q.oui)); return;
        }
        faute(); b.classList.add('faux'); b.disabled = true; plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); }, 600);
        image(q.bon).classList.add('aide'); consigne(ecrit(q.non), dit(q.non));
      };
    });
  }

  /* ---------- 4 ans : la chasse au son ---------- */
  function jeuChasse(q) {
    const son = q.son, dit = M.sons[son].dit; let reste = q.bons.length, fautes = 0;
    scene.classList.add('sc-chasse');
    scene.innerHTML = '<div class="chasse"><div class="son-vedette"><button type="button" class="bulle-son" id="cible" aria-label="Écouter le son ' + son + '">' + D.objet('oreille') + '<b>' + son + '</b></button>' +
      '<div class="coups fixes" id="coups" role="status" aria-label="' + reste + ' mots à trouver">' + q.bons.map(() => '<i class="fantome"></i>').join('') + '</div></div>' +
      '<div class="grille-images n' + q.choix.length + '">' + q.choix.map(k => carteMot(k, { choix: true })).join('') + '</div></div>';
    const texte = 'Trouve les ' + NOMBRES[reste] + ' mots où tu entends ' + g(son) + '.';
    redire = () => { consigne(reste === q.bons.length ? texte : 'Il reste ' + (reste > 1 ? NOMBRES[reste] + ' mots' : 'un mot') + ' où tu entends ' + g(son) + '.', false);
      enchainer([{ t: 'Trouve les mots où tu entends le son : ' + dit + ' !', e: $('#cible') }].concat($$('.choix:not(.eteinte):not(.juste)', scene).map(b => ({ t: MOTS[b.dataset.k].m, e: b })))); };
    consigne(texte, false);
    // Le meunier nomme chaque image (à 4 ans on ne lit pas, et un dessin peut tromper) ; toucher une image l'interrompt.
    enchainer([{ t: 'Trouve les ' + NOMBRES[reste] + ' mots où tu entends le son : ' + dit + ' !', e: $('#cible') }].concat(q.choix.map(k => ({ t: MOTS[k].m, e: $('.choix[data-k="' + k + '"]', scene) }))));
    $('#cible').onclick = () => { audio(); dire(dit); };
    $$('.choix', scene).forEach(b => {
      b.onclick = () => {
        if (b.classList.contains('eteinte') || b.classList.contains('juste') || !reste) return; audio(); toutArreter();
        const k = b.dataset.k, m = MOTS[k].m;
        if (q.bons.indexOf(k) >= 0) {
          reste--; b.classList.remove('aide'); b.classList.add('juste'); montrerEtiquettes('.choix[data-k="' + k + '"] .etiquette');
          const f = $('#coups .fantome'); if (f) f.className = 'neuf'; $('#coups').setAttribute('aria-label', reste ? reste + ' à trouver' : 'Tout est trouvé');
          if (!reste) { $$('.choix', scene).forEach(z => { z.disabled = true; if (!z.classList.contains('juste')) z.classList.add('eteinte'); }); reussi('Bravo ! On entend ' + g(son) + ' dans ' + q.bons.map(z => g(MOTS[z].m)).join(', ') + '.', false, 'Bravo ! On entend ' + dit + ' dans ' + q.bons.map(z => MOTS[z].m).join(', ') + '.'); return; }
          sons.pop(); consigne('Oui ! On entend ' + g(son) + ' dans ' + g(m) + '.', maj(m) + '. Oui !');
          return;
        }
        fautes++; faute(); b.classList.add('faux'); plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); b.disabled = true; }, 600);
        if (fautes >= 2) { const a = $$('.choix', scene).find(z => q.bons.indexOf(z.dataset.k) >= 0 && !z.classList.contains('juste')); if (a) a.classList.add('aide'); }
        consigne('Dans ' + g(m) + ', on n’entend pas ' + g(son) + '.', maj(m) + '. Non, on n’entend pas ' + dit + '.');
      };
    });
  }

  /* ---------- Les questions à choix : lettre, son caché, famille, phrase, genre, pluriel ---------- */
  const FEMININS_UN = ['souris', 'noix'];
  function jeuQcm(q) {
    const F = q.forme, mot = q.mot ? MOTS[q.mot].m : ''; let fini = false, fautes = 0, haut = '', texte = '', voix = true, image = !!q.mot;
    const TROU = '<span class="trou" id="trou">?</span>';
    if (F === 'lettre') { haut = carteMot(q.mot, { cible: true, label: 'Écouter le mot', etiquette: '<b>' + M.majuscules(mot).charAt(0) + '</b>' + M.majuscules(mot).slice(1) }); texte = 'Par quelle lettre commence ' + g(mot) + ' ?'; voix = maj(mot) + '. Par quelle lettre commence ' + mot + ' ?'; }
    if (F === 'cache') { haut = carteMot(q.mot, { cible: true, label: 'Écouter le mot' }) + '<p class="mot-trou">' + q.avant + TROU + q.apres + '</p>'; texte = 'Quelles lettres manquent pour écrire ce mot ?'; voix = 'Quelles lettres manquent pour écrire ' + mot + ' ?'; }
    if (F === 'famille') { texte = 'Trois mots sont de la même famille. Touche l’intrus !'; }
    if (F === 'phrase') { haut = '<p class="phrase">' + nb(q.phrase).replace('___', TROU) + '</p>'; texte = 'Quel mot manque dans la phrase ?'; }
    if (F === 'genre') { haut = (image ? carteMot(q.mot, { cible: true, label: 'Écouter le mot' }) : '') + '<p class="mot-trou">' + TROU + ' ' + q.texte + '</p>'; texte = g('Un') + ' ou ' + g('une') + ' ?'; voix = maj(q.texte) + ' : un, ou une ?'; }
    const un = (F === 'pluriel' || F === 'fin') && FEMININS_UN.indexOf(q.singulier) >= 0 ? 'une ' : 'un ';
    if (F === 'feminin') { haut = '<p class="transfo"><span>un ' + q.masculin + '</span><i aria-hidden="true">→</i><span>une ' + TROU + '</span></p>'; texte = 'Quel est le féminin ?'; voix = 'Un ' + q.masculin + '. Quel est le féminin ?'; }
    if (F === 'fin') { haut = '<p class="transfo"><span>' + un + q.singulier + '</span><i aria-hidden="true">→</i><span>des <span class="colle">' + q.singulier + TROU + '</span></span></p>'; texte = 'Au pluriel : ' + g('s') + ' ou ' + g('x') + ' ?'; voix = maj(un) + q.singulier + ', des ' + q.pluriel + '. Au pluriel, on écrit un s, ou un x ?'; }
    if (F === 'pluriel') { haut = '<p class="transfo"><span>' + un + q.singulier + '</span><i aria-hidden="true">→</i><span>des ' + TROU + '</span></p>'; texte = 'Comment écrit-on le pluriel ?'; }
    if (F === 'grand') {
      let p = nb(q.phrase).replace('___', TROU); if (q.racine) p = p.replace(new RegExp(q.racine.replace(/[eé]/g, '[eéè]'), 'g'), '<b class="racine">$&</b>');
      haut = '<p class="phrase">' + p + '</p>'; texte = q.consigne; voix = q.consigne + ' ' + q.phrase;
    }
    scene.classList.add('sc-qcm', 'f-' + F); if (q.longs) scene.classList.add('longs'); if (image) scene.classList.add('avec-image');
    scene.innerHTML = '<div class="qcm">' + (haut ? '<div class="tableau">' + haut + '</div>' : '') +
      '<div class="tuiles n' + q.choix.length + '">' + q.choix.map((c, i) => '<button type="button" class="tuile" data-i="' + i + '">' + c + '</button>').join('') + '</div></div>';
    // la première lettre (4 ans) : après la question, le meunier nomme chaque lettre proposée
    redire = F === 'lettre' ? () => { consigne(texte, false); enchainer([{ t: voix, e: $('#cible') }].concat($$('.tuile:not(.eteinte)', scene).map(b => ({ t: q.choix[+b.dataset.i], e: b })))); }
      : () => consigne(texte, voix);
    redire();
    const cible = $('#cible'); if (cible) cible.onclick = () => { audio(); dire(mot); };
    const remplir = () => { const t = $('#trou'); if (t) { t.textContent = q.bon; t.classList.add('plein'); } };
    $$('.tuile', scene).forEach(b => {
      b.onclick = () => {
        if (fini || b.classList.contains('eteinte')) return; audio(); toutArreter();
        const c = q.choix[+b.dataset.i];
        if (c === q.bon) {
          fini = true; b.classList.remove('aide'); b.classList.add('juste'); remplir();
          $$('.tuile', scene).forEach(z => { z.disabled = true; if (z !== b && F !== 'famille') z.classList.add('eteinte'); });
          if (F === 'lettre') { montrerEtiquettes('.etiquette'); reussi('Oui ! ' + g(c) + ' comme ' + g(mot) + '.', false, 'Oui ! ' + c + ', comme ' + mot + '.'); }
          else if (F === 'cache') reussi('Oui ! ' + g(mot) + ' s’écrit avec ' + g(c) + '.', false, 'Oui ! ' + maj(mot) + '.');
          else if (F === 'famille') { b.classList.remove('juste'); b.classList.add('intrus'); $$('.tuile', scene).forEach(z => { if (z !== b) z.classList.add('parent'); }); reussi(g(maj(c)) + ' est l’intrus. Les autres sont de la famille de ' + g(q.famille[0]) + '.', true); }
          else if (F === 'phrase') { const p = q.phrase.replace('___', c); reussi(q.regle ? q.regle : p, !!q.regle, p); }
          else if (F === 'grand') reussi(q.regle, true);
          else if (F === 'genre') reussi('Oui ! On dit ' + g(c + ' ' + q.texte) + '.', false, 'Oui ! ' + maj(c) + ' ' + q.texte + '.');
          else if (F === 'feminin') reussi('Oui ! Un ' + q.masculin + ', une ' + c + '.');
          else reussi(q.regle, true, maj(un) + q.singulier + ', des ' + (q.pluriel || c) + '.');
          return;
        }
        fautes++; faute(); b.classList.add('faux'); plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); b.disabled = true; }, 600);
        if (fautes >= 2 && q.choix.length > 2) $$('.tuile', scene).find(z => q.choix[+z.dataset.i] === q.bon).classList.add('aide');
        if (F === 'lettre') consigne('Ça, c’est la lettre ' + g(c) + '. Écoute bien le début : ' + g(mot) + '.', 'Ça, c’est la lettre ' + c + '. Écoute bien le début : ' + mot + '.');
        else if (F === 'cache') consigne('Avec ' + g(c) + ', on ne lit pas ' + g(mot) + '. Écoute bien, et essaie encore !', 'Non. Écoute bien : ' + mot + '. Essaie encore !');
        else if (F === 'famille') consigne(g(maj(c)) + ' est bien de la famille. Cherche encore l’intrus !');
        else if (F === 'genre') consigne('Non, on ne dit pas ' + g(c + ' ' + q.texte) + '. Et l’autre, comment ça sonne ?', 'Non, on ne dit pas : ' + c + ' ' + q.texte + '. Et l’autre, comment ça sonne ?');
        else if (F === 'grand') consigne(q.pq[c]);
        else if (F === 'phrase') {
          const regle = M.brut.REGLES_PHRASES[c];
          consigne(S.act.id === 'pluriel' ? 'Regarde bien la phrase : on parle d’un seul, ou de plusieurs ? Est-ce masculin ou féminin ?'
            : regle ? 'Pas ici. ' + regle + ' Est-ce que ça marche dans la phrase ?'
            : S.niv === 3 ? 'Cherche qui fait l’action, puis regarde la fin du verbe.'
            : 'Relis la phrase avec ' + g(c) + ' : elle ne veut rien dire. Quel mot irait bien ?');
        }
        else if (F === 'feminin') consigne(g(maj(c)) + ' est un autre mot. Comment appelle-t-on la femelle ou la femme : un ' + q.masculin + ', une… ?');
        else consigne('Pas cette fois. ' + q.regle);
      };
    });
  }

  /* ---------- Remettre des pièces dans l'ordre : syllabes ou lettres ---------- */
  function jeuOrdre(q) {
    const n = q.solution.length, petit = age === '4', lettres = q.forme === 'lettres', mots = q.forme === 'mots', bouts = q.forme === 'morceaux', enTrop = q.pieces.length - n;
    let cases = q.solution.map(() => null), verrou = q.solution.map(() => false), fautes = 0, fini = false, occupe = false;
    scene.classList.add('sc-ordre', 'f-' + q.forme, 'p' + q.pieces.length);
    scene.innerHTML = '<div class="duo"><div class="cote-image">' + (mots ? '' : q.mot ? carteMot(q.mot, { cible: true, label: 'Écouter le mot' }) : '<div class="devinette"><b aria-hidden="true">?</b><p>' + nb(q.indice) + '</p></div>') + '</div>' +
      '<div class="cote-jeu"><div class="cases c' + n + '" id="cases">' + q.solution.map((s, i) => '<button type="button" class="case" data-i="' + i + '"></button>').join('') + '</div>' +
      '<div class="pieces" id="pieces">' + q.pieces.map((p, j) => '<button type="button" class="piece" data-j="' + j + '">' + p + '</button>').join('') + '</div></div></div>';
    const trop = enTrop === 1 ? ' Attention : une ' + (lettres ? 'lettre' : 'syllabe') + ' est en trop !' : enTrop > 1 ? ' Attention : ' + NOMBRES[enTrop] + ' ' + (bouts ? 'morceaux' : 'syllabes') + ' sont en trop !' : '';
    const texte = mots ? q.indice : bouts ? 'Lis la définition, puis fabrique le mot, morceau par morceau.' + trop : petit ? 'Range les syllabes pour écrire ' + g(q.texte) + '.' + trop : !q.mot ? 'Lis la devinette, puis écris le mot avec les syllabes.' + trop : (lettres ? 'Remets les lettres dans l’ordre pour écrire le mot.' : 'Remets les syllabes dans l’ordre pour écrire le mot.') + trop;
    redire = entier => consigne(texte, petit ? maj(q.texte) + '. ' + (S.i === 0 || entier ? 'Touche les syllabes dans l’ordre pour fabriquer le mot.' : 'Fabrique le mot !') + trop : mots ? q.indice + ' ' + q.pieces.join(', ') + '.' : !q.mot ? q.indice + trop : texte);
    redire();
    const dessiner = () => {
      $$('.case', scene).forEach((c, i) => {
        const j = cases[i]; c.textContent = j === null ? mots ? i + 1 : '' : q.pieces[j]; c.classList.toggle('pleine', j !== null); c.classList.toggle('verrou', verrou[i]); c.disabled = fini;
        c.setAttribute('aria-label', 'Case ' + (i + 1) + (j === null ? ', vide' : ' : ' + q.pieces[j] + (verrou[i] ? ', bien placée' : ', toucher pour l’enlever')));
      });
      $$('.piece', scene).forEach((p, j) => { const posee = cases.indexOf(j) >= 0; p.classList.toggle('posee', posee); p.disabled = posee || fini; });
    };
    const verifier = () => {
      const bons = cases.map((j, i) => q.pieces[j] === q.solution[i]);
      if (bons.every(Boolean)) {
        fini = true; verrou = verrou.map(() => true); dessiner(); $('#cases').classList.add(mots ? 'range' : 'soude'); montrerEtiquettes('.etiquette');
        if (q.regle) { reussi('Bravo ! ' + q.regle, true); return; }
        reussi(petit ? 'Bravo ! Tu as fabriqué le mot ' + g(q.texte) + '.' : 'Bravo ! C’est le mot ' + g(q.texte) + '.', false, 'Bravo ! ' + maj(q.texte) + '.');
        return;
      }
      fautes++; faute();
      $$('.case', scene).forEach((c, i) => { if (!bons[i]) c.classList.add('faux'); });
      plusTard(() => {
        cases = cases.map((j, i) => bons[i] ? j : null); verrou = bons.slice(); occupe = false; $$('.case', scene).forEach(c => c.classList.remove('faux')); dessiner();
        if (fautes >= 2) { const i = verrou.indexOf(false), a = $$('.piece', scene).find((p, j) => cases.indexOf(j) < 0 && q.pieces[j] === q.solution[i]); if (a) a.classList.add('aide'); }
      }, 650);
      const unBon = bons.some(Boolean);
      if (mots) {   // la première paire mal rangée dit pourquoi
        const mis = cases.map(j => q.pieces[j]), i = mis.findIndex((m, k) => k && q.solution.indexOf(mis[k - 1]) > q.solution.indexOf(m)); consigne(q.conseil(mis[i], mis[i - 1])); return;
      }
      if (bouts) { const m = cases.map(j => q.pieces[j]).find((x, i) => !bons[i] && q.solution.indexOf(x) < 0); consigne(m && q.sens(m) ? q.sens(m) + '. Relis la définition : ' + q.indice : 'Pas dans cet ordre. Cherche d’abord le morceau du milieu, puis ce qui va devant et derrière.'); return; }
      if (petit) consigne(unBon ? 'Presque ! Les cases vertes sont bonnes. Continue !' : 'Pas dans cet ordre. Écoute bien ' + g(q.texte) + ', et essaie encore.', (unBon ? 'Presque ! ' : 'Pas dans cet ordre. ') + 'Écoute : ' + q.solution.map(M.dit).join(', ') + '.');
      else consigne(unBon ? 'Pas encore. Les cases vertes sont bonnes : continue !' : q.mot ? 'Pas dans cet ordre. Écoute le mot, et cherche d’abord par quoi il commence.' : 'Pas dans cet ordre. Relis la devinette, et cherche d’abord par quoi le mot commence.');
    };
    $$('.piece', scene).forEach(p => {
      p.onclick = () => {
        if (fini || occupe) return; audio(); const j = +p.dataset.j, i = cases.indexOf(null);
        if (i < 0 || cases.indexOf(j) >= 0) return;
        taire(); cases[i] = j; p.classList.remove('aide'); sons.pose(); dessiner();
        if (q.parle) dire(M.dit(q.pieces[j]));
        if (cases.indexOf(null) < 0) { occupe = true; plusTard(verifier, q.parle ? 800 : 450); }
        else { const c = $$('.case', scene)[cases.indexOf(null)]; if (document.activeElement === p) { const s = $$('.piece:not(.posee)', scene)[0]; if (s) s.focus({ preventScroll: true }); else c.focus({ preventScroll: true }); } }
      };
    });
    $$('.case', scene).forEach(c => {
      c.onclick = () => { const i = +c.dataset.i; if (fini || occupe || verrou[i] || cases[i] === null) return; audio(); cases[i] = null; sons.ote(); dessiner(); };
    });
    const cible = $('#cible'); if (cible) cible.onclick = () => { audio(); dire(q.texte); };
    dessiner();
  }

  /* ---------- Fin de série : le pain sort du four ---------- */
  function finSerie() {
    toutArreter();
    const act = S.act, niv = S.niv, avant = nivFait(act.id), nouveau = niv > avant, pain = M.pains[act.pain], sansFaute = S.fautes === 0;
    if (nouveau) memo.niv[age][act.id] = niv;
    let paquet = '';
    // Un paquet de cartes quand un sac est moulu jusqu'au bout (ses trois niveaux), une seule fois par album.
    if (nouveau && niv === 3) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(petit() ? '4' : '7', 'moulin-' + age + '-' + act.id) || ''; } catch (e) { paquet = ''; } }
    noter(); majEtal();
    const tout = sacs().every(a => nivFait(a.id) >= 3), f = $('#fin'), d = $('#fin-dedans');
    const titre = tout && nouveau ? 'Tout est moulu !' : nouveau && niv === 1 ? 'Le pain est cuit !' : nouveau ? 'Un épi de plus !' : 'Bien moulu !';
    const texte = tout && nouveau ? 'Tous les sacs sont moulus, tous les pains sont dorés. Le moulin est fier de toi !'
      : nouveau && niv === 1 ? 'Avec ta farine de mots, le boulanger a cuit ' + pain + '.'
      : nouveau && niv === 3 ? 'Trois épis : ce sac est moulu jusqu’au dernier grain !'
      : sansFaute ? 'Pas une seule erreur : ta farine est parfaite !' : 'Encore de la belle farine de mots pour le boulanger.';
    d.innerHTML = '<div class="fournee arrive"><div class="four"><span class="lueur"></span><span class="pain-cuit">' + D.pain(act.pain) + '</span></div>' +
      '<h3>' + nb(titre) + '</h3><p class="fin-sac">' + nb(act.titre) + ' · niveau ' + niv + '</p>' + epis(Math.max(avant, niv)).replace('class="epis"', 'class="epis grands' + (nouveau ? ' gagne' + niv : '') + '"') + '<p class="fin-texte">' + nb(texte) + '</p>' +
      (paquet ? '<a class="paquet" id="lien-paquet" href="' + paquet + '">' + ICONES.paquet + '<span><b>Un paquet de cartes !</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="actions"><button type="button" class="redire" id="redire-fin" aria-label="Réécouter">' + $('#redire').innerHTML + '</button><button type="button" class="gros" id="fin-suite">' + (niv < 3 ? 'Niveau ' + (niv + 1) : 'Rejouer') + ICONES.fleche + '</button><button type="button" class="petit" id="fin-carte">Le moulin</button></div></div>';
    f.hidden = false; f.className = 'voile ouvert';
    sons.fanfare(); plusTard(() => { sons.four(); Fete.lancer(tout && nouveau ? 180 : 110); }, 700);
    const mot = titre + ' ' + texte + (paquet ? ' Tu gagnes un paquet de cartes : touche-le pour l’ouvrir !' : '') + (petit() ? ' Pour continuer, touche le bouton vert.' : '');
    plusTard(() => dire(mot), 900); $('#redire-fin').onclick = () => { audio(); dire(mot); };
    $('#fin-suite').onclick = () => { sons.clic(); fermerFin(); lancer(act, Math.min(3, niv + 1)); };
    $('#fin-carte').onclick = () => { sons.clic(); fermerFin(); carte(); };
    plusTard(() => $('#fin-suite').focus({ preventScroll: true }), 900);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; };

  /* ---------- L'étal du boulanger : un pain par sac ---------- */
  function ouvrirEtal() {
    taire(); sons.clic();
    const e = $('#etal'), d = $('#etal-dedans'), n = painsCuits();
    d.innerHTML = '<div class="etal arrive"><header><h2>L’étal du boulanger</h2><p>' + n + ' sur ' + sacs().length + (n > 1 ? ' pains cuits' : ' pain cuit') + '</p>' +
      '<button type="button" class="fermer" id="fermer-etal" aria-label="Fermer l’étal">' + ICONES.croix + '</button>' + (petit() ? '<button type="button" class="redire" id="redire-etal" aria-label="Réécouter">' + $('#redire').innerHTML + '</button>' : '') + '</header><ul class="pains">' +
      sacs().map((a, i) => { const k = nivFait(a.id), nom = maj(M.pains[a.pain].replace(/^(le |la |l’)/, ''));
        return '<li class="pain' + (k ? ' cuit' : '') + (k >= 3 ? ' dore' : '') + '" style="--i:' + i + '"><span class="pain-img">' + D.pain(a.pain) + '</span><b aria-hidden="true">' + (k ? nom : '?') + '</b><small aria-hidden="true">' + nb(a.titre) + '</small>' + epis(k) +
          '<span class="lu">' + (k ? nom + ', ' + k + (k > 1 ? ' épis' : ' épi') + ' sur 3' : 'Pain pas encore cuit') + ' : ' + a.titre + '</span></li>'; }).join('') + '</ul>' +
      '<p class="etal-aide">Chaque sac a trois niveaux : un épi par niveau réussi.</p></div>';
    if (petit()) {   // à 4 ans, l’étal est dit, et se réécoute
      const mot = 'Voici l’étal du boulanger. ' + (n ? 'Tu as fait cuire ' + (n > 1 ? NOMBRES[n] + ' pains' : 'un pain') + ' !' : 'Il n’y a pas encore de pain.') + ' Pour revenir, touche la croix.';
      $('#redire-etal').onclick = () => { audio(); sourd = false; dire(mot); sourd = true; }; dire(mot);
    }
    sourd = true;
    $('#fermer-etal').onclick = fermerEtal; e.hidden = false; $('#fermer-etal').focus({ preventScroll: true });
  }
  const fermerEtal = () => { sons.clic(); taire(); sourd = false; $('#etal').hidden = true; };

  /* ---------- Démarrage ---------- */
  function majSon() { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  function demarrer() {
    planter();
    $('#vedette').innerHTML = moulin(false) + '<span class="vedette-meunier">' + D.meunier() + '</span>';
    $('#consigne-meunier').innerHTML = D.meunier(); $('#mini-pain').innerHTML = D.pain('croissant');
    majSon();
    $$('.age').forEach(b => { b.onclick = () => { age = b.dataset.age; memo.age = age; noter(); age = choisirPorte(age); audio(); sons.clic(); carte(); }; });
    $('#autrePage').onclick = () => { sons.clic(); age = age === '9' ? '7' : '9'; carte(); };
    if (cran() >= 8.8) $('.age[data-age="7"] i').textContent = 'Le secret des mots';
    if (memo.age) { const b = $('.age[data-age="' + memo.age + '"]'); if (b) b.classList.add('dernier'); }
    $('#btn-retour').onclick = () => { sons.clic(); if (document.body.dataset.ecran === 'jeu') carte(); else montrer('accueil'); };
    $('#btn-etal').onclick = ouvrirEtal;
    $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.clic(); } };
    $('#redire').onclick = () => { audio(); if (S && S.gagne) { if ($('#continuer')) dire($('#consigne-txt').textContent); return; } if (redire) { toutArreter(); redire(true); } };   // après une bonne réponse, la suite arrive toute seule (sauf s’il y a une règle à lire)
    document.addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#etal').hidden) fermerEtal(); });
    document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    addEventListener('pagehide', taire);
  }
  // Pour le joueur automatique (outils/jouer.js) : la question en cours, sans rien pouvoir changer.
  window.Moulin = { get encours() { return S && !$('#jeu').hidden ? { act: S.act.id, niv: S.niv, i: S.i, n: S.serie.length, q: S.serie[S.i], gagne: !!S.gagne, fautes: S.fautes } : null; } };
  demarrer();
})();
