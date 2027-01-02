/* Le potager des saisons : cultiver un jardin et découvrir comment vivent les plantes, en six étapes : l'étoile pour la maternelle, puis une par année.
 * Les missions et les règles sont dans donnees.js, grands.js et annees.js, quatre gestes dans gestes.js, les dessins dans dessins.js.
 * Rien n'est envoyé nulle part : la progression et le panier restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const P = window.Potager, D = window.Dessins;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const maj = s => s.charAt(0).toUpperCase() + s.slice(1);
  const nb = s => String(s).replace(/-(t-)?(il|elle|on|ils|elles|tu|vous)(?=[ ?.,]|$)/g, (z, t, p) => '\u2011' + (t ? 't\u2011' : '') + p).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=cm\b)/g, '$1\u00a0');   // pas de ponctuation orpheline en début de ligne
  const nomDe = id => (P.NOMS[id] || [id])[0], leDe = id => (P.NOMS[id] || [id, id])[1];
  const FLECHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.400" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  const COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7" fill="none" stroke="currentColor" stroke-width="3.600" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-potager-v1', SERIES = ['4', '7', '9'];
  let memo = { muet: false, fait: { 4: {}, 7: {}, 9: {} }, saisons: { 4: {}, 7: {}, 9: {} }, etapes: {} };
  try {
    // On ne garde d'une sauvegarde que ce qui a un sens : les missions et les saisons connues. La première version du jeu
    // gardait d'autres missions sous la même clé : chacune ouvre ici celles qui lui ressemblent (P.ANCIENNES), rien n'est perdu.
    const lu = JSON.parse(localStorage.getItem(CLE) || '{}'), a = (o, k) => o && typeof o === 'object' && Object.prototype.hasOwnProperty.call(o, k) && o[k];
    if (lu && typeof lu === 'object') {
      memo.muet = lu.muet === true;
      SERIES.forEach(g => {
        const f = a(lu.fait, g), s = a(lu.saisons, g);
        P.MISSIONS[g].forEach(m => { if (a(f, m.id)) memo.fait[g][m.id] = 1; });
        Object.keys(P.ANCIENNES[g]).forEach(vieille => { if (a(f, vieille)) P.ANCIENNES[g][vieille].forEach(id => { memo.fait[g][id] = 1; }); });
        P.SAISONS.forEach(z => { if (a(s, z.id)) memo.saisons[g][z.id] = 1; });
      });
      // Une étape déjà complète dans une sauvegarde d'avant les étapes a eu ses paquets, saison par saison : on ne la fête pas deux fois.
      const avant = !Object.prototype.hasOwnProperty.call(lu, 'etapes');
      P.ETAPES.forEach((e, i) => { if (a(lu.etapes, i) || (avant && e.l.every(id => memo.fait[id[1]][id]))) memo.etapes[i] = 1; });
    }
  } catch (e) { /* mode privé ou sauvegarde illisible : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  /* ---------- Les six étapes, et le niveau du joueur (joueurs/joueurs.js) ---------- */
  // marche : 0 (l'étoile) à 5. Jusqu'à 1, on ne lit pas : tout est dit, sans se presser ; à 2, on lit les phrases courtes et la voix aide encore.
  const ETAPES = P.ETAPES, JR = window.Joueurs; let marche = 0, fautes = 0;
  const petit = () => marche < 2, ecoute = () => marche < 3;
  const missions = () => ETAPES[marche].l.map(id => P.parId[id]);
  const estFait = m => !!memo.fait[m.id[1]][m.id];
  const finie = e => ETAPES[e].l.every(id => estFait(P.parId[id]));
  const joueur = () => { try { return (JR && JR.difficulte && JR.actif()) || null; } catch (e) { return null; } };
  function choisirMarche(porte) {
    const c = joueur() ? JR.difficulte() : porte === '4' ? 5 : 7.5;
    let e = c < 6 ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5; while (e < 5 && finie(e)) e++;
    return e;
  }
  const nomEtape = e => e ? 'Étape ' + e : 'Étape étoile, pour la maternelle';
  const prochaineMission = () => missions().find(m => !estFait(m));
  const recoltes = () => missions().map(m => m.recolte);
  const cueillies = () => missions().filter(estFait).map(m => m.recolte);

  /* ---------- Le jardin du décor : la haie, la clôture, les planches de légumes ---------- */
  function planter() {
    let g = 20261223; const r = () => (g = (g * 16807) % 2147483647) / 2147483647;
    let s = '';
    for (let x = -20; x < 1230; x += 44 + r() * 40) {
      const y = 506 - Math.sin(x / 210) * 12, k = r(), R = 26 + r() * 22;
      if (k < .3) s += '<g class="arbre-loin"><rect class="tronc" x="' + (x - 5) + '" y="' + (y - 70) + '" width="10" height="80"/><circle class="f1" cx="' + x + '" cy="' + (y - 96) + '" r="' + (R + 14) + '"/><circle class="f3" cx="' + (x - 14) + '" cy="' + (y - 110) + '" r="' + R * .5 + '"/><path class="branches" d="M' + x + ' ' + (y - 60) + 'l-26-50M' + x + ' ' + (y - 66) + 'l24-54M' + x + ' ' + (y - 70) + 'v-62"/></g>';
      else s += '<circle class="buisson ' + (k < .65 ? 'f2' : 'f1') + '" cx="' + x + '" cy="' + (y + 8) + '" r="' + R + '"/>';
    }
    $('#haie').innerHTML = s;
    s = '<path class="lisse" d="M270 498H1210M270 526H1210"/>';
    for (let x = 276; x < 1210; x += 30) s += '<path class="piquet" d="M' + x + ' 552V484l8-10 8 10v68Z"/>';
    $('#cloture').innerHTML = s;
    s = '';
    [[30, 668, 520], [640, 654, 540], [250, 742, 700]].forEach((b, j) => {
      s += '<path class="planche" d="M' + b[0] + ' ' + (b[1] + 20) + 'q' + b[2] / 2 + '-34 ' + b[2] + ' 0q-' + b[2] / 2 + ' 30-' + b[2] + ' 0Z"/><path class="planche-neige" d="M' + (b[0] + 30) + ' ' + (b[1] + 12) + 'q' + (b[2] / 2 - 30) + '-26 ' + (b[2] - 60) + ' 0q-' + (b[2] / 2 - 30) + ' 12-' + (b[2] - 60) + ' 0Z"/>';
      for (let x = b[0] + 50; x < b[0] + b[2] - 40; x += 46) {
        const y = b[1] + 14 + Math.sin((x - b[0]) / b[2] * Math.PI) * -12 + 8;
        s += j === 1 ? '<g class="plantule p2"><path d="M' + x + ' ' + y + 'v-30"/><circle cx="' + x + '" cy="' + (y - 32) + '" r="8"/><circle class="fruit-decor" cx="' + (x + 7) + '" cy="' + (y - 18) + '" r="6"/></g>'
          : '<path class="plantule" d="M' + x + ' ' + y + 'q-4-20-16-26 14 2 16 26ZM' + x + ' ' + y + 'q0-26 6-34 6 14-6 34ZM' + x + ' ' + y + 'q6-18 18-22-6 12-18 22Z"/>';
      }
    });
    $('#planches').innerHTML = s;
    s = '';
    for (let x = 10; x < 1200; x += 60 + r() * 60) {
      const y = 770 + r() * 26, k = r();
      s += '<path class="touffe" d="M' + x + ' ' + y + 'q-3-22-12-30 12 6 14 30ZM' + (x + 4) + ' ' + y + 'q2-28 12-38-4 18-6 38ZM' + (x + 9) + ' ' + y + 'q8-18 18-22-10 10-12 22Z"/>';
      if (k < .5) s += '<g class="fleur-sol c' + (1 + Math.floor(r() * 3)) + '"><path d="M' + (x + 26) + ' ' + (y + 2) + 'v-22"/><circle cx="' + (x + 26) + '" cy="' + (y - 22) + '" r="7"/><circle class="coeur" cx="' + (x + 26) + '" cy="' + (y - 22) + '" r="2.800"/></g>';
      if (k > .45) s += '<ellipse class="congere" cx="' + (x + 20) + '" cy="' + (y + 8) + '" rx="' + (40 + r() * 40) + '" ry="' + (10 + r() * 8) + '"/>';
    }
    $('#premier-plan').innerHTML = s;
  }
  let saisonIci = '';
  function mettreSaison(s) { if (s === saisonIci) return; saisonIci = s; document.body.dataset.saison = s; Meteo.changer(s); }

  /* ---------- Ce qui vole dans l'air : pétales, graines de pissenlit, feuilles, flocons ---------- */
  const Meteo = (() => {
    const c = $('#meteo'), x = c.getContext('2d'); let L = 0, H = 0, grains = [], genre = '', marche = 0;
    const TEINTES = { printemps: ['#ffd1e3', '#fff', '#ffe9f1'], ete: ['#fff', '#fffbe0'], automne: ['#e8843a', '#d55a2e', '#f2b53c', '#b9632a'], hiver: ['#fff', '#eef5ff'] };
    const taille = () => { const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0); };
    const nouveau = haut => { const t = TEINTES[genre]; return { x: Math.random() * L, y: haut ? -20 : Math.random() * H, r: 3 + Math.random() * 5, v: .25 + Math.random() * .6, p: Math.random() * 6.28, c: t[Math.floor(Math.random() * t.length)] }; };
    const semer = () => { const n = Math.round(Math.min(60, L * H / 26000) * (genre === 'hiver' ? 1.5 : genre === 'ete' ? .5 : 1)); grains = []; for (let i = 0; i < n; i++) grains.push(nouveau(false)); };
    function image(t) {
      marche = 0; x.clearRect(0, 0, L, H);
      if (calme.matches || document.hidden || !genre) return;
      for (const g of grains) {
        const b = Math.sin(t / 900 + g.p);
        g.y += g.v * (genre === 'automne' ? 1.5 : genre === 'hiver' ? 1.15 : genre === 'ete' ? .3 : .9); g.x += b * (genre === 'hiver' ? .5 : 1.1) + (genre === 'hiver' ? 0 : .35);
        if (g.y > H + 20 || g.x > L + 30) Object.assign(g, nouveau(true), genre === 'ete' ? { x: -20, y: Math.random() * H * .7 } : {});
        x.globalAlpha = .9; x.fillStyle = g.c;
        if (genre === 'hiver') { x.beginPath(); x.arc(g.x, g.y, g.r * .5, 0, 6.28); x.fill(); continue; }
        if (genre === 'ete') { x.globalAlpha = .75; x.strokeStyle = '#fff'; x.lineWidth = 1; x.beginPath(); x.moveTo(g.x, g.y); x.lineTo(g.x, g.y + g.r * 1.6); x.stroke(); x.beginPath(); x.arc(g.x, g.y, g.r * .55, 0, 6.28); x.fill(); continue; }
        x.save(); x.translate(g.x, g.y); x.rotate(b * 1.2 + g.p); x.beginPath();
        if (genre === 'automne') { x.moveTo(-g.r * 1.5, 0); x.quadraticCurveTo(0, -g.r * 1.4, g.r * 1.5, 0); x.quadraticCurveTo(0, g.r * 1.2, -g.r * 1.5, 0); } else x.ellipse(0, 0, g.r * .9, g.r * .5, 0, 0, 6.28);
        x.fill(); x.restore();
      }
      x.globalAlpha = 1; lancer();
    }
    const lancer = () => { if (!marche) marche = requestAnimationFrame(image); };
    addEventListener('resize', () => { taille(); semer(); });
    document.addEventListener('visibilitychange', lancer); if (calme.addEventListener) calme.addEventListener('change', lancer);
    taille();
    return { changer(s) { genre = s; semer(); lancer(); } };
  })();

  /* ---------- La fête de fin de mission : une pluie de pétales et de feuilles ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, H = 0;
    const TEINTES = { printemps: ['#ff9ec4', '#ffd447', '#8fd07a', '#fff', '#7cc8f2'], ete: ['#ffd447', '#e5483a', '#5fae45', '#fff', '#f08a24'], automne: ['#e8843a', '#d55a2e', '#f2b53c', '#8a5a36', '#fff1c9'], hiver: ['#fff', '#bfe6ff', '#f2c14e', '#e8f0ff', '#ff9ec4'] };
    function image() {
      marche = 0; x.clearRect(0, 0, L, H); if (!bouts.length) return;
      bouts = bouts.filter(b => b.y < H + 40 && b.vie > 0);
      for (const b of bouts) {
        b.vy += .16; b.vx *= .99; b.x += b.vx; b.y += b.vy; b.a += b.va; b.vie--;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f) { x.moveTo(-b.r, 0); x.quadraticCurveTo(0, -b.r, b.r, 0); x.quadraticCurveTo(0, b.r * .8, -b.r, 0); } else x.arc(0, 0, b.r * .5, 0, 6.28);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; }, lancer(n) {
      if (calme.matches) return;
      const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0);
      const t = TEINTES[saisonIci] || TEINTES.ete;
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: H * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 6 + Math.random() * 9, c: t[i % t.length], f: i % 4 !== 0, vie: 150 + Math.random() * 60 }); }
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
    tic() { note(1300, 0, .04, 'triangle', .07); },
    creuse() { souffle(0, .2, 500, .4); souffle(.16, .18, 700, .3); },
    plop() { note(300, 0, .14, 'sine', .16, 620); },
    eau() { souffle(0, 1.1, 2400, .12); for (let i = 0; i < 9; i++) note(900 + Math.random() * 900, .1 + i * .11, .07, 'sine', .05, 500); },
    soleil() { [659, 784, 988, 1175, 1319].forEach((f, i) => note(f, i * .09, .5, 'sine', .08)); },
    pousse() { [392, 440, 494, 523, 587, 659, 784].forEach((f, i) => note(f, i * .3, .34, 'triangle', .06)); },
    bzz() { for (let i = 0; i < 5; i++) note(190 + (i % 2) * 24, i * .08, .09, 'sawtooth', .035); },
    oups() { fautes++; note(392, 0, .16, 'sine', .12); note(330, .15, .26, 'sine', .12); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    tampon() { note(120, 0, .2, 'sine', .3, 50); souffle(0, .09, 900, .3); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); },
    piou() { const f = 2200 + Math.random() * 1200; note(f, 0, .09, 'sine', .035, f * 1.25); note(f * 1.1, .12, .08, 'sine', .03, f * .9); if (Math.random() < .5) note(f * 1.2, .24, .1, 'sine', .03, f * 1.4); }
  };
  let ambiance = 0;
  function oiseaux() { clearTimeout(ambiance); ambiance = setTimeout(() => { if (!memo.muet && ctx && !document.hidden && saisonIci !== 'hiver' && !parle()) sons.piou(); oiseaux(); }, 4000 + Math.random() * 7000); }

  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if (window.speechSynthesis) { chercherVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const parle = () => { try { return speechSynthesis.speaking; } catch (e) { return false; } };
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  /* debut() : la voix a commencé ; fin(dit) : appelé une seule fois, quand la phrase est finie (vrai) ou n'a pas pu être dite (faux). */
  let phrase = null;
  function dire(texte, debut, fin) {
    let clos = false; const clore = dit => { if (!clos) { clos = true; if (fin) fin(dit); } };
    if (memo.muet || !texte || !(window.speechSynthesis) || typeof window.SpeechSynthesisUtterance !== 'function') return clore(false);
    try {
      speechSynthesis.cancel();
      const u = new SpeechSynthesisUtterance(String(texte).replace(/\bpot A\b/g, 'pot a').replace(/…/g, ', ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = petit() ? .88 : .95; u.pitch = 1.1;
      u.onstart = () => { if (debut) debut(); }; u.onend = () => clore(true); u.onerror = () => clore(false);
      phrase = u;   // gardée en vie : sinon certains navigateurs perdent « onend » en route
      speechSynthesis.speak(u);
    } catch (e) { clore(false); }
  }

  /* ---------- Écrans ---------- */
  let minuteries = [], tour = 0;
  const plusTard = (f, ms) => { const m = setTimeout(f, ms); minuteries.push(m); return m; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; tour++; taire(); };
  /* Dire une phrase, puis continuer : quand la voix a fini (un enfant de 4 ans ne lit pas, on ne lui coupe pas la parole),
   * ou, sans voix (son coupé, pas de synthèse, voix en panne), après le temps qu'il faut à un grand pour la lire.
   * mini : le temps que l'image doit rester de toute façon. */
  function direPuis(texte, suite, mini) {
    const ici = tour, t0 = performance.now(), lire = Math.max(mini || 0, 1400 + texte.length * 50); let fait = false, parti = false;
    const va = () => { if (fait || ici !== tour) return; fait = true; suite(); }, dans = ms => plusTard(va, Math.max(0, ms - (performance.now() - t0)));
    dire(texte, () => { parti = true; }, dit => { if (dit) plusTard(va, Math.max(450, (mini || 0) - (performance.now() - t0))); else dans(lire); });
    plusTard(() => { if (!parti) dans(lire); }, 2500);          // la voix n'a jamais démarré
    dans(3000 + texte.length * 95);                             // elle n'a jamais dit qu'elle avait fini
  }
  // Une animation image par image : f reçoit l'avancement, de 0 à 1. Elle s'arrête d'elle-même si on quitte l'écran.
  function animer(duree, f, fin) {
    const ici = tour; let debut = 0;
    if (calme.matches) { f(1); if (fin) plusTard(fin, 60); return; }
    const pas = t => { if (ici !== tour) return; debut = debut || t; const k = Math.min(1, (t - debut) / duree); f(k); if (k < 1) requestAnimationFrame(pas); else if (fin) fin(); };
    requestAnimationFrame(pas);
  }
  const ICONES = {
    printemps: '<svg viewBox="0 0 40 40" aria-hidden="true"><g fill="#ff9ec4"><circle cx="20" cy="9" r="7"/><circle cx="31" cy="17" r="7"/><circle cx="27" cy="30" r="7"/><circle cx="13" cy="30" r="7"/><circle cx="9" cy="17" r="7"/></g><circle cx="20" cy="20" r="6.500" fill="#ffd447"/></svg>',
    ete: '<svg viewBox="0 0 40 40" aria-hidden="true"><g stroke="#ffb52e" stroke-width="3.600" stroke-linecap="round"><path d="M20 2v6M20 32v6M2 20h6M32 20h6M7 7l4.500 4.500M28.500 28.500 33 33M7 33l4.500-4.500M28.500 11.500 33 7"/></g><circle cx="20" cy="20" r="9.500" fill="#ffd447"/></svg>',
    automne: '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M20 38V24" stroke="#8a5a36" stroke-width="3" stroke-linecap="round"/><path d="M20 28Q8 30 8 22 0 20 5 13 0 6 9 6 10 0 20 0 30 0 31 6 40 6 35 13 40 20 32 22 32 30 20 28Z" fill="#e8843a"/><path d="M20 26V6M20 18l-8-6M20 18l8-6" stroke="#b9531f" stroke-width="2" fill="none" stroke-linecap="round"/></svg>',
    hiver: '<svg viewBox="0 0 40 40" aria-hidden="true"><g stroke="#6fb4e8" stroke-width="3.200" stroke-linecap="round" fill="none"><path d="M20 3v34M5.300 11.500l29.400 17M5.300 28.500l29.400-17"/><path d="M15 6l5 5 5-5M15 34l5-5 5 5"/></g></svg>',
    pousse: '<svg viewBox="0 0 60 60" class="germe" aria-hidden="true"><path d="M30 54V30" stroke="#3f8a3a" stroke-width="5" stroke-linecap="round"/><path d="M30 34C16 34 8 26 6 14q18-2 24 20zM30 30c12 0 20-8 22-18q-16-2-22 18z" fill="#6fbb52"/></svg>',
    paquet: '<svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e8743b" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3f78c4" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fbf3e0" stroke="#2d3b24" stroke-width="3"/><path d="M40 28l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2c14e" stroke="#2d3b24" stroke-width="2.400" stroke-linejoin="round"/><path d="M24 78h32" stroke="#2d3b24" stroke-width="3" stroke-linecap="round"/></svg>'
  };

  /* Quand un écran ou la fiche de fin vient d'apparaître, les touchers encore en route (double toucher, doigt qui traîne)
   * ne doivent pas choisir à la place de l'enfant : on les ignore un court instant. Après une erreur aussi : marteler
   * l'écran ne fait pas gagner, et l'aide a le temps d'être vue. */
  let garde = 0, gel = 0;
  document.addEventListener('click', e => {
    const t = performance.now();
    if (t < garde || (t < gel && e.target.closest && e.target.closest('#scene'))) { e.stopPropagation(); e.preventDefault(); }
  }, true);
  const proteger = ms => { garde = performance.now() + (ms || 450); };
  const ditJardin = () => cueillies().length ? 'Choisis un carré du potager.' : 'Bienvenue au potager ! Touche le premier carré de terre.';
  function montrer(ecran) {
    toutArreter(); proteger();
    document.body.dataset.ecran = ecran;
    ['accueil', 'jardin', 'jeu'].forEach(e => { $('#' + e).hidden = e !== ecran; });
    $('#btn-jardin').hidden = ecran === 'accueil'; $('#btn-panier').hidden = ecran === 'accueil'; $('#reecouter').hidden = ecran !== 'jardin' || !ecoute() || !window.speechSynthesis;
    $('#btn-jardin span').textContent = ecran === 'jardin' ? 'Accueil' : 'Jardin';
    $('#btn-jardin').setAttribute('aria-label', ecran === 'jardin' ? 'Retour à l’accueil' : 'Retour au jardin');
    if (ecran !== 'jeu') $('#barre-centre').innerHTML = '';
    majPanier();
  }
  const majPanier = () => { $('#compte-panier').textContent = cueillies().length + '/' + recoltes().length; };

  /* Accueil : dans la vitrine, une plante pousse sous nos yeux, de la graine au fruit */
  function accueil() {
    const liste = ['tomate', 'tournesol', 'radis', 'citrouille', 'tulipe', 'haricot']; let i = Math.floor(Math.random() * liste.length), debut = 0, dernier = 0;
    const v = $('#vedette'); v.innerHTML = '<div class="vedette-rond"><div class="vedette-plante" id="vedette-plante"></div></div>';
    const cadre = $('#vedette-plante');
    if (calme.matches) { cadre.innerHTML = D.pousse('tomate', 1); return; }
    const pas = t => {
      requestAnimationFrame(pas);
      if (document.body.dataset.ecran !== 'accueil' || document.hidden || t - dernier < 40) return;
      dernier = t; debut = debut || t;
      let k = (t - debut) / 6500; if (k > 1.3) { debut = t; i++; k = 0; }
      cadre.innerHTML = D.pousse(liste[i % liste.length], Math.min(1, k));
    };
    requestAnimationFrame(pas);
  }

  /* Le jardin : quatre saisons, deux ou trois carrés de terre par saison */
  function jardin() {
    montrer('jardin');
    document.body.dataset.marche = marche;
    $('#marches').innerHTML = ETAPES.map((e, i) => '<button type="button" class="marche' + (finie(i) ? ' faite' : '') + (i === marche ? ' ici' : '') + '" data-m="' + i + '" aria-pressed="' + (i === marche) + '" aria-label="' + nomEtape(i) + '">' + (i || '★') + '</button>').join('');
    const prochaine = prochaineMission();
    $('#saisons').innerHTML = P.SAISONS.map(s => {
      const ms = missions().filter(m => m.saison === s.id), complete = ms.every(estFait);
      return '<section class="saison s-' + s.id + (complete ? ' finie' : '') + '" data-saison="' + s.id + '"><header>' + ICONES[s.id] + '<h3>' + s.nom + '</h3>' + (complete ? '<span class="ruban">' + COCHE + '</span>' : '') + '</header><div class="carres n' + ms.length + '">' +
        ms.map(m => '<button type="button" class="carre' + (estFait(m) ? ' fait' : '') + (m === prochaine ? ' prochain' : '') + '" data-id="' + m.id + '" aria-label="' + m.titre + (estFait(m) ? ' (réussi)' : '') + '">' +
          '<span class="terre">' + (estFait(m) ? D.d(m.recolte) + '<i class="ok">' + COCHE + '</i>' : ICONES.pousse + '<i class="etiquette">' + D.d(m.recolte) + '</i>') + '</span><span class="carre-titre">' + nb(m.titre) + '</span></button>').join('') + '</div></section>';
    }).join('');
    $$('#saisons .saison').forEach(sec => { const va = () => mettreSaison(sec.dataset.saison); sec.addEventListener('pointerenter', va); sec.addEventListener('focusin', va); });
    $$('#saisons .carre').forEach(b => { b.onclick = () => { audio(); sons.clic(); lancer(missions().find(m => m.id === b.dataset.id)); }; });
    if (prochaine) mettreSaison(prochaine.saison);
    if (ecoute()) dire(ditJardin());
  }

  /* ---------- Outils de jeu ---------- */
  let M = null, scene = null;
  function consigne(texte, image, muet, voix) {   // voix : ce qu'on dit en plus jusqu'à l'étape 2, pour qui ne lit pas encore les étiquettes
    $('#consigne-txt').textContent = nb(texte); $('#consigne-img').innerHTML = image || ''; $('#consigne-img').hidden = !image;
    const c = $('#consigne'); c.classList.remove('saute'); void c.offsetWidth; c.classList.add('saute');
    c.dataset.texte = voix && ecoute() ? texte + ' ' + voix : texte; if (!muet) dire(c.dataset.texte);
  }
  function enumere(l, lien) { return maj(l.slice(0, -1).join(', ') + ' ' + lien + ' ' + l[l.length - 1]) + (lien === 'ou' ? ' ?' : '.');
  }
  function info(texte, classe, muet, puis, mini) { // une bulle d'aide ou d'explication, en bas de la scène ; puis() : la suite, une fois la bulle dite
    const b = $('#bulle');
    b.className = 'bulle-info ' + (classe || ''); b.textContent = nb(texte); void b.offsetWidth; b.classList.add('visible');
    if (puis) direPuis(texte, puis, mini); else if (!muet) dire(texte);
  }
  const cacherInfo = () => { $('#bulle').classList.remove('visible'); };
  const secouer = e => { gel = performance.now() + 600; e.classList.remove('faux'); void e.offsetWidth; e.classList.add('faux'); plusTard(() => e.classList.remove('faux'), 600); };
  // Faire glisser un élément vers une cible (au doigt ou à la souris).
  function glissable(elm, opt) {
    let depart = null, bouge = false, survol = null;
    const sous = (x, y) => document.elementsFromPoint(x, y).find(e => e !== elm && e.matches && e.matches(opt.cibles) && !e.disabled);
    elm.addEventListener('pointerdown', e => {
      if (elm.classList.contains('fixe') || elm.disabled || (e.button && e.button !== 0)) return;
      depart = { x: e.clientX, y: e.clientY }; bouge = false; try { elm.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } audio();
    });
    elm.addEventListener('pointermove', e => {
      if (!depart) return; const dx = e.clientX - depart.x, dy = e.clientY - depart.y;
      if (!bouge && Math.hypot(dx, dy) > 8) { bouge = true; elm.classList.add('porte'); }
      if (!bouge) return;
      elm.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.06)';
      const c = sous(e.clientX, e.clientY); if (c !== survol) { if (survol) survol.classList.remove('survol'); survol = c || null; if (survol) survol.classList.add('survol'); }
    });
    const fin = e => {
      if (!depart) return; depart = null; if (survol) survol.classList.remove('survol'); survol = null;
      if (!bouge) return;
      elm.dataset.glisse = '1'; setTimeout(() => { delete elm.dataset.glisse; }, 60);   // le clic qui suit un glisser ne compte pas
      const c = e.type === 'pointerup' ? sous(e.clientX, e.clientY) : null;
      const garde = c && opt.surDepot(c);
      elm.classList.remove('porte'); if (!garde) elm.style.transform = '';
    };
    elm.addEventListener('pointerup', fin); elm.addEventListener('pointercancel', fin);
  }
  const versCentre = (elm, cible, echelle) => { elm.style.transform = ''; const a = elm.getBoundingClientRect(), b = cible.getBoundingClientRect(); elm.style.transform = 'translate(' + (b.left + b.width / 2 - a.left - a.width / 2) + 'px,' + (b.top + b.height / 2 - a.top - a.height / 2) + 'px) scale(' + (echelle || 1) + ')'; };
  const gros = (id, texte) => '<button type="button" class="gros" id="' + id + '">' + texte + FLECHE + '</button>';

  const GESTES = window.GestesPotager({ $, $$, D, P, sons, info, cacherInfo, consigne, secouer, plusTard, gros, nb, dire, maj, leDe, nomDe, audio, calme, pousse: ICONES.pousse, scene: () => scene });

  function lancer(m) {
    M = m; mettreSaison(m.debut || m.saison); montrer('jeu');
    $('#scene').innerHTML = '<div class="plateau"><div class="table" id="table"></div></div><p class="bulle-info" id="bulle" role="status"></p>'; scene = $('#table');
    const s = P.SAISONS.find(z => z.id === m.saison);
    fautes = 0;
    const SEULE = { pousse: jeuPousse, experience: jeuExperience, calendrier: jeuCalendrier, butinage: jeuButinage, cueillette: jeuCueillette, trouve: jeuTrouve, comparer: jeuComparer, semis: GESTES.semis, arrosage: GESTES.arrosage, cordeau: GESTES.cordeau, mesure: GESTES.mesure };
    const phases = SEULE[m.type] ? [SEULE[m.type]] : [m.planche && jeuPlanche, m.objets && jeuTri, m.rotation && jeuRotation, m.manches && jeuAmis, m.cartes && jeuOrdre, m.problemes && jeuCalculs, m.quiz && jeuQuiz].concat((m.plans || []).map(p => (z, fin) => jeuPlan(p, fin)))
      .concat((m.coches || []).map(c => (z, fin) => jeuCoche(c, fin))).filter(Boolean);
    let i = 0;
    const suite = () => {
      if (i >= phases.length) { terminer(m); return; }
      $('#barre-centre').innerHTML = '<span class="pastille s-' + s.id + '">' + ICONES[s.id] + '<b>' + nb(m.titre) + '</b></span>' + (phases.length > 1 ? '<span class="points">' + phases.map((z, j) => '<i class="' + (j === i ? 'ici' : j < i ? 'fait' : '') + '"></i>').join('') + '</span>' : '');
      scene.className = 'table'; scene.innerHTML = ''; cacherInfo(); $('#scene').classList.remove('sans-bulle'); proteger(300);
      phases[i++](m, suite);
    };
    suite();
  }

  /* ---------- 4 ans : semer, arroser, donner du soleil, voir pousser ---------- */
  function jeuPousse(m, fin) {
    const xTrou = m.plante === 'citrouille' ? 46 : 100, bulbe = m.semence === 'bulbe', o = { vide: true };
    let t = 0, etape = 'trou', i = 0, occupe = false, erreurs = 0;
    scene.classList.add('sc-pousse'); $('#scene').classList.add('sans-bulle');   // ici tout se dit dans la consigne : la place de la bulle revient au jardin
    scene.innerHTML = '<div class="bac" id="bac" style="--x:' + xTrou / 2 + '%"><i class="soleil-bac">' + D.d('soleil') + '</i><i class="nuage-bac"></i><div class="bac-plante" id="bac-plante"></div>' +
      '<i class="arrosoir-bac">' + D.d('arrosoir') + '</i><i class="pluie"></i><i class="semence-bac">' + D.d(bulbe ? 'bulbe' : 'graine') + '</i><i class="neige-bac"></i>' +
      '<div class="besoin" id="besoin" hidden></div><button type="button" class="bac-action" id="bac-action" style="--x:' + xTrou / 2 + '%" aria-label="Faire un trou dans la terre"><i class="doigt"></i></button></div>' +
      '<div class="outils">' + [[m.semence, bulbe ? 'Le bulbe' : 'Les graines', 'graine'], ['arrosoir', 'L’arrosoir', 'eau'], ['soleil', 'Le soleil', 'soleil']].map(z =>
        '<button type="button" class="outil" data-o="' + z[2] + '" aria-label="' + z[1] + '"><span class="outil-img">' + D.d(z[0]) + '</span><span class="outil-nom">' + z[1] + '</span></button>').join('') + '</div>';
    const bac = $('#bac'), vue = $('#bac-plante'), action = $('#bac-action'), besoin = $('#besoin');
    const dessiner = () => { vue.innerHTML = D.pousse(m.plante, t, o); };
    const appel = quoi => { $$('.outil', scene).forEach(b => b.classList.toggle('appel', b.dataset.o === quoi)); };
    const demande = g => g === 'eau' ? 'Elle a soif : arrose-la avec l’arrosoir !' : 'Elle a besoin de lumière : touche le soleil !';
    const montrerBesoin = g => { besoin.hidden = !g; if (g) { besoin.innerHTML = D.d(g === 'eau' ? 'goutte' : 'soleil'); besoin.classList.remove('pop'); void besoin.offsetWidth; besoin.classList.add('pop'); } };
    function attendre(texteAvant) {            // on en est à l'étape i : on dit ce qu'on vient de voir, puis ce que la plante demande
      const e = m.etapes[i];
      erreurs = 0; appel('');
      if (!e) { etape = 'cueillir'; montrerBesoin(''); action.hidden = false; action.classList.add('cueille'); action.setAttribute('aria-label', 'Récolter'); consigne((texteAvant ? texteAvant + ' ' : '') + m.cueillir, D.d(m.recolte)); occupe = false; return; }
      if (e.geste === 'dodo') {                // l'hiver : rien à faire, on attend sous la neige
        montrerBesoin(''); mettreSaison(e.saison); o.neige = true; o.mouille = false; bac.classList.add('neige'); bac.classList.remove('soleil'); dessiner(); consigne((texteAvant ? texteAvant + ' ' : '') + e.dit, D.d('flocon'), true);
        direPuis((texteAvant ? texteAvant + ' ' : '') + e.dit, () => { t = e.t; o.neige = false; bac.classList.remove('neige'); i++; if (m.etapes[i] && m.etapes[i].saison) mettreSaison(m.etapes[i].saison); dessiner(); attendre(''); }, 6000);
        return;
      }
      etape = 'soin'; occupe = false; montrerBesoin(e.geste);
      consigne((texteAvant ? texteAvant + ' ' : '') + (i === 0 ? (bulbe ? 'Le bulbe a soif : arrose-le avec l’arrosoir !' : 'La graine a soif : arrose-la avec l’arrosoir !') : demande(e.geste)), D.d(e.geste === 'eau' ? 'arrosoir' : 'soleil'));
    }
    function soigner(g) {
      const e = m.etapes[i];
      occupe = true; appel(''); montrerBesoin('');
      if (e.saison) mettreSaison(e.saison);
      if (g === 'eau') { sons.eau(); bac.classList.add('arrose'); bac.classList.remove('soleil'); plusTard(() => { o.mouille = true; dessiner(); }, 600); plusTard(() => bac.classList.remove('arrose'), 1900); }
      else { sons.soleil(); bac.classList.add('soleil'); o.mouille = false; }
      plusTard(() => {
        const t0 = t; sons.pousse();
        animer(2600, k => { t = t0 + (e.t - t0) * (k * k * (3 - 2 * k)); dessiner(); }, () => { i++; attendre(e.dit); });
      }, g === 'eau' ? 1300 : 700);
    }
    $$('.outil', scene).forEach(b => {
      b.onclick = () => {
        if (occupe) return; audio(); const q = b.dataset.o;
        if (etape === 'trou') { sons.oups(); secouer(b); consigne('D’abord, il faut un petit trou : touche la terre.'); return; }
        if (etape === 'graine') {
          if (q !== 'graine') { sons.oups(); secouer(b); appel('graine'); consigne('Pas encore ! D’abord, ' + (bulbe ? 'le bulbe' : 'la graine') + ' : touche ' + (bulbe ? 'le bulbe.' : 'le sachet de graines.'), D.d(m.semence)); return; }
          occupe = true; appel(''); sons.pose(); bac.classList.add('seme');
          plusTard(() => { sons.plop(); o.vide = false; t = bulbe ? 0 : .02; dessiner(); }, 650);
          plusTard(() => { bac.classList.remove('seme'); o.trou = null; sons.creuse(); dessiner(); attendre(bulbe ? 'Le bulbe est bien au chaud dans la terre.' : 'La graine est bien au chaud dans la terre.'); }, 1500);
          return;
        }
        if (etape !== 'soin') { sons.oups(); secouer(b); return; }
        const e = m.etapes[i];
        if (q === e.geste) { soigner(q); return; }
        erreurs++; sons.oups(); secouer(b); appel(e.geste);
        consigne(q === 'graine' ? (bulbe ? 'Le bulbe est déjà planté. ' : 'La graine est déjà semée. ') + 'Regarde la bulle : ' + (e.geste === 'eau' ? 'la plante veut de l’eau.' : 'la plante veut du soleil.')
          : e.geste === 'eau' ? 'Pas maintenant. Regarde la bulle : la plante veut de l’eau.' : 'Pas maintenant. Regarde la bulle : la plante veut du soleil.', D.d(e.geste === 'eau' ? 'goutte' : 'soleil'));
      };
    });
    action.onclick = () => {
      if (occupe) return; audio();
      if (etape === 'trou') {
        sons.creuse(); o.trou = xTrou; dessiner(); etape = 'graine'; action.hidden = true; appel('graine');
        consigne('Mets ' + m.graine + ' dans le trou : touche ' + (bulbe ? 'le bulbe.' : 'le sachet de graines.'), D.d(m.semence));
      } else if (etape === 'cueillir') {
        occupe = true; action.hidden = true; sons.plop(); bac.insertAdjacentHTML('beforeend', '<div class="trophee">' + D.d(m.recolte) + '</div>'); plusTard(() => sons.bon(), 350); plusTard(fin, 1700);
      }
    };
    dessiner();
    consigne('Fais un petit trou : touche la terre.', D.d(m.recolte));
  }

  /* ---------- Remettre les images dans l'ordre (la vie d'une plante, les saisons du pommier, le compost) ---------- */
  function imageDe(c) { return c.img[0] === 'plante' ? D.pousse(c.img[1], c.img[2]) : c.img[0] === 'pommier' ? D.svg(D.pommier(c.img[1]), '0 0 200 260', 'dessin') : D.d(c.img[1]); }
  function jeuOrdre(m, fin) {
    const n = m.cartes.length; let ordre = melange(m.cartes.map((c, i) => i)), prochain = 0, erreurs = 0;
    while (ordre.every((v, i) => v === i)) ordre = melange(ordre);
    scene.classList.add('sc-ordre', 'n' + n); if (m.cartes[0].img[0] === 'dessin') scene.classList.add('vignettes-carrees');
    scene.innerHTML = '<div class="rail" id="rail">' + m.cartes.map((c, i) => '<div class="case" data-i="' + i + '"><b>' + (i + 1) + '</b></div>' + (i < n - 1 ? '<i class="fleche-rail">' + FLECHE + '</i>' : '')).join('') + '</div>' +
      '<div class="tas" id="tas">' + ordre.map(i => '<button type="button" class="carte-ordre" data-i="' + i + '" aria-label="Image : ' + m.cartes[i].nom + '"><span class="carte-img">' + imageDe(m.cartes[i]) + '</span><span class="carte-nom">' + nb(maj(m.cartes[i].nom)) + '</span></button>').join('') + '</div>';
    consigne(m.consigne, null, false, enumere(ordre.map(i => m.cartes[i].nom), 'et'));
    $$('.carte-ordre', scene).forEach(b => {
      b.onclick = () => {
        if (b.classList.contains('posee')) return; audio();
        const i = +b.dataset.i, c = m.cartes[i];
        if (i === prochain) {
          const a = b.getBoundingClientRect(), place = $('.case[data-i="' + i + '"]', scene);
          $$('.carte-ordre', scene).forEach(z => z.classList.remove('aide'));
          place.appendChild(b); b.classList.add('posee'); b.disabled = true; place.classList.add('pleine'); sons.pose(); cacherInfo();
          if (!calme.matches) { const z = b.getBoundingClientRect(); b.animate([{ transform: 'translate(' + (a.left - z.left) + 'px,' + (a.top - z.top) + 'px)' }, { transform: 'none' }], { duration: 380, easing: 'cubic-bezier(.2,1.2,.4,1)' }); }
          prochain++; erreurs = 0;
          if (prochain === n) { const t = c.dit || m.complet || 'Bravo ! Tout est dans l’ordre.'; $('#rail').classList.add('complete'); sons.bon(); consigne(t, null, true); direPuis(t, fin, 2200); }
          else if (c.dit) consigne(c.dit); else dire(maj(c.nom) + ' !');
          return;
        }
        erreurs++; sons.oups(); secouer(b);
        info(m.aides ? 'Pas encore. ' + m.aides[prochain] : prochain === 0 ? 'Pas encore. Cherche le tout début.' : 'Pas encore. Cherche ce qui vient juste après : ' + m.cartes[prochain - 1].nom + '.', 'aide-txt');
        if (erreurs >= 2) $('.carte-ordre[data-i="' + prochain + '"]', scene).classList.add('aide');
      };
    });
  }

  /* ---------- Trier dans les bons paniers ---------- */
  function jeuTri(m, fin) {
    const objets = melange(m.objets), bacs = P.BACS[m.bacs]; let i = -1, erreurs = 0, occupe = false;
    scene.classList.add('sc-tri', 'n' + bacs.length);
    scene.innerHTML = '<div class="zone-objet"><div class="file">' + objets.map(() => '<i></i>').join('') + '</div><div class="objet" id="objet"></div></div>' +
      '<div class="bacs">' + bacs.map(b => '<button type="button" class="bac-tri" data-b="' + b.id + '"><span class="bac-img">' + D.d(b.id) + '</span><span class="bac-nom">' + nb(b.nom) + '</span><span class="bac-dedans"></span></button>').join('') + '</div>';
    const carte = $('#objet');
    const question = o => o.q || m.question.replace('{le}', leDe(o.id)).replace('{Le}', maj(leDe(o.id)));
    function suivant() {
      i++; erreurs = 0; occupe = false;
      $$('.file i', scene).forEach((p, j) => { p.className = j < i ? 'fait' : j === i ? 'ici' : ''; });
      $$('.bac-tri', scene).forEach(b => b.classList.remove('aide'));
      if (i >= objets.length) { carte.hidden = true; plusTard(fin, petit() ? 700 : 2600); return; }
      const o = objets[i];
      carte.style.transform = ''; carte.className = 'objet arrive'; carte.dataset.id = o.id; carte.innerHTML = '<span class="objet-img">' + D.d(o.id) + '</span><b>' + nb(nomDe(o.id)) + '</b>';
      consigne(question(o), D.d(o.id), !petit() && i > 0 && parle(), m.bacs === 'cuisine' || (!petit() && i) ? '' : enumere(bacs.map(b => b.nom.charAt(0).toLowerCase() + b.nom.slice(1)), 'ou'));   // à 7 ans, on laisse la voix finir l'explication d'avant
    }
    function repondre(b) {
      if (occupe || i >= objets.length) return false; const o = objets[i];
      if (b.dataset.b === o.bac) {
        occupe = true; sons.bon(); b.classList.remove('aide'); b.classList.add('juste'); carte.classList.remove('arrive'); carte.classList.add('range'); versCentre(carte, $('.bac-img', b), .25);
        plusTard(() => { b.classList.remove('juste'); $('.bac-dedans', b).insertAdjacentHTML('beforeend', '<i>' + D.d(o.id) + '</i>'); sons.pose(); }, 420);
        // à 4 ans, la phrase est dite jusqu'au bout avant l'objet suivant ; à 7 ans, on enchaîne (la phrase reste écrite)
        if (petit()) info(o.dit, 'ok', false, suivant, 2200); else { info(o.dit, 'ok'); plusTard(suivant, 1500); }
        return true;
      }
      erreurs++; sons.oups(); secouer(b);
      info(o.aide || P.AIDES_BACS[b.dataset.b].replace('{le}', leDe(o.id)), 'aide-txt');
      if (erreurs >= (bacs.length > 2 ? 2 : 1)) $('.bac-tri[data-b="' + o.bac + '"]', scene).classList.add('aide');
      return false;
    }
    $$('.bac-tri', scene).forEach(b => { b.onclick = () => { audio(); repondre(b); }; });
    glissable(carte, { cibles: '.bac-tri', surDepot: repondre });
    suivant();
  }

  /* ---------- Qui vient aider ? (les amis du jardin) ---------- */
  function jeuAmis(m, fin) {
    let k = -1;
    scene.classList.add('sc-tri', 'sc-amis', 'n3');
    function manche() {
      k++; if (k >= m.manches.length) { fin(); return; }
      const q = m.manches[k], options = melange([q.bon].concat(q.autres)); let erreurs = 0, fini = false;
      scene.innerHTML = '<div class="zone-objet"><div class="file">' + m.manches.map((z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div><div class="objet scene-carte arrive" id="scene-carte"><span class="objet-img">' + D.d(q.scene) + '</span></div></div>' +
        '<div class="bacs">' + options.map(a => '<button type="button" class="bac-tri ami" data-a="' + a + '"><span class="bac-img">' + D.d(a) + '</span><span class="bac-nom">' + nb(nomDe(a)) + '</span></button>').join('') + '</div>';
      consigne(q.q, D.d(q.scene), false, enumere(options.map(leDe), 'ou'));
      const repondre = b => {
        if (fini || b.disabled) return false;
        if (b.dataset.a === q.bon) {
          fini = true; sons.bon(); if (q.bon === 'abeille') plusTard(sons.bzz, 300);
          b.classList.remove('aide'); b.classList.add('juste'); $$('.ami', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); });
          const img = $('.bac-img', b); img.classList.add('vole'); versCentre(img, $('#scene-carte'), 1.1); $('#scene-carte').classList.add('sauvee');
          info(q.bravo, 'ok', false, manche, 2800);
          return true;
        }
        erreurs++; sons.oups(); secouer(b); plusTard(() => { b.classList.add('eteinte'); b.disabled = true; }, 500);
        info(P.AIDES_BETES[b.dataset.a] + ' Cherche une autre petite bête.', 'aide-txt');
        if (erreurs >= 2) $('.ami[data-a="' + q.bon + '"]', scene).classList.add('aide');
        return false;
      };
      $$('.ami', scene).forEach(b => {
        b.onclick = () => { if (b.dataset.glisse) return; audio(); repondre(b); };
        glissable(b, { cibles: '#scene-carte', surDepot: () => { b.style.transform = ''; b.classList.remove('porte'); repondre(b); return false; } });
      });
    }
    manche();
  }

  /* ---------- 7 ans : la planche de botanique, six parties à retrouver sur la plante ---------- */
  function jeuPlanche(m, fin) {
    let k = 0;
    scene.classList.add('sc-planche');
    scene.innerHTML = '<div class="planche-dessin">' + D.svg(D.planteEntiere(), '0 0 200 260', 'dessin') +
      P.PARTIES.map((p, i) => '<button type="button" class="point ' + (p.x < 100 ? 'g' : 'd') + '" data-id="' + p.id + '" style="left:' + p.x / 2 + '%;top:' + p.y / 2.6 + '%" aria-label="Point ' + (i + 1) + '"><b>?</b></button>').join('') + '</div>' +
      '<div class="planche-note"><h3>Planche de botanique</h3><ul id="planche-liste">' + P.PARTIES.map(p => '<li data-id="' + p.id + '"><span class="mini">' + D.d(p.id) + '</span>' + maj(p.nom) + '</li>').join('') + '</ul><p id="planche-role"></p></div>';
    const demander = avant => { const p = P.PARTIES[k]; $$('#planche-liste li', scene).forEach((li, j) => li.classList.toggle('ici', j === k)); consigne((avant ? avant + ' ' : '') + 'Où est ' + p.nom + ' ? Touche le bon point sur le dessin.', D.d(p.id)); };
    $$('.point', scene).forEach(b => {
      b.onclick = () => {
        if (b.classList.contains('trouve')) return; audio(); const p = P.PARTIES[k];
        if (b.dataset.id === p.id) {
          sons.bon(); b.classList.add('trouve'); b.disabled = true; b.innerHTML = '<b>' + maj(p.nom.replace(/^l[ea] /, '')) + '</b>'; b.setAttribute('aria-label', maj(p.nom)); cacherInfo();
          $('#planche-liste li[data-id="' + p.id + '"]', scene).classList.add('fait'); $('#planche-role').textContent = nb(p.role);
          k++;
          if (k >= P.PARTIES.length) { $$('#planche-liste li', scene).forEach(z => z.classList.remove('ici')); consigne(p.role + ' La planche est complète !', D.d(p.id)); $('.planche-note', scene).insertAdjacentHTML('beforeend', gros('suite-planche', 'Continuer')); $('#suite-planche').onclick = () => { sons.clic(); fin(); }; $('#suite-planche').focus(); }
          else demander(p.role);
          return;
        }
        sons.oups(); secouer(b);
        info('Ça, c’est ' + P.PARTIES.find(z => z.id === b.dataset.id).nom + '. Cherche ' + p.nom + '. ' + p.role, 'aide-txt');
      };
    });
    demander('Voici un pied de tomate, avec ses racines.');
  }

  /* ---------- 7 ans : les expériences. Deux pots pareils, on change une seule chose, on observe ---------- */
  function vuePot(x, etat, k) {                      // k : l'avancement de l'expérience, de 0 (jour 1) à 1 (jour 10)
    const o = { pot: true, mouille: !!etat.eau }, graine = x.depart === 'graine';
    if (etat.eau && etat.lumiere && etat.chaleur) return D.pousse('haricot', graine ? .02 + .5 * k : .42 + .36 * k, o);
    if (!etat.chaleur) return D.pousse('haricot', graine ? .02 : .42 + .02 * k, o);
    if (!etat.eau) { o.soif = graine ? 0 : Math.pow(k, .8); return D.pousse('haricot', graine ? .02 : .42 + .05 * k, o); }
    o.pale = k; return D.pousse('haricot', graine ? .02 + .42 * k : .42 + .24 * k, o);
  }
  function jeuExperience(m, fin) {
    const x = P.EXPERIENCES[m.exp], tous = { eau: 1, lumiere: 1, chaleur: 1 }, etat = { eau: 1, lumiere: 1, chaleur: 1 }, F = P.FACTEURS, IC = { eau: 'arrosoir', lumiere: 'soleil', chaleur: 'thermometre' };
    let phase = 'reglage', prevu = '';
    const quoi = x.depart === 'graine' ? 'à la graine du pot B' : 'à la plante du pot B';
    scene.classList.add('sc-exp');
    const reglage = (f, fixe) => fixe ? '<span class="reglage" data-f="' + f + '"><i>' + D.d(IC[f]) + '</i><b>' + maj(F[f].avec) + '</b></span>'
      : '<button type="button" class="reglage" data-f="' + f + '" aria-pressed="true"><i>' + D.d(IC[f]) + '</i><b>' + maj(F[f].avec) + '</b></button>';
    scene.innerHTML = '<div class="pots">' +
      '<div class="pot temoin" id="potA"><h3>Pot A</h3><div class="pot-vue"></div><div class="reglages">' + Object.keys(F).map(f => reglage(f, true)).join('') + '</div></div>' +
      '<div class="pot" id="potB"><h3>Pot B</h3><div class="pot-vue"></div><div class="reglages">' + Object.keys(F).map(f => reglage(f, false)).join('') + '</div></div></div>' +
      '<div class="exp-panneau" id="exp-panneau"><p class="jour" id="jour">Jour 1</p>' + gros('exp-go', 'Lancer l’expérience') + '</div>';
    const A = $('#potA .pot-vue'), B = $('#potB .pot-vue'), panneau = $('#exp-panneau');
    const dessiner = k => { A.innerHTML = vuePot(x, tous, k); B.innerHTML = vuePot(x, etat, k); B.classList.toggle('noir', !etat.lumiere); B.classList.toggle('froid', !etat.chaleur); B.classList.toggle('sec', !etat.eau); };
    $$('button.reglage', scene).forEach(b => {
      b.onclick = () => {
        if (phase !== 'reglage') return; audio(); sons.pose(); const f = b.dataset.f;
        etat[f] = etat[f] ? 0 : 1; b.setAttribute('aria-pressed', etat[f] ? 'true' : 'false'); $('b', b).textContent = maj(etat[f] ? F[f].avec : F[f].sans); cacherInfo(); dessiner(0);
      };
    });
    $('#exp-go').onclick = () => {
      if (phase !== 'reglage') return; audio();
      const j = P.jugeExperience(x, etat);
      if (!j.ok) { sons.oups(); secouer($('#exp-go')); info(P.aideExperience(x, j), 'aide-txt'); return; }
      // Le bon réglage est trouvé. Avant de lancer, on prévoit : c'est la démarche du scientifique (hypothèse, expérience, observation).
      phase = 'prevision'; sons.clic(); cacherInfo(); $('#exp-go').hidden = true; $$('button.reglage', scene).forEach(b => { b.disabled = true; });
      const choix = melange(x.obs);
      consigne('Bien réglé ! Avant de lancer : à ton avis, que va-t-il arriver ' + quoi + ' ?', D.d(IC[x.facteur]), false, choix.map(o => o.prevu).join(' '));
      panneau.insertAdjacentHTML('beforeend', '<div class="obs" id="prevoir">' + choix.map(o => '<button type="button" class="obs-choix" data-id="' + o.id + '">' + nb(o.prevu) + '</button>').join('') + '</div>');
      $$('#prevoir .obs-choix', scene).forEach(b => { b.onclick = () => { if (phase !== 'prevision') return; audio(); sons.clic(); prevu = b.dataset.id; $('#prevoir').remove(); pousser(); }; });
    };
    function pousser() {
      phase = 'pousse'; proteger(300);
      consigne('C’est parti ! Les jours passent… Observe bien les deux pots.');
      let jour = 1;
      animer(8000, k => { dessiner(k); const n = Math.min(10, 1 + Math.floor(k * 10)); if (n !== jour) { jour = n; sons.tic(); } $('#jour').textContent = 'Jour ' + jour; }, observer);
    }
    function observer() {
      phase = 'observation'; $('#jour').textContent = 'Jour 10'; proteger(300);
      const choix = melange(x.obs);
      consigne('Dix jours ont passé. Qu’est-il arrivé ' + quoi + ' ?', null, false, choix.map(o => o.txt).join(' '));
      panneau.insertAdjacentHTML('beforeend', '<div class="obs">' + choix.map(o => '<button type="button" class="obs-choix" data-id="' + o.id + '">' + nb(o.txt) + '</button>').join('') + '</div>');
      $$('.obs-choix', scene).forEach(b => {
        b.onclick = () => {
          if (phase !== 'observation') return; audio();
          if (b.dataset.id === x.bon) {
            const verdict = prevu === x.bon ? 'Tu l’avais prévu !' : 'Ce n’est pas ce que tu avais prévu : voilà à quoi sert une expérience !';
            phase = 'fin'; sons.bon(); b.classList.add('juste'); $$('.obs-choix', scene).forEach(z => { z.disabled = true; if (z !== b) z.hidden = true; });
            consigne(x.conclusion, null, true); info(verdict, 'ok', true); dire(verdict + ' ' + x.conclusion);
            panneau.insertAdjacentHTML('beforeend', gros('exp-suite', 'Continuer')); $('#exp-suite').onclick = () => { sons.clic(); fin(); }; $('#exp-suite').focus();
          } else { sons.oups(); secouer(b); plusTard(() => { b.disabled = true; b.classList.add('eteinte'); }, 500); info('Regarde encore le pot B, et compare-le avec le pot A.', 'aide-txt'); }
        };
      });
    }
    dessiner(0);
    consigne(x.question + ' Pour le savoir, change une seule chose pour le pot B, puis lance l’expérience.', D.d(IC[x.facteur]));
  }

  /* ---------- 7 ans : le calendrier du jardinier. On compte les mois sur la roue de l'année ---------- */
  const COURT = ['janv.', 'févr.', 'mars', 'avr.', 'mai', 'juin', 'juil.', 'août', 'sept.', 'oct.', 'nov.', 'déc.'];
  const EN_SAISON = { printemps: 'au printemps', ete: 'en été', automne: 'en automne', hiver: 'en hiver' };
  function jeuCalendrier(m, fin) {
    let n = -1, q = null, cible = 0, erreurs = 0, occupe = false;
    const pol = (r, a) => { const z = (a - 90) * Math.PI / 180; return [Math.round((150 + r * Math.cos(z)) * 10) / 10, Math.round((150 + r * Math.sin(z)) * 10) / 10]; };
    const milieu = (i, r) => pol(r, i * 30 + 15);
    scene.classList.add('sc-cal');
    scene.innerHTML = '<div class="cal-fiche" id="cal-fiche"></div><div class="cal-roue"><svg viewBox="0 0 300 300" class="roue" role="group" aria-label="Les douze mois de l’année">' +
      P.MOIS.map((nom, i) => { const a = pol(146, i * 30), b = pol(146, i * 30 + 30), c = pol(60, i * 30 + 30), d = pol(60, i * 30), t = milieu(i, 118), e = milieu(i, 84);
        return '<g class="mois s-' + P.SAISON_DU_MOIS[i] + '" data-i="' + i + '" role="button" tabindex="0" aria-label="' + nom + '"><path d="M' + a + 'A146 146 0 0 1 ' + b + 'L' + c + 'A60 60 0 0 0 ' + d + 'Z"/><text x="' + t[0] + '" y="' + (t[1] + 5) + '">' + COURT[i] + '</text><text class="compte" x="' + e[0] + '" y="' + (e[1] + 6) + '"></text></g>'; }).join('') +
      '<circle class="moyeu" cx="150" cy="150" r="54"/><svg id="cal-plante" x="108" y="108" width="84" height="84" viewBox="0 0 100 100"></svg>' +
      '<g id="jeton"><svg x="-15" y="-15" width="30" height="30" viewBox="0 0 100 100">' + D.I.coccinelle + '</svg></g></svg></div>';
    const jeton = $('#jeton'), poser = i => { const p = milieu(i, 84); jeton.style.transform = 'translate(' + p[0] + 'px,' + p[1] + 'px)'; };
    const ligne = (titre, valeur, cls) => '<p class="' + (cls || '') + '"><span>' + titre + '</span><b>' + valeur + '</b></p>';
    function fiche(trouve) {
      const c = P.CULTURES[q.plante], semis = P.moisDepart(q), recolte = (semis + c.duree) % 12, inconnuSemis = q.sens === 'semis' && !trouve, inconnuRecolte = q.sens !== 'semis' && !trouve;
      $('#cal-fiche').innerHTML = '<div class="sachet"><span class="sachet-img">' + D.d(q.plante) + '</span><h3>' + nb(nomDe(q.plante)) + '</h3></div><div class="lignes">' +
        ligne(c.planter ? 'Plantation' : 'Semis', inconnuSemis ? '?' : P.MOIS[semis], inconnuSemis ? 'inconnu' : '') + ligne('Pousse', c.duree + ' mois') + ligne('Récolte', inconnuRecolte ? '?' : P.MOIS[recolte], inconnuRecolte ? 'inconnu' : trouve ? 'trouve' : '') + '</div>' +
        '<div class="file">' + m.questions.map((z, j) => '<i class="' + (j < n ? 'fait' : j === n ? 'ici' : '') + '"></i>').join('') + '</div>';
    }
    function question() {
      n++; if (n >= m.questions.length) { fin(); return; }
      q = m.questions[n]; cible = P.moisCible(q); erreurs = 0; occupe = false;
      $$('.mois', scene).forEach(g => { g.classList.remove('depart', 'juste', 'aide', 'passe'); $('.compte', g).textContent = ''; });
      $('.mois[data-i="' + q.mois + '"]', scene).classList.add('depart');
      $('#cal-plante').innerHTML = D.I[q.plante]; jeton.classList.add('sans-anim'); poser(q.mois); void jeton.getBoundingClientRect(); jeton.classList.remove('sans-anim');
      fiche(false); cacherInfo(); consigne(P.texteCalendrier(q), D.d(q.plante));
    }
    function compter(apres) {                        // la coccinelle saute de mois en mois, en comptant
      const d = P.CULTURES[q.plante].duree, sens = q.sens === 'semis' ? -1 : 1; let k = 0;
      $$('.mois', scene).forEach(g => { g.classList.remove('passe'); $('.compte', g).textContent = ''; });
      poser(q.mois);
      const saut = () => {
        k++; const i = (q.mois + sens * k + 120) % 12, g = $('.mois[data-i="' + i + '"]', scene);
        poser(i); sons.tic(); g.classList.add('passe'); $('.compte', g).textContent = k;
        if (k < d) plusTard(saut, calme.matches ? 120 : 420); else plusTard(apres, 500);
      };
      plusTard(saut, 350);
    }
    function repondre(g) {
      if (occupe) return; audio(); const i = +g.dataset.i, c = P.CULTURES[q.plante];
      if (i === cible) {
        occupe = true; sons.bon(); g.classList.remove('aide'); g.classList.add('juste'); cacherInfo();
        compter(() => {
          fiche(true); const a = P.moisDepart(q), z = (a + c.duree) % 12;
          info('Oui ! De ' + P.MOIS[a] + ' à ' + P.MOIS[z] + ', il y a ' + c.duree + ' mois. ' + (q.sens === 'semis' ? (c.planter ? 'On plante ' : 'On sème ') + EN_SAISON[P.SAISON_DU_MOIS[a]] + '.' : 'On récolte ' + EN_SAISON[P.SAISON_DU_MOIS[z]] + '.'), 'ok');
          $('#cal-fiche').insertAdjacentHTML('beforeend', gros('cal-suite', n + 1 < m.questions.length ? 'Question suivante' : 'Continuer'));
          $('#cal-suite').onclick = () => { sons.clic(); question(); }; $('#cal-suite').focus();
        });
        return;
      }
      erreurs++; sons.oups(); secouer(g);
      info(i === q.mois ? 'C’est le mois de départ. ' + P.aideCalendrier(q, 1) : P.aideCalendrier(q, erreurs), 'aide-txt');
      if (erreurs >= 2) { occupe = true; compter(() => { occupe = false; $('.mois[data-i="' + cible + '"]', scene).classList.add('aide'); }); }
    }
    $$('.mois', scene).forEach(g => {
      g.addEventListener('click', () => repondre(g));
      g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); repondre(g); } });
    });
    question();
  }

  /* ---------- 7 ans : la pollinisation. On guide l'abeille de fleur en fleur ---------- */
  function jeuButinage(m, fin) {
    let etat = P.jardin(m.jardin), occupe = false, premier = true, vols = 0; const tourIci = tour;
    const nomFleur = f => P.ESPECES[f.esp].fleur + (f.sexe === 'm' ? ' mâle' : f.sexe === 'f' ? ' femelle' : '');
    const fleur = (f, mur) => D.svg(D.aButiner(f.esp, f.sexe, mur), '0 0 100 100', 'dessin') + (f.fruit && !mur ? '<i class="recu">' + COCHE + '</i>' : '') + (mur ? '' : '<small>' + (f.sexe === 'm' ? 'fleur mâle' : f.sexe === 'f' ? 'fleur femelle' : P.ESPECES[f.esp].court) + '</small>');
    scene.classList.add('sc-butin', 'n' + etat.fleurs.length); if (m.simple) scene.classList.add('simple');
    scene.innerHTML = '<div class="pre" id="pre">' + etat.fleurs.map((f, i) => '<button type="button" class="fleur-b" data-i="' + i + '" aria-label="' + maj(nomFleur(f)) + '">' + fleur(f, false) + '</button>').join('') +
      '<div class="abeille-vol" id="abeille">' + D.d('abeille') + '<i class="pollen" id="pollen"></i></div></div><p class="pollen-info" id="pollen-info">' + nb('L’abeille ne porte pas encore de pollen.') + '</p>';
    const abeille = $('#abeille'), pre = $('#pre');
    const voler = b => { const a = pre.getBoundingClientRect(), z = b.getBoundingClientRect(), dx = z.left - a.left + z.width * .62 - abeille.offsetWidth / 2, dy = z.top - a.top + z.height * .2 - abeille.offsetHeight / 2; abeille.classList.toggle('retourne', dx > (parseFloat(abeille.dataset.x) || 0)); abeille.dataset.x = dx; abeille.style.transform = 'translate(' + dx + 'px,' + dy + 'px)'; };
    const majPollen = () => { const p = etat.pollen; $('#pollen').style.background = p ? P.ESPECES[p].couleur : 'transparent'; $('#pollen').classList.toggle('plein', !!p); $('#pollen-info').textContent = nb(p ? 'L’abeille porte du pollen ' + P.ESPECES[p].du + '.' : 'L’abeille ne porte pas encore de pollen.');  if (m.vols) $('#pollen-info').insertAdjacentHTML('beforeend', ' <b class="vols">' + nb('Vols : ' + vols + ' sur ' + m.vols) + '</b>'); };
    $$('.fleur-b', scene).forEach(b => {
      b.onclick = () => {
        if (occupe) return; audio();
        if (m.simple) {                        // 4 ans : chaque fleur butinée reçoit du pollen ; quand toutes l'ont été, les fraises grossissent
          if (b.classList.contains('recue')) return;
          occupe = true; sons.bzz(); voler(b);
          return void plusTard(() => {
            const f = etat.fleurs[+b.dataset.i]; f.fruit = true; occupe = false; sons.pose(); $('#pollen').style.background = P.ESPECES[f.esp].couleur; $('#pollen').classList.add('plein');
            b.classList.add('recue'); b.innerHTML = fleur(f, false); b.setAttribute('aria-label', maj(nomFleur(f)) + ', butinée');
            if (!P.jardinFini(etat)) return;
            occupe = true; abeille.classList.remove('prete'); consigne(m.fruits, D.d(m.recolte), true);
            $$('.fleur-b', scene).forEach((z, j) => plusTard(() => { z.classList.add('fruit'); z.innerHTML = fleur(etat.fleurs[j], true); sons.plop(); }, 700 + j * 260));
            plusTard(() => direPuis(m.fruits, fin, 2600), 500);
          }, calme.matches ? 80 : 620);
        }
        occupe = true; sons.bzz(); voler(b);
        vols++; const i = +b.dataset.i, avant = etat.pollen, r = P.butiner(etat, i), f = r.etat.fleurs[i], E = P.ESPECES[f.esp];
        plusTard(() => {
          etat = r.etat; occupe = false; majPollen();
          if (r.effet === 'pollinise') {
            sons.bon(); b.classList.add('recue'); b.innerHTML = fleur(f, false); b.setAttribute('aria-label', maj(nomFleur(f)) + ', pollinisée');
            if (P.jardinFini(etat)) {             // toutes les fleurs ont leur pollen : les semaines passent, les fruits grossissent
              occupe = true; info('Toutes les fleurs ont reçu leur pollen. Les semaines passent… et les fruits grossissent !', 'ok'); abeille.classList.remove('prete');
              $$('.fleur-b', scene).forEach((z, j) => { const g = etat.fleurs[j]; if (g.fruit) plusTard(() => { z.classList.add('fruit'); z.innerHTML = fleur(g, true); sons.plop(); }, 900 + j * 260); });
              plusTard(fin, 900 + etat.fleurs.length * 260 + 2600);
            } else info('Pollinisée ! Plus tard, cette fleur donnera ' + E.fruit + '.', 'ok');
          } else if (r.effet === 'pris') {
            sons.pose(); if (premier) { premier = false; info('L’abeille se couvre de pollen. Porte-le sur une autre ' + E.fleur + (f.sexe ? ' : une fleur femelle.' : '.')); } else info('L’abeille emporte du pollen ' + E.du + '.', '', true);
          } else if (r.effet === 'mauvais') {
            sons.oups(); secouer(b);
            info('Le pollen ' + P.ESPECES[avant].du + ' ne convient pas à une ' + E.fleur + ' : il faut le pollen de la même espèce.' + (etat.pollen !== avant ? ' L’abeille repart avec du pollen ' + E.du + '.' : ''), 'aide-txt');
          } else if (r.effet === 'attend') { sons.oups(); secouer(b); info('Cette fleur femelle attend du pollen. Va d’abord en chercher sur une fleur mâle.', 'aide-txt'); }
          else if (r.effet === 'meme') { sons.oups(); secouer(b); info('C’est la même fleur ! Il lui faut le pollen d’une autre fleur.', 'aide-txt'); }
          else info('Cette fleur a déjà reçu son pollen : elle donnera ' + E.fruit + '.');
          if (m.vols && vols >= m.vols && !P.jardinFini(etat)) {      // plus de vols : on recommence, avec un conseil
            occupe = true; sons.oups(); info('Plus de vols ! Finis une espèce avant d’en commencer une autre : à chaque changement, l’abeille perd son pollen. On recommence !', 'aide-txt');
            plusTard(() => { if (tourIci === tour) jeuButinage(m, fin); }, 4200);
          }
        }, calme.matches ? 80 : 620);
      };
    });
    consigne(m.consigne, D.d('abeille')); if (m.vols) majPollen();
    plusTard(() => { const b = $('.fleur-b', scene); if (b) { abeille.classList.add('sans-anim'); voler(b); abeille.style.transform += ' translateY(-70%)'; void abeille.offsetWidth; abeille.classList.remove('sans-anim'); abeille.classList.add('prete'); } }, 60);
  }

  /* ---------- Série difficile : les problèmes. Des nombres tirés au sort, une figure, un clavier ---------- */
  function jeuCalculs(m, fin) {
    let k = -1;
    scene.classList.add('sc-calcul');
    function poser() {
      k++; if (k >= m.problemes.length) { fin(); return; }
      const X = P.probleme(m.problemes[k]); let saisie = '', erreurs = 0, fini = false;
      scene.dataset.rep = X.rep;
      scene.innerHTML = '<div class="figure-cadre">' + D.figure(X.fig) + '</div><div class="calcul"><div class="file">' + m.problemes.map((z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div>' +
        '<p class="reponse" id="reponse" aria-live="polite">' + (X.avant ? '<span>' + X.avant + '</span>' : '') + '<output id="saisie">?</output>' + (X.unite ? '<span>' + X.unite + '</span>' : '') + '</p><div class="pave">' +
        ['1', '2', '3', 'efface', '4', '5', '6', '0', '7', '8', '9', 'ok'].map(t => '<button type="button" class="touche t-' + t + '" data-t="' + t + '"' + (t === 'efface' ? ' aria-label="Effacer"' : t === 'ok' ? ' aria-label="Valider"' : '') + '>' +
          (t === 'ok' ? COCHE : t === 'efface' ? '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5h11v14H9l-6-7zM12 9.500l5 5M17 9.500l-5 5" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linecap="round" stroke-linejoin="round"/></svg>' : t) + '</button>').join('') + '</div></div>';
      const ecran = $('#saisie'), maj = () => { ecran.textContent = saisie || '?'; };
      const taper = t => {
        if (fini) return; audio();
        if (t === 'efface') { sons.tic(); saisie = saisie.slice(0, -1); return maj(); }
        if (t !== 'ok') { sons.tic(); if (saisie.length < 5) saisie = saisie === '0' ? t : saisie + t; cacherInfo(); return maj(); }
        if (!saisie) return info('Écris ta réponse avec les chiffres, puis valide.', 'aide-txt');
        if (+saisie === X.rep) {
          fini = true; sons.bon(); $('#reponse').classList.add('juste'); $('.pave', scene).outerHTML = gros('calcul-suite', k + 1 < m.problemes.length ? 'Question suivante' : 'Continuer');
          info(X.expl, 'ok'); $('#calcul-suite').onclick = () => { sons.clic(); poser(); }; proteger(350); return void $('#calcul-suite').focus();
        }
        erreurs++; sons.oups(); secouer($('#reponse')); saisie = ''; maj();
        info(erreurs < 2 ? X.aides[0] : erreurs < 4 ? X.aides[1] : 'La réponse est ' + X.rep + '. ' + X.expl, 'aide-txt');
      };
      $$('.touche', scene).forEach(b => { b.onclick = () => taper(b.dataset.t); });
      clavier = e => { const t = /^[0-9]$/.test(e.key) ? e.key : e.key === 'Backspace' ? 'efface' : e.key === 'Enter' && !(e.target.closest && e.target.closest('button, a')) ? 'ok' : ''; if (t && !fini && scene.contains(ecran)) { e.preventDefault(); taper(t); } };
      consigne(X.q, D.d('rougeGorge')); cacherInfo(); proteger(300);
    }
    poser();
  }
  let clavier = null;
  document.addEventListener('keydown', e => { if (clavier && document.body.dataset.ecran === 'jeu' && $('#fin').hidden && $('#panier').hidden) clavier(e); });

  /* ---------- Série difficile : quels deux pots comparer ? ---------- */
  function jeuComparer(m, fin) {
    let k = -1;
    scene.classList.add('sc-comparer');
    const PLANTE = p => D.pousse('haricot', .5, { pot: true, mouille: !!p.eau });
    function poser() {
      k++; if (k >= m.tests.length) { fin(); return; }
      const f = m.tests[k], T = P.TESTS, pots = P.tirerPots(f), juste = P.paires(f, pots)[0]; let pris = [], fini = false, erreurs = 0;
      scene.dataset.bon = juste.join(',');
      scene.innerHTML = '<div class="file">' + m.tests.map((z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div><div class="essais">' + pots.map((p, i) => '<button type="button" class="essai" data-i="' + i + '" aria-pressed="false" aria-label="Pot ' + 'ABCD'[i] + '"><b class="lettre">' + 'ABCD'[i] + '</b><span class="essai-vue">' + PLANTE(p) + '</span><span class="essai-liste">' +
        Object.keys(T).map(c => '<span class="' + (p[c] ? 'avec' : 'sans') + '"><i>' + D.d(T[c].dessin) + '</i>' + (p[c] ? T[c].avec : T[c].sans) + '</span>').join('') + '</span></button>').join('') + '</div>' + gros('valider', 'Comparer');
      $$('.essai', scene).forEach(b => { b.onclick = () => {
        if (fini) return; audio(); sons.pose(); cacherInfo(); const i = +b.dataset.i; pris = pris.indexOf(i) >= 0 ? pris.filter(z => z !== i) : pris.concat(i).slice(-2);
        $$('.essai', scene).forEach((z, j) => { z.setAttribute('aria-pressed', pris.indexOf(j) >= 0 ? 'true' : 'false'); });
      }; });
      $('#valider').onclick = () => {
        if (fini) return; audio();
        if (pris.length < 2) { secouer($('#valider')); return info('Choisis deux pots, puis touche « Comparer ».', 'aide-txt'); }
        const s = pris.slice().sort();
        if (s[0] === juste[0] && s[1] === juste[1]) {
          fini = true; sons.bon(); $$('.essai', scene).forEach((z, j) => { z.classList.add(s.indexOf(j) >= 0 ? 'juste' : 'eteinte'); });
          info('Oui ! Entre ces deux pots, seule une chose change : ' + T[f].nom + '. La différence viendra donc de là.', 'ok');
          $('#valider').outerHTML = gros('comparer-suite', k + 1 < m.tests.length ? 'Question suivante' : 'Continuer'); $('#comparer-suite').onclick = () => { sons.clic(); poser(); }; proteger(350); return void $('#comparer-suite').focus();
        }
        erreurs++; sons.oups(); s.forEach(i => secouer($('.essai[data-i="' + i + '"]', scene)));
        info(P.aideComparer(f, pots[s[0]], pots[s[1]]), 'aide-txt');
        if (erreurs >= 3) $('.essai[data-i="' + juste[0] + '"]', scene).classList.add('aide');
      };
      consigne(T[f].q, D.d(T[f].dessin)); cacherInfo(); proteger(300);
    }
    poser();
  }

  /* ---------- Série difficile : la rotation des cultures, quatre carrés pendant quatre ans ---------- */
  function jeuRotation(m, fin) {
    const R = P.rotation(), F = P.FAMILLES, an0 = new Date().getFullYear() + 1; let outil = 0, reste = 12, erreurs = 0;
    scene.classList.add('sc-rotation'); scene.dataset.grille = JSON.stringify(R.grille);
    scene.innerHTML = '<div class="familles" role="group" aria-label="L’ordre de la rotation">' + F.map((f, i) => '<button type="button" class="famille" data-f="' + i + '" aria-pressed="' + (i ? 'false' : 'true') + '"><i>' + D.d(f.id) + '</i><b>' + f.nom + '</b></button><span class="puis">' + FLECHE + '</span>').join('') + '</div>' +
      '<div class="annees"><span></span>' + [1, 2, 3, 4].map(c => '<b class="tete">Carré ' + c + '</b>').join('') + R.grille.map((l, a) => '<b class="tete">' + (an0 + a) + '</b>' + l.map((v, c) => R.donnees[c] === a ? '<span class="culture donnee">' + D.d(F[v].id) + '</span>'
        : '<button type="button" class="culture" data-a="' + a + '" data-c="' + c + '" aria-label="Carré ' + (c + 1) + ', ' + (an0 + a) + '">?</button>').join('')).join('') + '</div>';
    const choisir = i => { outil = i; $$('.famille', scene).forEach((b, j) => b.setAttribute('aria-pressed', i === j ? 'true' : 'false')); };
    $$('.famille', scene).forEach(b => { b.onclick = () => { audio(); sons.pose(); choisir(+b.dataset.f); info(F[outil].role, '', true); }; });
    $$('button.culture', scene).forEach(b => { b.onclick = () => {
      if (b.classList.contains('plantee')) return; audio(); const a = +b.dataset.a, c = +b.dataset.c, v = R.grille[a][c];
      if (v === outil) {
        b.classList.add('plantee'); b.classList.remove('aide'); b.disabled = true; b.innerHTML = D.d(F[v].id); sons.plop(); cacherInfo(); erreurs = 0;
        if (!--reste) { sons.bon(); $('.familles', scene).insertAdjacentHTML('beforeend', gros('rotation-suite', 'Continuer')); info('Regarde chaque ligne : tous les ans, les quatre familles sont là. Et chaque carré les voit toutes passer !', 'ok'); $('#rotation-suite').onclick = () => { sons.clic(); fin(); }; $('#rotation-suite').focus(); }
        return;
      }
      erreurs++; sons.oups(); secouer(b);
      const d = R.donnees[c];
      info(erreurs < 2 ? 'Pars du dessin déjà placé dans le carré ' + (c + 1) + ' : c’est l’année ' + (an0 + d) + '. ' + (a > d ? 'Avance dans l’ordre des flèches.' : 'Remonte les flèches à l’envers.')
        : 'En ' + (an0 + d) + ', le carré ' + (c + 1) + ' porte : ' + F[R.grille[d][c]].nom.toLowerCase() + '. Pour ' + (an0 + a) + ', ' + (a > d ? 'avance' : 'recule') + ' de ' + Math.abs(a - d) + (Math.abs(a - d) > 1 ? ' familles.' : ' famille.'), 'aide-txt');
    }; });
    consigne('Dans chaque carré, les familles se suivent d’année en année, dans l’ordre des flèches. Choisis une famille, puis touche ses cases.', D.d('terre'));
  }

  /* ---------- Série difficile : le plan du potager, toutes les règles à la fois ---------- */
  function jeuPlan(nomPlan, fin) {
    const X = P.PLANS[nomPlan], place = {}; let main = null, fini = false, essais = 0;
    scene.classList.add('sc-plan'); scene.dataset.plan = nomPlan;
    scene.innerHTML = '<ol class="regles">' + X.regles.map(r => '<li><i>' + COCHE + '</i><span>' + nb(r.t) + '</span></li>').join('') + '</ol><div class="plan-zone"><div class="plan-carres' + (X.robinet ? ' robinet' : '') + '"><b class="nord">Nord</b>' +
      [0, 1, 2, 3, 4, 5].map(i => '<button type="button" class="plan-carre" data-i="' + i + '" aria-label="Carré ' + (i + 1) + '"></button>').join('') + (X.robinet ? '<span class="eau-ici">' + D.d('goutte') + '<b>Robinet</b></span>' : '') + '</div>' +
      '<div class="plants">' + X.legumes.map(l => '<button type="button" class="plant" data-l="' + l + '" aria-pressed="false" aria-label="' + nomDe(l) + '">' + D.d(l) + '<b>' + nomDe(l) + '</b></button>').join('') + '</div><div class="plan-ok">' + gros('valider', 'Vérifier') + '</div></div>';
    const maj = () => {
      $$('.plan-carre', scene).forEach(b => { const l = X.legumes.find(z => place[z] === +b.dataset.i); b.innerHTML = l ? D.d(l) : ''; b.setAttribute('aria-label', 'Carré ' + (+b.dataset.i + 1) + (l ? ' : ' + nomDe(l) : ', vide')); });
      $$('.plant', scene).forEach(b => { b.setAttribute('aria-pressed', main === b.dataset.l ? 'true' : 'false'); b.classList.toggle('pose', place[b.dataset.l] !== undefined); });
      $$('.regles li', scene).forEach(li => { li.className = ''; });
      $('#valider').classList.toggle('attend', Object.keys(place).length < 6);
    };
    $$('.plant', scene).forEach(b => { b.onclick = () => { if (fini) return; audio(); sons.clic(); cacherInfo(); main = main === b.dataset.l ? null : b.dataset.l; maj(); }; });
    $$('.plan-carre', scene).forEach(b => { b.onclick = () => {
      if (fini) return; audio(); cacherInfo(); const i = +b.dataset.i, la = X.legumes.find(z => place[z] === i);
      if (!main) { if (la) { sons.clic(); main = la; return maj(); } return info('Choisis d’abord un légume, en bas du plan.', 'aide-txt', true); }
      if (la && la !== main) { if (place[main] !== undefined) place[la] = place[main]; else delete place[la]; }     // deux légumes échangent leur place
      place[main] = i; main = null; sons.pose(); maj();
    }; });
    $('#valider').onclick = () => {
      if (fini) return; audio();
      if (Object.keys(place).length < 6) { secouer($('#valider')); return info('Place d’abord les six légumes dans les six carrés.', 'aide-txt'); }
      const bons = X.regles.map(r => P.respecte(r, place));
      $$('.regles li', scene).forEach((li, i) => { li.className = bons[i] ? 'ok' : 'non'; });
      if (bons.every(Boolean)) {
        fini = true; sons.bon(); info('Les six règles sont respectées ! Il y avait plusieurs plans possibles : le tien marche.', 'ok');
        $('#valider').outerHTML = gros('plan-suite', 'Continuer'); $('#plan-suite').onclick = () => { sons.clic(); fin(); }; return void $('#plan-suite').focus();
      }
      essais++; sons.oups(); secouer($('.plan-carres', scene)); const n = bons.filter(z => !z).length;
      info((n > 1 ? n + ' règles ne sont pas respectées' : 'Une règle n’est pas respectée') + ', en orange dans la liste. ' + (essais < 2 ? 'Touche un légume, puis un autre carré, pour les échanger.' : 'Commence par le légume qui a le plus de voisins à satisfaire : ' + leDe(nomPlan === 'milpa' ? 'mais' : 'carotte') + ', au milieu.'), 'aide-txt');
    };
    maj(); consigne('Place les six légumes en respectant toutes les règles. « À côté », c’est se toucher par un côté.', D.d('sachet'));
  }

  /* ---------- 4 ans : reconnaître un fruit ou un légume parmi trois ---------- */
  function jeuTrouve(m, fin) {
    const tours = melange(m.tours); let k = -1;
    scene.classList.add('sc-trouve');
    function tour() {
      k++; if (k >= tours.length) { fin(); return; }
      const t = tours[k]; let fini = false;
      scene.innerHTML = '<div class="file">' + tours.map((z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div><div class="choix">' +
        melange([t.cible].concat(melange(t.intrus).slice(0, 2))).map(id => '<button type="button" class="bac-tri image" data-id="' + id + '" aria-label="' + nomDe(id) + '"><span class="bac-img">' + D.d(id) + '</span><span class="bac-nom cache">' + nb(nomDe(id)) + '</span></button>').join('') + '</div>';
      consigne('Touche ' + leDe(t.cible) + '.'); proteger(300);
      $$('.image', scene).forEach(b => {
        b.onclick = () => {
          if (fini || b.disabled) return; audio();
          if (b.dataset.id !== t.cible) {
            sons.oups(); secouer(b); $('.bac-nom', b).classList.remove('cache'); plusTard(() => { b.classList.add('eteinte'); b.disabled = true; }, 500);
            return info('Ça, c’est ' + leDe(b.dataset.id) + '. Cherche ' + leDe(t.cible) + ' : ' + t.indice, 'aide-txt');
          }
          fini = true; sons.bon(); b.classList.add('juste'); $('.bac-nom', b).classList.remove('cache'); $$('.image', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); });
          info(t.bravo, 'ok', false, tour, 2200);
        };
      });
    }
    tour();
  }

  /* ---------- 4 ans : cueillir ce qui est mûr, tirer les carottes en comptant ---------- */
  function jeuCueillette(m, fin) {
    const n = m.n, vertes = new Set(melange(Array.from({ length: n }, (z, i) => i)).slice(0, m.vertes || 0)), NOMBRES = ['Un', 'Deux', 'Trois', 'Quatre', 'Cinq', 'Six', 'Sept', 'Huit'];
    let pris = 0, reste = n - vertes.size, murit = false;
    const nom = i => m.quoi === 'tomate' ? (vertes.has(i) ? 'Une tomate verte' : 'Une tomate rouge') : 'Une carotte';
    scene.classList.add('sc-cueille', 'q-' + m.quoi, 'n' + n);
    const couche = (quoi, cls) => quoi ? D.svg(quoi, '0 0 100 140', 'dessin ' + cls) : '', fruit = mur => '<span class="fruit">' + D.svg(D.aCueillir(m.quoi, mur).fruit) + '</span>';
    scene.innerHTML = '<div class="rang-cueille" id="rang">' + Array.from({ length: n }, (z, i) => { const d = D.aCueillir(m.quoi, !vertes.has(i)); return '<button type="button" class="a-cueillir' + (vertes.has(i) ? ' verte' : '') + '" data-i="' + i + '" aria-label="' + nom(i) + '"><span class="pied">' + couche(d.derriere, 'derriere') + fruit(!vertes.has(i)) + couche(d.devant, 'devant') + '</span></button>'; }).join('') + '</div>' +
      '<div class="panier-cueille" id="panier-cueille">' + D.d('panier') + '<b id="compte-cueille">0</b></div>';
    const panier = $('#panier-cueille');
    $$('.a-cueillir', scene).forEach(b => {
      b.onclick = () => {
        if (murit || b.classList.contains('cueilli')) return; audio(); const i = +b.dataset.i;
        if (vertes.has(i)) { sons.oups(); secouer(b); return consigne(m.pasMur, D.d('tomateVerte')); }
        // le fruit file vers le panier (un déplacement par « transform », sans recalcul de la page) ; la carotte sort d'abord de terre
        const f = $('.fruit', b), a = f.getBoundingClientRect(), c = panier.getBoundingClientRect(), tire = m.quoi === 'carotte' && !calme.matches ? 380 : 0;
        b.classList.add('cueilli'); b.disabled = true; pris++; reste--; sons.plop();
        if (tire) f.style.transform = 'translateY(-55%)';
        plusTard(() => { f.classList.add('file'); f.style.transform = 'translate(' + Math.round(c.left + c.width / 2 - a.left - a.width / 2) + 'px,' + Math.round(c.top + c.height / 2 - a.top - a.height / 2) + 'px) scale(.4)'; }, tire);
        plusTard(() => { f.style.opacity = 0; $('#compte-cueille').textContent = pris; panier.classList.remove('plein'); void panier.offsetWidth; panier.classList.add('plein'); sons.pose(); }, tire + (calme.matches ? 0 : 460));
        if (m.compter && reste) dire(NOMBRES[pris - 1] + ' !');
        if (reste) return;
        if (vertes.size) {                     // les vertes ont eu le temps de mûrir
          murit = true; consigne(m.murit, D.d('soleil')); sons.soleil(); scene.classList.add('soleil');
          return void plusTard(() => {
            vertes.forEach(j => { const z = $('.a-cueillir[data-i="' + j + '"]', scene); $('.fruit', z).outerHTML = fruit(true); z.classList.remove('verte'); z.classList.add('mure'); z.setAttribute('aria-label', 'Une tomate rouge'); });
            reste = vertes.size; vertes.clear(); murit = false; scene.classList.remove('soleil'); consigne(m.ensuite, D.d(m.quoi));
          }, 2600);
        }
        murit = true; plusTard(() => { sons.bon(); consigne(m.fini, D.d(m.quoi), true); direPuis(m.fini, fin, 2200); }, tire + 600);
      };
    });
    consigne(m.consigne, D.d(m.quoi));
  }

  /* ---------- 7 ans : les questions du rouge-gorge. Une mauvaise réponse s'éteint et l'aide explique ---------- */
  function jeuQuiz(m, fin) {
    const questions = melange(m.quiz.questions).slice(0, m.quiz.tire || m.quiz.questions.length); let k = -1;
    scene.classList.add('sc-quiz');
    function poser() {
      k++; if (k >= questions.length) { fin(); return; }
      const Q = questions[k], choix = melange(Q.choix); let fini = false;
      scene.innerHTML = '<div class="quiz-img"><div class="file">' + questions.map((z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div><span class="objet scene-carte arrive">' + '<span class="objet-img">' + D.d(Q.dessin || 'rougeGorge') + '</span></span></div>' +
        '<div class="obs" id="reponses">' + choix.map(c => '<button type="button" class="obs-choix" data-i="' + Q.choix.indexOf(c) + '">' + nb(c.t) + '</button>').join('') + '</div>';
      consigne(Q.q, D.d('rougeGorge'), false, enumere(choix.map(c => c.t), 'ou')); cacherInfo(); proteger(300);
      $$('.obs-choix', scene).forEach(b => {
        b.onclick = () => {
          if (fini || b.disabled) return; audio(); const c = Q.choix[+b.dataset.i];
          if (!c.bon) { sons.oups(); secouer(b); plusTard(() => { b.disabled = true; b.classList.add('eteinte'); }, 500); return info(c.aide, 'aide-txt'); }
          fini = true; sons.bon(); b.classList.add('juste'); $$('.obs-choix', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); });
          info(Q.expl, 'ok');
          $('#reponses').insertAdjacentHTML('beforeend', gros('quiz-suite', k + 1 < questions.length ? 'Question suivante' : 'Continuer')); $('#quiz-suite').onclick = () => { sons.clic(); poser(); }; $('#quiz-suite').focus();
        };
      });
    }
    poser();
  }

  /* ---------- 7 ans : la conclusion. On coche tout ce qui est vrai, puis on valide ---------- */
  function jeuCoche(c, fin) {
    let fini = false;
    scene.classList.add('sc-coche', 'n' + c.options.length);
    scene.innerHTML = '<div class="options">' + melange(c.options).map(o => '<button type="button" class="bac-tri option" data-id="' + o.id + '" aria-pressed="false"><span class="bac-img">' + D.d(o.dessin) + '</span><span class="bac-nom">' + nb(o.nom) + '</span><i class="coche">' + COCHE + '</i></button>').join('') + '</div>' + gros('valider', 'Valider');
    $$('.option', scene).forEach(b => { b.onclick = () => { if (fini) return; audio(); sons.pose(); b.setAttribute('aria-pressed', b.getAttribute('aria-pressed') === 'true' ? 'false' : 'true'); b.classList.remove('aide'); cacherInfo(); }; });
    $('#valider').onclick = () => {
      if (fini) return; audio();
      const pris = new Set($$('.option[aria-pressed="true"]', scene).map(b => b.dataset.id)), faux = c.options.find(o => !o.bon && pris.has(o.id)), manque = c.options.find(o => o.bon && !pris.has(o.id));
      if (faux) { const b = $('.option[data-id="' + faux.id + '"]', scene); sons.oups(); secouer(b); b.setAttribute('aria-pressed', 'false'); return info(faux.aide, 'aide-txt'); }
      if (manque) { sons.oups(); secouer($('#valider')); return info(manque.aide, 'aide-txt'); }
      fini = true; sons.bon(); $$('.option', scene).forEach(b => { b.disabled = true; b.classList.add(b.getAttribute('aria-pressed') === 'true' ? 'juste' : 'eteinte'); });
      info(c.fin, 'ok'); $('#valider').outerHTML = gros('coche-suite', 'Continuer'); $('#coche-suite').onclick = () => { sons.clic(); fin(); }; $('#coche-suite').focus();
    };
    consigne(c.q, D.d('rougeGorge'));
  }

  /* ---------- Fin de mission : la fiche de la récolte ---------- */
  // Par-dessus le jardin (panier, fêtes), un bouton redit jusqu'à l'étape 2 ce qui vient d'être dit.
  let ditVoile = '';
  const direVoile = t => { ditVoile = t; dire(t); };
  const boutonRedire = () => ecoute() && window.speechSynthesis ? '<button type="button" class="redire" data-redire aria-label="Réécouter">' + $('#redire').innerHTML + '</button>' : '';
  function ficheRecolte(id, m) {
    const r = P.RECOLTES[id];
    return '<div class="page gauche"><span class="ficelle"></span><div class="vignette">' + D.d(id) + '</div><h3 class="nom-recolte">' + nb(r.nom) + '</h3></div>' +
      '<div class="page droite">' + (m ? '<div class="tampon"><span>Dans le<br>panier !</span></div><p class="bravo">' + nb(m.bravo) + '</p>' : '<h4 class="titre-notes">Le savais-tu ?</h4>') +
      '<ul class="faits">' + r.faits.map(f => '<li>' + nb(f) + '</li>').join('') + '</ul><div class="actions" id="actions"></div></div>';
  }
  let paquetRecu = '';
  function terminer(m) {
    toutArreter();
    const deja = estFait(m); if (!deja && joueur()) JR.resultat(fautes <= 2);
    memo.fait[m.id[1]][m.id] = 1;
    const etapeFinie = finie(marche) && !memo.etapes[marche];
    if (etapeFinie) {
      memo.etapes[marche] = 1; paquetRecu = '';
      // Un paquet de Cartes des sciences par étape terminée, une seule fois par album.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquetRecu = window.Paquet.donner(petit() ? '4' : '7', 'potager-etape-' + marche) || ''; } catch (e) { paquetRecu = ''; }
    }
    noter(); majPanier();
    const suivante = prochaineMission();
    const f = $('#fin'), d = $('#fin-dedans');
    d.innerHTML = '<div class="page-double arrive' + (deja ? '' : ' nouvelle') + '">' + ficheRecolte(m.recolte, m) + '</div>';
    $('#actions', d).innerHTML = boutonRedire() + gros('fin-suite', etapeFinie ? 'Continuer' : suivante ? 'Mission suivante' : 'Retour au jardin') + (etapeFinie || !suivante ? '' : '<button type="button" class="petit" id="fin-jardin">Le jardin</button>');
    proteger(600); f.hidden = false; f.className = 'voile ouvert s-' + m.saison;
    sons.fanfare(); plusTard(() => { sons.tampon(); Fete.lancer(110); }, 750); ditVoile = m.bravo + (petit() ? ' Touche le gros bouton pour continuer.' : ''); plusTard(() => dire(ditVoile), 1100);
    $('#fin-suite').onclick = () => { sons.clic(); if (etapeFinie) finDEtape(); else { fermerFin(); if (suivante) lancer(suivante); else jardin(); } };
    const fj = $('#fin-jardin'); if (fj) fj.onclick = () => { sons.clic(); fermerFin(); jardin(); };
    plusTard(() => { const b = $('#fin-suite'); if (b) b.focus(); }, 900);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; };

  function finDEtape() {
    toutArreter();
    const E = ETAPES[marche], suite = marche < 5, d = $('#fin-dedans'), texte = E.fin;
    d.innerHTML = '<div class="finale arrive"><div class="medaille s-ete">' + (marche ? '<b>' + marche + '</b>' : ICONES.ete) + '</div><h3>' + nb('L’étape est finie !') + '</h3><p>' + nb(texte) + '</p>' +
      '<div class="amis">' + missions().map((m, i) => '<span style="--i:' + i + '">' + D.d(m.recolte) + '</span>').join('') + '</div>' +
      (paquetRecu ? '<a class="paquet" id="lien-paquet" href="' + paquetRecu + '">' + ICONES.paquet + '<span><b>' + nb('Un paquet de Cartes des sciences !') + '</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="actions">' + boutonRedire() + gros('fin-suite', suite ? 'Étape suivante' : 'Retour au jardin') + '</div></div>';
    proteger(500); sons.fanfare(); Fete.lancer(160); plusTard(() => Fete.lancer(120), 700);
    // Au retour de l'album de cartes, l'enfant retrouvera son jardin (et non l'accueil).
    if (paquetRecu) $('#lien-paquet').onclick = () => { try { sessionStorage.setItem(CLE + '-retour', String(marche)); } catch (e) { /* rien */ } };
    ditVoile = 'L’étape est finie ! ' + texte + (paquetRecu ? ' Tu gagnes un paquet de cartes des sciences !' : '') + (petit() ? ' Touche le gros bouton pour continuer.' : ''); plusTard(() => dire(ditVoile), 500);
    $('#fin-suite').onclick = () => { sons.clic(); fermerFin(); if (suite) marche++; jardin(); };
    $('#fin-suite').focus();
  }

  /* ---------- Le panier : tout ce qu'on a récolté ---------- */
  function ouvrirPanier() {
    taire(); sons.clic();
    const c = $('#panier'), d = $('#panier-dedans'), liste = recoltes(), ok = cueillies();
    const sommaire = () => {
      d.innerHTML = '<div class="panier-couverture arrive"><header><h2>Mon panier</h2><p>' + ok.length + ' sur ' + liste.length + (ok.length > 1 ? ' récoltes' : ' récolte') + '</p><button type="button" class="fermer" id="fermer-panier" aria-label="Fermer le panier">' +
        '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.200" stroke-linecap="round"/></svg></button>' + boutonRedire() + '</header><div class="vignettes">' +
        liste.map((a, i) => { const v = ok.indexOf(a) >= 0; return '<button type="button" class="vignette-panier' + (v ? ' trouvee' : '') + '" style="--i:' + i + '" data-a="' + a + '"' + (v ? '' : ' disabled') + ' aria-label="' + (v ? P.RECOLTES[a].nom : 'Pas encore récolté') + '">' + D.d(a) + '<b>' + (v ? nb(P.RECOLTES[a].nom) : '?') + '</b></button>'; }).join('') + '</div></div>';
      $('#fermer-panier').onclick = () => { sons.clic(); taire(); c.hidden = true; $('#btn-panier').focus(); };
      $$('.vignette-panier.trouvee', d).forEach(b => { b.onclick = () => { sons.pose(); fiche(b.dataset.a); }; });
      if (ecoute()) direVoile('Voici ton panier. ' + (ok.length ? (ok.length > 1 ? 'Tu as ' + ok.length + ' récoltes. Touche une image pour les écouter.' : 'Tu as une récolte. Touche son image pour l’écouter.') : 'Il est encore vide.') + ' Pour fermer, touche la croix.');
      $('#fermer-panier').focus();
    };
    const fiche = a => {
      d.innerHTML = '<div class="page-double arrive">' + ficheRecolte(a, null) + '</div>';
      $('#actions', d).innerHTML = boutonRedire() + '<button type="button" class="gros retour" id="retour-panier"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7" fill="none" stroke="currentColor" stroke-width="3.400" stroke-linecap="round" stroke-linejoin="round"/></svg>Le panier</button>';
      $('#retour-panier').onclick = () => { sons.clic(); taire(); sommaire(); }; $('#retour-panier').focus();
      direVoile(P.RECOLTES[a].nom + '. ' + P.RECOLTES[a].faits.join(' ') + (petit() ? ' Touche le gros bouton pour revenir au panier.' : ''));
    };
    sommaire(); c.hidden = false;
  }

  /* ---------- Démarrage ---------- */
  function majSon() { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  function demarrer() {
    planter();
    const mois = new Date().getMonth();
    mettreSaison(P.SAISON_DU_MOIS[mois]);
    accueil(); majSon();
    const entrer = e => { marche = e; oiseaux(); jardin(); };
    $$('.age').forEach(b => { b.onclick = () => { audio(); sons.clic(); entrer(choisirMarche(b.dataset.age)); dire(ditJardin()); }; });
    $('#marches').addEventListener('click', e => { const b = e.target.closest('.marche'); if (b) { audio(); sons.clic(); entrer(+b.dataset.m); } });
    $('#reecouter').onclick = () => { audio(); dire(ditJardin()); };
    $('#btn-jardin').onclick = () => { sons.clic(); if (document.body.dataset.ecran === 'jeu') jardin(); else montrer('accueil'); };
    $('#btn-panier').onclick = ouvrirPanier;
    $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.clic(); } };
    $('#redire').onclick = () => { audio(); dire($('#consigne').dataset.texte); };
    document.addEventListener('click', e => { if (e.target.closest && e.target.closest('[data-redire]')) { audio(); dire(ditVoile); } });
    document.addEventListener('keydown', e => {
      if (e.key !== 'Escape') return;
      if (!$('#panier').hidden) { taire(); $('#panier').hidden = true; $('#btn-panier').focus(); } else if (document.body.dataset.ecran === 'jeu' && $('#fin').hidden) jardin();
    });
    document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    addEventListener('pagehide', taire);
    garde = 0;
    try { const a = sessionStorage.getItem(CLE + '-retour'); sessionStorage.removeItem(CLE + '-retour'); if (/^[0-5]$/.test(a || '')) entrer(+a); } catch (e) { /* rien */ }
  }
  demarrer();
})();
