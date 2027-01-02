/* Les détectives de la forêt : animaux et saisons, pour les enfants de 4 et 7 ans.
 * Rien n'est envoyé nulle part : la progression et le carnet restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const F = window.Foret, D = window.Dessins, A = F.ANIMAUX, O = F.OBJETS;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const maj = s => s.charAt(0).toUpperCase() + s.slice(1);
  const nomDe = id => (A[id] || O[id] || {}).nom || id;
  const leDe = id => (A[id] || O[id] || {}).le || id;

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-foret-v1';
  let memo = { muet: false, age: '', fait: { 4: {}, 7: {}, 9: {} }, saisons: { 4: {}, 7: {}, 9: {} }, etapes: {} };
  try {
    const lu = JSON.parse(localStorage.getItem(CLE) || '{}'), objet = x => x && typeof x === 'object' && !Array.isArray(x) ? x : {};
    memo.muet = !!objet(lu).muet;
    memo.etapes = Object.assign({}, objet(objet(lu).etapes));
    ['4', '7', '9'].forEach(a => { memo.fait[a] = Object.assign({}, objet(objet(objet(lu).fait)[a])); memo.saisons[a] = Object.assign({}, objet(objet(objet(lu).saisons)[a])); });
  } catch (e) { /* mode privé ou mémoire abîmée : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '', rates = 0;
  // Six étapes (annees.js) ; le niveau qui suit l'enfant (joueurs.js) choisit la première. marche : 0 (l'étoile) à 5 ; age : la série où ses enquêtes sont gardées.
  let marche = 0; const ETAPES = F.ETAPES;
  const JR = window.Joueurs;
  const joueur = () => { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } };
  const cran = () => joueur() ? JR.difficulte() : 0;
  const finie = e => ETAPES[e].enquetes.every(q => memo.fait[ETAPES[e].serie][q.id]);
  const choisirMarche = porte => { const c = joueur() ? cran() : porte === '4' ? 5 : 7.5; let e = c < 6 ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5; while (e < 5 && finie(e)) e++; return e; };
  const nomEtape = e => e ? 'Étape ' + e : 'Étape étoile, pour la maternelle';
  const enquetes = () => age ? ETAPES[marche].enquetes : [], serie = () => F.ENQUETES[age] || [];
  const estFait = q => !!memo.fait[age][q.id];
  const animauxDuCarnet = () => serie().map(q => q.animal).filter((a, i, t) => t.indexOf(a) === i);
  const trouves = () => animauxDuCarnet().filter(a => serie().some(q => q.animal === a && estFait(q)));

  /* ---------- La forêt : on plante les arbres ---------- */
  function planter() {
    let g = 20261223; const r = () => (g = (g * 16807) % 2147483647) / 2147483647;
    const fleurs = () => { let s = ''; for (let i = 0; i < 9; i++) s += '<circle cx="' + Math.round(-70 + r() * 140) + '" cy="' + Math.round(-220 + r() * 110) + '" r="' + (4 + r() * 3).toFixed(1) + '"/>'; return s; };
    const feuillu = (x, y, s) => '<g class="arbre feuillu" transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' +
      '<path class="tronc" d="M-11 4Q-7-60-6-120L6-120Q7-60 11 4Z"/><path class="branche" d="M0-110-44-158M0-118 40-166M0-120 0-196M-20-136-58-132M18-140 54-128M0-160-24-190M0-166 22-198"/>' +
      '<path class="givre" d="M-44-161-22-137M40-169 20-145M-58-135-30-136M54-131 28-137M-24-193-6-171M22-201 6-179M0-199 0-181"/>' +
      '<g class="feuillage"><circle class="f2" cx="-44" cy="-140" r="42"/><circle class="f2" cx="46" cy="-146" r="44"/><circle class="f1" cx="0" cy="-176" r="54"/><circle class="f3" cx="-18" cy="-206" r="34"/><circle class="f3" cx="26" cy="-200" r="32"/><circle class="f1" cx="0" cy="-128" r="40"/><circle class="f3" cx="-34" cy="-158" r="20"/><circle class="f2" cx="30" cy="-120" r="22"/>' +
      '<g class="fleurs">' + fleurs() + '</g></g></g>';
    const sapin = (x, y, s) => '<g class="arbre sapin" transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' +
      '<rect class="tronc" x="-6" y="-14" width="12" height="20"/><path class="aiguilles" d="M0-230 40-150H22L58-84H34L74-10H-74L-34-84H-58L-22-150H-40Z"/><path class="ombre" d="M0-230 40-150H22L58-84H34L74-10H0Z"/>' +
      '<path class="neige-sapin" d="M0-230 21-188 9-194 0-183-9-194-21-188ZM-40-150-22-150-30-176ZM40-150 22-150 30-176ZM-58-84-34-84-46-112ZM58-84 34-84 46-112ZM-74-10-44-10-60-40ZM74-10 44-10 60-40Z"/></g>';
    let s = '';
    for (let x = -10; x < 1220; x += 34 + r() * 30) {
      const h = 50 + r() * 60, y = 512 - Math.sin(x / 190) * 14;
      s += r() < .45 ? '<path class="loin3" d="M' + x + ' ' + (y - h - 30) + 'l' + (16 + h * .12) + ' ' + (h + 30) + 'h-' + (32 + h * .24) + 'Z"/>'
        : '<g class="loin3"><rect x="' + (x - 3) + '" y="' + (y - h) + '" width="6" height="' + h + '"/><circle cx="' + x + '" cy="' + (y - h) + '" r="' + (20 + h * .2) + '"/></g>';
    }
    $('#arbres-loin').innerHTML = s;
    s = '';
    [[60, 566, 1.05, 0], [190, 560, .82, 1], [300, 556, 1.2, 0], [420, 562, .78, 1], [520, 566, .95, 0], [690, 560, 1.1, 1], [790, 552, .9, 0], [900, 548, 1.24, 0], [1010, 548, .86, 1], [1120, 554, 1.1, 0]]
      .forEach(a => { s += (a[3] ? sapin : feuillu)(a[0], a[1], a[2]); });
    $('#arbres-milieu').innerHTML = s;
    $('#arbres-pres').innerHTML = feuillu(96, 716, 2.25) + sapin(1150, 716, 1.75) + feuillu(1040, 700, 1.3);
    s = '';
    for (let x = 10; x < 1200; x += 46 + r() * 50) {
      const y = 716 + r() * 70, k = r();
      s += '<path class="touffe" d="M' + x + ' ' + y + 'q-3-22-12-30 12 6 14 30ZM' + (x + 4) + ' ' + y + 'q2-28 12-38-4 18-6 38ZM' + (x + 9) + ' ' + y + 'q8-18 18-22-10 10-12 22Z"/>';
      if (k < .55) s += '<g class="fleur-sol c' + (1 + Math.floor(r() * 3)) + '"><path d="M' + (x + 24) + ' ' + (y + 2) + 'v-20"/><circle cx="' + (x + 24) + '" cy="' + (y - 20) + '" r="6.5"/><circle class="coeur" cx="' + (x + 24) + '" cy="' + (y - 20) + '" r="2.6"/></g>';
      else if (k < .8) s += '<g class="champi"><rect x="' + (x + 22) + '" y="' + (y - 12) + '" width="6" height="14" rx="3"/><path d="M' + (x + 12) + ' ' + (y - 10) + 'q13-20 26 0Z"/></g>';
      s += '<path class="feuille-sol c' + (1 + Math.floor(r() * 3)) + '" transform="translate(' + (x + 30 + r() * 20) + ' ' + (y + 6) + ') rotate(' + Math.round(r() * 180) + ')" d="M0 0Q9-10 20 0 9 9 0 0Z"/>';
      if (k > .5) s += '<ellipse class="congere" cx="' + (x + 20) + '" cy="' + (y + 8) + '" rx="' + (40 + r() * 40) + '" ry="' + (10 + r() * 8) + '"/>';
    }
    $('#premier-plan').innerHTML = s;
  }

  let saisonIci = '';
  function mettreSaison(s) { if (s === saisonIci) return; saisonIci = s; document.body.dataset.saison = s; Meteo.changer(s); }

  /* ---------- Ce qui tombe du ciel : pétales, pollen, feuilles, flocons ---------- */
  const Meteo = (() => {
    const c = $('#meteo'), x = c.getContext('2d'); let L = 0, H = 0, grains = [], genre = '', marche = 0;
    const TEINTES = { printemps: ['#ffd1e3', '#fff', '#ffe9f1'], ete: ['#fff3a8', '#ffe27a', '#fff'], automne: ['#e8843a', '#d55a2e', '#f2b53c', '#b9632a'], hiver: ['#fff', '#eef5ff'] };
    const taille = () => { const d = 1; L = innerWidth;   /* des grains flous : inutile de peindre quatre fois plus de points sur un écran fin */ H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0); };
    const nouveau = haut => { const t = TEINTES[genre]; return { x: Math.random() * L, y: haut ? -20 : Math.random() * H, r: 3 + Math.random() * 5, v: .25 + Math.random() * .6, p: Math.random() * 6.28, c: t[Math.floor(Math.random() * t.length)] }; };
    const semer = () => { const n = Math.round(Math.min(70, L * H / 22000) * (genre === 'hiver' ? 1.5 : genre === 'ete' ? .7 : 1)); grains = []; for (let i = 0; i < n; i++) grains.push(nouveau(false)); };
    function image(t) {
      marche = 0; x.clearRect(0, 0, L, H);
      if (calme.matches || document.hidden || !genre || !$('#fin').hidden || !$('#carnet').hidden) return;   // rien ne tombe sous le carnet : on ne peint pas ce qu'on ne voit pas
      for (const g of grains) {
        const b = Math.sin(t / 900 + g.p);
        if (genre === 'ete') { g.y -= g.v * .35; g.x += b * .3; if (g.y < -10) { g.y = H + 10; g.x = Math.random() * L; } x.globalAlpha = .35 + .35 * Math.sin(t / 500 + g.p * 3); x.fillStyle = g.c; x.beginPath(); x.arc(g.x, g.y, g.r * .45, 0, 6.28); x.fill(); continue; }
        g.y += g.v * (genre === 'automne' ? 1.5 : genre === 'hiver' ? 1.15 : .9); g.x += b * (genre === 'hiver' ? .5 : 1.1) + (genre === 'printemps' ? .35 : 0);
        if (g.y > H + 20 || g.x > L + 30) Object.assign(g, nouveau(true));
        x.globalAlpha = .9; x.fillStyle = g.c;
        if (genre === 'hiver') { x.beginPath(); x.arc(g.x, g.y, g.r * .5, 0, 6.28); x.fill(); continue; }
        x.save(); x.translate(g.x, g.y); x.rotate(b * 1.2 + g.p); x.beginPath();
        if (genre === 'automne') { x.moveTo(-g.r * 1.5, 0); x.quadraticCurveTo(0, -g.r * 1.4, g.r * 1.5, 0); x.quadraticCurveTo(0, g.r * 1.2, -g.r * 1.5, 0); } else x.ellipse(0, 0, g.r * .9, g.r * .5, 0, 0, 6.28);
        x.fill(); x.restore();
      }
      x.globalAlpha = 1; lancer();
    }
    const lancer = () => { if (!marche) marche = requestAnimationFrame(image); };
    addEventListener('resize', () => { taille(); semer(); });
    document.addEventListener('visibilitychange', lancer); calme.addEventListener && calme.addEventListener('change', lancer);
    taille();
    return { changer(s) { genre = s; semer(); lancer(); }, reprendre: lancer };
  })();

  /* ---------- Le vent : nuages qui glissent, feuillages qui se balancent, à petits pas pour ne pas repeindre le décor à chaque image ---------- */
  const Vent = (() => {
    let nuages = null, feuilles = null;
    const pas = () => {
      if (calme.matches || document.hidden || !$('#fin').hidden || !$('#carnet').hidden) return;
      nuages = nuages || $$('#decor .nuage'); feuilles = feuilles || $$('#decor .feuillage');
      const t = performance.now() / 1000, hiver = document.body.dataset.saison === 'hiver';
      nuages.forEach((n, i) => { n.style.transform = 'translateX(' + (15 + 75 * Math.sin(t / (22 + i * 8) + i * 2)).toFixed(1) + 'px)'; });
      if (!hiver) feuilles.forEach((f, i) => { f.style.transform = 'rotate(' + (.1 + 1.5 * Math.sin(t / (i % 2 ? 2.9 : 2.2) + i)).toFixed(2) + 'deg)'; });
    };
    return { lancer() { pas(); setInterval(pas, 400); } };
  })();

  /* ---------- La fête de fin d'enquête : une pluie de feuilles, de pétales ou de flocons ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, H = 0, avant = 0;
    const TEINTES = { printemps: ['#ff9ec4', '#ffd447', '#8fd07a', '#fff', '#7cc8f2'], ete: ['#ffd447', '#ff7b54', '#5fae45', '#fff', '#4fb6e8'], automne: ['#e8843a', '#d55a2e', '#f2b53c', '#8a5a36', '#fff1c9'], hiver: ['#fff', '#bfe6ff', '#f2c14e', '#e8f0ff', '#ff9ec4'] };
    function image(t) {
      // k : combien de soixantièmes de seconde ont passé. La fête dure le même temps sur une tablette lente (elle y passait au ralenti, quatre fois plus longtemps).
      const k = avant ? Math.min(4, (t - avant) / 16.67) : 1; avant = t;
      marche = 0; x.clearRect(0, 0, L, H);
      bouts = bouts.filter(b => b.y < H + 40 && b.vie > 0);
      if (!bouts.length) { c.hidden = true; avant = 0; return; }   // une toile vide par-dessus tout l'écran coûte cher à chaque image : on la range
      for (const b of bouts) {
        b.vy += .16 * k; b.vx *= Math.pow(.99, k); b.x += b.vx * k; b.y += b.vy * k; b.a += b.va * k; b.vie -= k;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f) { x.moveTo(-b.r, 0); x.quadraticCurveTo(0, -b.r, b.r, 0); x.quadraticCurveTo(0, b.r * .8, -b.r, 0); } else x.arc(0, 0, b.r * .5, 0, 6.28);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; c.hidden = true; avant = 0; }, lancer(n) {
      if (calme.matches) return;
      const d = 1; L = innerWidth; H = innerHeight;   /* des confettis qui volent : la finesse de l'écran ne se voit pas, mais se paie */ if (c.width !== Math.round(L * d) || c.height !== Math.round(H * d)) { c.width = Math.round(L * d); c.height = Math.round(H * d); } x.setTransform(d, 0, 0, d, 0, 0);
      const t = TEINTES[saisonIci] || TEINTES.ete;
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: H * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 6 + Math.random() * 9, c: t[i % t.length], f: i % 4 !== 0, vie: 150 + Math.random() * 60 }); }
      c.hidden = false; if (!marche) marche = requestAnimationFrame(image);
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
    fouille() { souffle(0, .16, 2600, .22); souffle(.14, .16, 3400, .18); souffle(.3, .2, 2200, .2); },
    vent() { souffle(0, .5, 700, .3); souffle(.12, .5, 1200, .16); },
    souffle() { note(150, 0, .5, 'sine', .07, 110); note(190, .7, .6, 'sine', .06, 130); },
    pop() { note(300, 0, .14, 'sine', .16, 620); },
    oups() { note(392, 0, .16, 'sine', .12); note(330, .15, .26, 'sine', .12); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); },
    trouve() { [784, 988, 1175, 1568].forEach((f, i) => note(f, i * .07, .34, 'sine', .12)); note(2093, .3, .5, 'sine', .06); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    tampon() { note(120, 0, .2, 'sine', .3, 50); souffle(0, .09, 900, .3); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); },
    coucou() { note(659, 0, .28, 'sine', .16); note(523, .34, .4, 'sine', .16); },
    toc() { for (let i = 0; i < 7; i++) { note(900, i * .06, .035, 'square', .06, 500); souffle(i * .06, .03, 1500, .14); } },
    hou() { note(392, 0, .35, 'sine', .14, 370); note(349, .5, .14, 'sine', .12); note(349, .7, .6, 'sine', .14, 330); },
    piou() { const f = 2200 + Math.random() * 1200; note(f, 0, .09, 'sine', .035, f * 1.25); note(f * 1.1, .12, .08, 'sine', .03, f * .9); if (Math.random() < .5) note(f * 1.2, .24, .1, 'sine', .03, f * 1.4); }
  };
  const criDe = a => ({ coucou: sons.coucou, pic: sons.toc, chouette: sons.hou })[a];
  let ambiance = 0;
  function oiseaux() { clearTimeout(ambiance); ambiance = setTimeout(() => { if (!memo.muet && ctx && !document.hidden && saisonIci !== 'hiver' && !speechOccupe()) sons.piou(); oiseaux(); }, 3500 + Math.random() * 6000); }

  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); speechSynthesis.addEventListener && speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const speechOccupe = () => { try { return speechSynthesis.speaking; } catch (e) { return false; } };
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(texte) {
    if (memo.muet || !('speechSynthesis' in window) || !texte) return;
    try { speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === '4' ? .88 : .95; u.pitch = 1.1; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }

  /* ---------- Écrans ---------- */
  let minuteries = [];
  const plusTard = (f, ms) => { const m = setTimeout(f, ms); minuteries.push(m); return m; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; taire(); };
  const ICONES = {
    printemps: '<svg viewBox="0 0 40 40"><g fill="#ff9ec4"><circle cx="20" cy="9" r="7"/><circle cx="31" cy="17" r="7"/><circle cx="27" cy="30" r="7"/><circle cx="13" cy="30" r="7"/><circle cx="9" cy="17" r="7"/></g><circle cx="20" cy="20" r="6.5" fill="#ffd447"/></svg>',
    ete: '<svg viewBox="0 0 40 40"><g stroke="#ffb52e" stroke-width="3.6" stroke-linecap="round"><path d="M20 2v6M20 32v6M2 20h6M32 20h6M7 7l4.5 4.5M28.5 28.5 33 33M7 33l4.5-4.5M28.5 11.5 33 7"/></g><circle cx="20" cy="20" r="9.5" fill="#ffd447"/></svg>',
    automne: '<svg viewBox="0 0 40 40"><path d="M20 38V24" stroke="#8a5a36" stroke-width="3" stroke-linecap="round"/><path d="M20 28Q8 30 8 22 0 20 5 13 0 6 9 6 10 0 20 0 30 0 31 6 40 6 35 13 40 20 32 22 32 30 20 28Z" fill="#e8843a"/><path d="M20 26V6M20 18l-8-6M20 18l8-6" stroke="#b9531f" stroke-width="2" fill="none" stroke-linecap="round"/></svg>',
    hiver: '<svg viewBox="0 0 40 40"><g stroke="#6fb4e8" stroke-width="3.2" stroke-linecap="round" fill="none"><path d="M20 3v34M5.3 11.5l29.4 17M5.3 28.5l29.4-17"/><path d="M15 6l5 5 5-5M15 34l5-5 5 5M4 18l7 1.5L9 12M36 22l-7-1.5 2 6.500M9 28l2-6.500L4 23M31 12l-2 6.500L36 17"/></g></svg>',
    dodo: '<svg viewBox="0 0 40 40"><path d="M27 22A12 12 0 1 1 15 7a10 10 0 0 0 12 15Z" fill="#f2c14e"/><path d="M24 6h8l-8 9h8M31 19h6l-6 7h6" fill="none" stroke="#5b6fb0" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    envol: '<svg viewBox="0 0 40 40"><circle cx="30" cy="30" r="7" fill="#ffd447"/><path d="M3 20q7-9 14-3 7-10 16-5-9 1-12 9-5-5-18-1Z" fill="#26397a"/><path d="M8 32 20 26m0 0-6-1m6 1-2 6" fill="none" stroke="#e8743b" stroke-width="2.8" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    traces: '<svg viewBox="0 0 40 40"><g fill="#6b4a3a"><ellipse cx="11" cy="27" rx="5" ry="6"/><circle cx="5" cy="18" r="2.6"/><circle cx="10" cy="15" r="2.6"/><circle cx="16" cy="17" r="2.6"/><ellipse cx="28" cy="18" rx="5" ry="6"/><circle cx="22" cy="9" r="2.6"/><circle cx="27" cy="6" r="2.6"/><circle cx="33" cy="8" r="2.6"/></g><path d="M3 37h34" stroke="#bfd6f2" stroke-width="3" stroke-linecap="round"/></svg>',
    reveil: '<svg viewBox="0 0 40 40"><path d="M3 20Q20 3 37 20 20 37 3 20Z" fill="#fff" stroke="#5b6fb0" stroke-width="2.6" stroke-linejoin="round"/><circle cx="20" cy="20" r="7.5" fill="#6b4a3a"/><circle cx="22.500" cy="17.500" r="2.6" fill="#fff"/></svg>',
    coche: '<svg viewBox="0 0 24 24"><path d="M5 12.500l4.500 4.500L19 7" fill="none" stroke="currentColor" stroke-width="3.6" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    loupe: '<svg class="loupe-dessin" viewBox="0 0 100 130" aria-hidden="true"><path d="M66 78 88 116" stroke="#8a4f22" stroke-width="13" stroke-linecap="round"/><path d="M72 88 86 112" stroke="#c9762e" stroke-width="5" stroke-linecap="round"/><circle cx="46" cy="46" r="38" fill="rgba(215,240,255,.28)" stroke="#f2c14e" stroke-width="9"/><circle cx="46" cy="46" r="42.500" fill="none" stroke="#b9832a" stroke-width="2"/><path d="M24 36a24 24 0 0 1 20-14" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/></svg>',
    paquet: '<svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e8743b" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3f78c4" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fbf3e0" stroke="#2f3a2a" stroke-width="3"/><path d="M40 28l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2c14e" stroke="#2f3a2a" stroke-width="2.4" stroke-linejoin="round"/><path d="M24 78h32" stroke="#2f3a2a" stroke-width="3" stroke-linecap="round"/></svg>'
  };

  function montrer(ecran) {
    toutArreter();
    document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(e => { $('#' + e).hidden = e !== ecran; });
    $('#btn-carte').hidden = ecran === 'accueil'; $('#btn-carnet').hidden = ecran === 'accueil'; $('#reecouter').hidden = ecran !== 'carte' || age !== '4' || !window.speechSynthesis;
    $('#btn-carte span').textContent = ecran === 'carte' ? 'Accueil' : 'Saisons';
    $('#btn-carte').setAttribute('aria-label', ecran === 'carte' ? 'Retour à l’accueil' : 'Retour à la carte des saisons');
    if (ecran !== 'jeu') $('#barre-centre').innerHTML = '';
    majCarnet();
  }
  const majCarnet = () => { if (age) $('#compte-carnet').textContent = trouves().length + '/' + animauxDuCarnet().length; };

  /* Accueil : la loupe se promène sur les animaux */
  function accueil() {
    const liste = ['renard', 'chouette', 'herisson', 'ecureuil', 'blaireau', 'mesange', 'lapin']; let i = Math.floor(Math.random() * liste.length);
    const v = $('#vedette'); v.innerHTML = '<div class="vedette-rond"><div class="vedette-animal"></div></div>' + ICONES.loupe;
    const tourner = () => { const a = $('.vedette-animal', v); a.classList.remove('entre'); void a.offsetWidth; a.innerHTML = D.animal(liste[i++ % liste.length]); a.classList.add('entre'); };
    tourner(); setInterval(() => { if (document.body.dataset.ecran === 'accueil' && !document.hidden) tourner(); }, 3200);
  }

  const ditCarte = () => enquetes().every(estFait) ? 'Toutes les enquêtes sont résolues ! Tu peux rejouer celle que tu veux.' : 'Choisis une enquête : touche une image.';
  function carte() {
    montrer('carte'); document.body.dataset.serie = age;
    document.body.dataset.marche = marche;
    $('#marches').innerHTML = ETAPES.map((x, e) => '<button type="button" class="marche' + (finie(e) ? ' faite' : '') + (e === marche ? ' ici' : '') + '" data-e="' + e + '" aria-pressed="' + (e === marche) + '" aria-label="' + nomEtape(e) + '">' + (e || '★') + '</button>').join('');
    const prochaine = enquetes().find(q => !estFait(q));
    $('#saisons').innerHTML = F.SAISONS.map(s => {
      const qs = enquetes().filter(q => q.saison === s.id), finie = qs.every(estFait);
      return '<section class="saison s-' + s.id + (finie ? ' finie' : '') + '" data-saison="' + s.id + '"><header>' + ICONES[s.id] + '<h3>' + s.nom + '</h3>' + (finie ? '<span class="ruban">' + ICONES.coche + '</span>' : '') + '</header><div class="liste">' +
        qs.map(q => '<button class="enquete' + (estFait(q) ? ' faite' : '') + (q === prochaine ? ' prochaine' : '') + '" data-id="' + q.id + '" aria-label="' + (estFait(q) ? 'Enquête résolue : ' + nomDe(q.animal) : 'Enquête à mener') + (q.titre ? ', ' + q.titre : '') + '">' +
          '<span class="medaillon">' + D.animal(q.animal) + '<i class="mystere">?</i><i class="ok">' + ICONES.coche + '</i></span>' + (q.titre ? '<span class="genre">' + q.titre + '</span>' : '') + '</button>').join('') + '</div></section>';
    }).join('');
    $$('#saisons .saison').forEach(sec => { const va = () => mettreSaison(sec.dataset.saison); sec.addEventListener('pointerenter', va); sec.addEventListener('focusin', va); });
    $$('#saisons .enquete').forEach(b => { b.onclick = () => { audio(); sons.clic(); lancer(enquetes().find(q => q.id === b.dataset.id)); }; });
    if (prochaine) mettreSaison(prochaine.saison);
    if (age === '4') dire(ditCarte());
  }

  /* ---------- Outils de jeu ---------- */
  let Q = null, scene = null, essai = {}, pause = false;
  // Après une erreur, les réponses se reposent un instant : le temps d'écouter l'explication, et toucher partout au hasard ne fait rien gagner.
  const souffler = ms => { pause = true; plusTard(() => { pause = false; }, ms); };
  function consigne(texte, image, muet) {
    $('#consigne-txt').textContent = texte.replace(/ ([:;!?»])/g, '\u00a0$1'); $('#consigne-img').innerHTML = image || ''; $('#consigne-img').hidden = !image;
    const c = $('#consigne'); c.classList.remove('saute'); void c.offsetWidth; c.classList.add('saute');
    c.dataset.texte = texte; if (!muet) dire(texte);
  }
  function info(texte, classe) { // une petite bulle d'aide, sous le jeu
    let b = $('.bulle-info', scene); if (!b) { b = document.createElement('p'); b.className = 'bulle-info'; b.setAttribute('role', 'status'); scene.appendChild(b); }
    b.className = 'bulle-info ' + (classe || ''); b.textContent = texte; void b.offsetWidth; b.classList.add('visible'); dire(texte);
  }
  // Faire glisser un élément vers une cible (au doigt ou à la souris) ; un simple appui appelle surAppui.
  function glissable(elm, opt) {
    let depart = null, bouge = false, survol = null;
    const sous = (x, y) => document.elementsFromPoint(x, y).find(e => e !== elm && e.matches && e.matches(opt.cibles) && !e.disabled && !e.classList.contains('eteinte'));
    elm.addEventListener('pointerdown', e => {
      if (elm.classList.contains('fixe') || (e.button && e.button !== 0)) return;
      depart = { x: e.clientX, y: e.clientY }; bouge = false; try { elm.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } audio();
    });
    elm.addEventListener('pointermove', e => {
      if (!depart) return; const dx = e.clientX - depart.x, dy = e.clientY - depart.y;
      if (!bouge && Math.hypot(dx, dy) > 8) { bouge = true; elm.classList.add('porte'); }
      if (!bouge) return;
      elm.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.08)';
      const c = sous(e.clientX, e.clientY); if (c !== survol) { if (survol) survol.classList.remove('survol'); survol = c || null; if (survol) survol.classList.add('survol'); }
    });
    const fin = e => {
      if (!depart) return; depart = null; if (survol) survol.classList.remove('survol'); survol = null;
      if (!bouge) { if (e.type === 'pointerup' && opt.surAppui) opt.surAppui(); return; }
      elm.dataset.glisse = '1'; setTimeout(() => { delete elm.dataset.glisse; }, 60);
      const c = e.type === 'pointerup' ? sous(e.clientX, e.clientY) : null;
      const garde = c && opt.surDepot(c);
      elm.classList.remove('porte'); if (!garde) elm.style.transform = '';
    };
    elm.addEventListener('pointerup', fin); elm.addEventListener('pointercancel', fin);
  }
  const versCentre = (elm, cible, echelle) => { const a = elm.getBoundingClientRect(), b = cible.getBoundingClientRect(); elm.style.transform = 'translate(' + (b.left + b.width / 2 - a.left - a.width / 2) + 'px,' + (b.top + b.height / 2 - a.top - a.height / 2) + 'px) scale(' + (echelle || 1) + ')'; };

  function lancer(q) {
    Q = q; pause = false; rates = 0; surTaille = null; mettreSaison(q.saison); montrer('jeu'); scene = $('#scene'); scene.className = 'scene'; scene.innerHTML = '';
    const qs = enquetes().filter(z => z.saison === q.saison), s = F.SAISONS.find(z => z.id === q.saison);
    $('#barre-centre').innerHTML = '<span class="pastille s-' + s.id + '">' + ICONES[s.id] + '<b>' + s.nom + '</b></span><span class="points">' + qs.map(z => '<i class="' + (z === q ? 'ici' : estFait(z) ? 'fait' : '') + '"></i>').join('') + '</span>';
    essai = { etape: q.type || '' };
    if (q.pourquoi) q.choix = melange([q.animal].concat(melange(Object.keys(q.pourquoi)).slice(0, 2)));   // deux faux suspects tirés au sort, dans un ordre qui change
    if (q.type === 'geste') jeuGeste(q); else if (age === '4') jeuCherche(q); else ({ empreintes: jeuEmpreintes, indices: jeuIndices, tri: jeuTri, chaine: jeuChaine, grand: jeuGrand })[q.type](q);
  }

  /* ---------- Les enquêtes où l'on agit (gestes.js) ---------- */
  function jeuGeste(q) {
    window.GestesForet[q.geste](q, {
      scene: scene, consigne: consigne, dire: dire, sons: sons, audio: audio, plusTard: plusTard, souffler: souffler, enPause: () => pause, glissable: glissable, versCentre: versCentre, typo: typo, loupe: ICONES.loupe, saison: mettreSaison, terminer: terminer,
      etat: o => { essai = o; }, surTaille: f => { surTaille = f; }, rate: doux => { if (!doux) rates++; sons.oups(); }
    });
  }

  /* ---------- 4 ans, étape 1 : où se cache l'animal ? ---------- */
  const HAUT = { herisson: 25, mesange: 20, grenouille: 27, blaireau: 16, chouette: 9, chevreuil: 4, ecureuil: 4, renard: 3 }; // le vide au-dessus de chaque dessin, en centièmes
  function jeuCherche(q) {
    const types = melange(D.listes.cachettes), bon = Math.floor(Math.random() * types.length), leurres = melange(['champignon', 'gland', 'noisette', 'ver', 'feuilleChene']);
    let erreurs = 0, fini = false; essai = { etape: 'cherche', bon: bon };
    scene.classList.add('sc-cherche');
    scene.innerHTML = '<div class="cachettes">' + types.map((t, i) => '<button class="cachette-bouton t-' + t + '" data-i="' + i + '" aria-label="Cachette : regarder ici">' +
      '<span class="derriere">' + (i === bon ? '<span class="cache-animal" style="margin-bottom:' + ((HAUT[q.animal] || 0) * .5) + '%">' + D.animal(q.animal) + '</span>' : '<span class="leurre">' + D.objet(leurres[i % leurres.length]) + '</span>') + '</span>' + D.cachette(t) + '</button>').join('') + '</div><div class="loupe" id="loupe">' + ICONES.loupe + '</div>';
    const loupe = $('#loupe');
    const loupeVers = (x, y) => { const r = scene.getBoundingClientRect(); loupe.style.transform = 'translate(' + (x - r.left) + 'px,' + (y - r.top) + 'px)'; loupe.classList.add('visible'); };
    scene.onpointermove = e => { if (e.pointerType === 'mouse' && !fini) { loupe.classList.remove('douce'); loupeVers(e.clientX, e.clientY); } };
    consigne(marche ? 'Où se cache ' + A[q.animal].le + ' ? Cherche avec ta loupe : touche les cachettes !' : 'Touche les cachettes pour trouver ' + A[q.animal].le + '.', D.animal(q.animal));
    $$('.cachette-bouton', scene).forEach(b => {
      b.onclick = () => {
        if (fini || pause || b.classList.contains('fouille') || b.classList.contains('vide')) return;
        souffler(650);   // une cachette à la fois
        const r = b.getBoundingClientRect(); loupe.classList.add('douce'); loupeVers(r.left + r.width / 2, r.top + r.height * .45);
        audio(); sons.fouille(); b.classList.add('fouille');
        plusTard(() => {
          b.classList.remove('fouille');
          if (+b.dataset.i === bon) {
            fini = true; b.classList.remove('aide'); b.classList.add('trouve'); sons.trouve(); const cri = criDe(q.animal); if (cri) plusTard(cri, 500);
            $$('.cachette-bouton', scene).forEach(z => { z.disabled = true; });
            consigne('Bravo ! Tu as trouvé ' + A[q.animal].le + ' !', D.animal(q.animal));
            plusTard(() => { loupe.classList.remove('visible'); }, 600);
            plusTard(() => etapeAssocie(q), 2600);
          } else {
            erreurs++; b.classList.add('vide'); b.disabled = true; sons.pop();
            if (erreurs === 1) consigne('Personne ici ! Cherche encore ' + A[q.animal].le + '.', D.animal(q.animal));
            if (erreurs >= 2) { const c = $('.cachette-bouton[data-i="' + bon + '"]', scene); c.classList.add('aide'); if (erreurs === 2) consigne('Regarde bien : quelque chose dépasse et bouge !', D.animal(q.animal)); }
          }
        }, 650);
      };
    });
  }

  /* ---------- 4 ans, étape 2 : son abri ou son repas ---------- */
  function etapeAssocie(q) {
    const abri = q.genre === 'abri', options = melange([q.bon].concat(melange(Object.keys(q.autres)).slice(0, 2))); let fini = false, erreurs = 0;
    essai = { etape: 'associe', bon: q.bon }; scene.onpointermove = null; scene.className = 'scene sc-associe ' + (abri ? 'g-abri' : 'g-repas');
    scene.innerHTML = '<div class="duo"><div class="heros" id="heros" tabindex="-1">' + D.animal(q.animal) + '</div><div class="options">' +
      options.map(o => '<button class="option" data-o="' + o + '" aria-label="' + nomDe(o) + '"><span class="option-img">' + (abri ? D.abri(o) : D.objet(o)) + '</span><span class="option-nom">' + nomDe(o) + '</span><i class="doigt" aria-hidden="true"></i></button>').join('') + '</div></div>';
    const heros = $('#heros');
    // à 4 ans on ne lit pas : la voix nomme aussi les trois images
    const noms = options.map(o => (O[o] || A[o]).le || nomDe(o).charAt(0).toLowerCase() + nomDe(o).slice(1));
    consigne(q.question, D.animal(q.animal), true); $('#consigne').dataset.texte = q.question + ' ' + maj(noms[0]) + ', ' + noms[1] + ' ou ' + noms[2] + ' ?'; dire($('#consigne').dataset.texte);
    const repondre = b => {
      if (fini || pause || b.classList.contains('eteinte')) return false;
      if (b.dataset.o === q.bon) {
        fini = true; sons.bon(); b.classList.remove('aide'); b.classList.add('juste'); heros.classList.add('fixe');
        $$('.option', scene).forEach(z => { if (z !== b) z.classList.add('eteinte'); z.disabled = true; });
        if (abri) { heros.classList.add('rentre'); versCentre(heros, $('.option-img', b), .5); }
        else { const img = $('.option-img', b); img.classList.add('vole'); versCentre(img, heros, .7); plusTard(() => { img.classList.add('mange'); heros.classList.add('miam'); sons.pop(); }, 650); heros.style.transform = ''; }
        plusTard(() => terminer(q), 1700);
        return true;
      }
      // l'aide : d'abord la raison, dite à voix haute ; à la deuxième erreur, la bonne image brille
      erreurs++; rates++; sons.oups(); souffler(1800); b.classList.add('faux'); plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); b.disabled = true; }, 600);
      if (erreurs >= 2) $('.option[data-o="' + q.bon + '"]', scene).classList.add('aide');
      consigne(q.autres[b.dataset.o] + (erreurs >= 2 ? ' Regarde l’image qui brille.' : ' Cherche une autre image.'), D.animal(q.animal), true); $('#consigne').dataset.texte = $('#consigne-txt').textContent + ' ' + q.question; dire($('#consigne-txt').textContent);
      return false;
    };
    $$('.option', scene).forEach(b => { b.onclick = () => { audio(); repondre(b); }; });
    glissable(heros, { cibles: '.option', surDepot: repondre });
  }

  /* ---------- 7 ans : empreintes et indices, puis « qui est-ce ? » ---------- */
  function listeChoix(q, surJuste) {
    return {
      html: '<div class="choix-liste" id="choix-liste">' + q.choix.map(a => '<button class="choix" data-a="' + a + '"><span class="choix-img">' + D.animal(a) + '</span><span class="choix-nom">' + nomDe(a) + '</span></button>').join('') + '</div>',
      brancher() {
        let fini = false;
        $$('.choix', scene).forEach(b => {
          b.onclick = () => {
            if (fini || pause || b.classList.contains('eteinte')) return; audio();
            if (b.dataset.a === q.animal) { fini = true; sons.bon(); b.classList.add('juste'); $$('.choix', scene).forEach(z => { z.disabled = true; if (z !== b) z.classList.add('eteinte'); }); surJuste(b); return; }
            rates++; sons.oups(); souffler(1500); b.classList.add('faux'); plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); b.disabled = true; }, 600);
            const e = A[b.dataset.a].empreinte, comparer = q.type === 'empreintes' && e;
            const z = $('#compare'); z.innerHTML = (comparer ? '<span class="compare-img sol-' + q.sol + '">' + D.empreinte(e) + '</span>' : '<span class="compare-img nu">' + D.animal(b.dataset.a) + '</span>') + '<span><b>' + (comparer ? 'L’empreinte ' + A[b.dataset.a].du : maj(A[b.dataset.a].le)) + '</b>' + q.pourquoi[b.dataset.a] + '</span>';
            z.hidden = false; z.classList.remove('visible'); void z.offsetWidth; z.classList.add('visible'); dire('Pas tout à fait. ' + q.pourquoi[b.dataset.a]);
          };
        });
      }
    };
  }

  function piste(q) { // une suite d'empreintes qui traverse le sol
    const groupe = q.animal === 'lapin' || q.animal === 'ecureuil', pas = groupe ? 150 : 84, t = groupe ? 76 : 50; let s = '';
    for (let i = 0, x = 40; x < 960; i++, x += pas) {
      const y = 150 - Math.sin((x - 40) / 920 * Math.PI) * 70 + (groupe ? 0 : (i % 2 ? 17 : -17)), pente = -Math.cos((x - 40) / 920 * Math.PI) * 70 * Math.PI / 920;
      s += '<g transform="translate(' + x + ' ' + y.toFixed(1) + ') rotate(' + (90 + Math.atan(pente) * 57.3).toFixed(1) + ') scale(' + (t / 100) + ') translate(-50 -50)">' + D.empreinteBrute(q.animal) + '</g>';
    }
    return '<svg class="piste-dessin" viewBox="0 0 1000 240" aria-hidden="true"><path class="bande" d="M10 160Q500 20 990 160" /><g class="marques" fill="currentColor">' + s + '</g></svg>';
  }

  function jeuEmpreintes(q) {
    scene.classList.add('sc-piste', 'sol-' + q.sol);
    scene.innerHTML = '<button class="piste" id="piste" aria-label="Regarder les empreintes à la loupe">' + piste(q) + '<span class="loupe posee">' + ICONES.loupe + '</span></button>';
    consigne('Des empreintes dans la ' + q.sol + ' ! Touche-les pour les regarder à la loupe.', '<span class="mini-loupe">' + ICONES.loupe + '</span>');
    $('#piste').onclick = () => {
      audio(); sons.trouve(); $('#piste').classList.add('zoom');
      plusTard(() => {
        const choix = listeChoix(q, () => { $('.lentille', scene).classList.add('resolue'); $('#lentille-animal').innerHTML = D.animal(q.animal); plusTard(() => terminer(q), 1500); });
        scene.className = 'scene sc-enquete sol-' + q.sol;
        scene.innerHTML = '<div class="enquete7"><div class="observer"><div class="lentille"><div class="verre sol-' + q.sol + '">' + D.empreinte(q.animal) + '<div class="lentille-animal" id="lentille-animal"></div></div></div>' +
          '<ul class="puces">' + q.indices.map((t, i) => '<li style="--i:' + i + '">' + t + '</li>').join('') + '</ul></div>' +
          '<div class="repondre"><p class="question">Qui est passé par là ?</p>' + choix.html + '<div class="compare" id="compare" role="status" hidden></div></div></div>';
        choix.brancher();
        consigne('Observe bien l’empreinte. ' + q.indices.join('. ') + '. Qui est passé par là ?', '<span class="mini-loupe">' + ICONES.loupe + '</span>');
        $('#consigne-txt').textContent = 'Observe bien l’empreinte. Qui est passé par là ?';
      }, 700);
    };
  }

  function jeuIndices(q) {
    const choix = listeChoix(q, () => { $('.lentille', scene).classList.add('resolue'); $('#lentille-animal').innerHTML = D.animal(q.animal); $('#verre-dessin').innerHTML = ''; plusTard(() => terminer(q), 1500); });
    const dessin = ind => ind.empreinte ? D.empreinte(ind.empreinte) : D.objet(ind.dessin); let vus = 0;
    scene.classList.add('sc-enquete', 'sc-indices');
    scene.innerHTML = '<div class="enquete7"><div class="observer"><div class="lentille"><div class="verre"><div id="verre-dessin" class="verre-dessin"><b class="grand-mystere">?</b></div><div class="lentille-animal" id="lentille-animal"></div></div></div>' +
      '<p class="legende" id="legende">Touche un indice</p><div class="indices-rang">' + q.indices.map((ind, i) => '<button class="indice" data-i="' + i + '" aria-label="Indice ' + (i + 1) + '"><span>' + dessin(ind) + '</span><i>' + (i + 1) + '</i></button>').join('') + '</div></div>' +
      '<div class="repondre attente"><p class="question">Qui a laissé ces indices ?</p>' + choix.html + '<div class="compare" id="compare" role="status" hidden></div></div></div>';
    choix.brancher(); $$('.choix', scene).forEach(b => { b.disabled = true; });
    consigne('Trois indices ont été trouvés dans la forêt. Touche-les un par un pour les regarder à la loupe.', '<span class="mini-loupe">' + ICONES.loupe + '</span>');
    $$('.indice', scene).forEach(b => {
      b.onclick = () => {
        audio(); sons.pose(); const ind = q.indices[+b.dataset.i];
        $$('.indice', scene).forEach(z => z.classList.toggle('ici', z === b));
        const v = $('#verre-dessin'); v.innerHTML = dessin(ind); v.classList.remove('entre'); void v.offsetWidth; v.classList.add('entre');
        $('#legende').textContent = ind.txt; dire(ind.txt);
        if (!b.classList.contains('vu')) { b.classList.add('vu'); vus++; }
        if (vus === q.indices.length && $('.repondre', scene).classList.contains('attente')) {
          $('.repondre', scene).classList.remove('attente'); $$('.choix', scene).forEach(z => { z.disabled = false; });
          plusTard(() => consigne('Tu as tous les indices. Qui les a laissés ?', '<span class="mini-loupe">' + ICONES.loupe + '</span>'), 2600);
        }
      };
    });
  }

  /* ---------- 7 ans : trier (l'hiver) et ordonner (la chaîne alimentaire) ---------- */
  // Des cartes à poser sur des cases : en glissant, ou en touchant la carte puis la case.
  function cartesEtCases(selCarte, selCase, essayer) {
    let choisie = null;
    const choisir = c => { if (choisie) choisie.classList.remove('choisie'); choisie = c; if (c) { c.classList.add('choisie'); sons.clic(); } };
    $$(selCarte, scene).forEach(c => {
      glissable(c, { cibles: selCase, surDepot: cible => { choisir(null); return essayer(c, cible); }, surAppui: () => choisir(choisie === c ? null : c) });
      c.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); choisir(choisie === c ? null : c); } });
    });
    $$(selCase, scene).forEach(k => { k.addEventListener('click', () => { if (!choisie) return; const c = choisie; choisir(null); essayer(c, k); }); });
  }
  const refuser = c => { rates++; sons.oups(); c.style.transform = ''; c.classList.remove('refus'); void c.offsetWidth; c.classList.add('refus'); };

  function jeuTri(q) {
    const cartes = melange(q.cartes), erreurs = {}; let reste = cartes.length;
    scene.classList.add('sc-planche', 'sc-tri');
    scene.innerHTML = '<div class="planche"><div class="cartes-rang" id="rang">' + cartes.map(c => '<div class="carte-animal" role="button" tabindex="0" data-a="' + c.a + '" aria-label="' + nomDe(c.a) + '">' + D.animal(c.a) + '<span>' + nomDe(c.a) + '</span></div>').join('') + '</div>' +
      '<div class="bacs n' + q.bacs.length + '">' + q.bacs.map(b => '<button class="bac b-' + b.id + '" data-b="' + b.id + '"><span class="bac-tete">' + ICONES[b.icone] + '<span><b>' + b.nom + '</b><small>' + b.sous + '</small></span></span><span class="bac-dedans"></span></button>').join('') + '</div></div>';
    consigne(q.question + ' Glisse chaque animal dans la bonne case.', D.animal(q.animal));
    cartesEtCases('.carte-animal', '.bac', (carte, bac) => {
      const c = q.cartes.find(z => z.a === carte.dataset.a);
      if (bac.dataset.b === c.bac) {
        sons.bon(); carte.classList.add('fixe', 'rangee'); carte.classList.remove('porte'); carte.style.transform = ''; carte.removeAttribute('tabindex'); $('.bac-dedans', bac).appendChild(carte);
        $$('.bac', scene).forEach(z => z.classList.remove('aide')); bac.classList.remove('bravo'); void bac.offsetWidth; bac.classList.add('bravo');
        info(c.aide, 'bonne');
        if (--reste === 0) plusTard(() => terminer(q), 3200);
        return true;
      }
      erreurs[c.a] = (erreurs[c.a] || 0) + 1; refuser(carte); info(erreurs[c.a] > 1 ? c.aide : 'Un indice : ' + c.piste.charAt(0).toLowerCase() + c.piste.slice(1), 'aide-txt');
      if (erreurs[c.a] >= 2) $('.bac[data-b="' + c.bac + '"]', scene).classList.add('aide');
      return false;
    });
  }

  function jeuChaine(q) {
    let cartes = melange(q.maillons); if (cartes.join() === q.maillons.join()) cartes.reverse();
    let reste = q.maillons.length, erreurs = 0;
    const dessin = id => D.objet(id);
    scene.classList.add('sc-planche', 'sc-chaine');
    scene.innerHTML = '<div class="planche"><div class="chaine">' + q.maillons.map((m, i) => (i ? '<span class="fleche"><small>est mangé par</small><svg viewBox="0 0 60 24"><path d="M3 12h46m-12-9 13 9-13 9" fill="none" stroke="currentColor" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/></svg></span>' : '') +
      '<button class="maillon" data-i="' + i + '" aria-label="Case ' + (i + 1) + '"><i class="numero">' + (i + 1) + '</i>' + (i === 0 ? '<span class="fantome">' + D.objet(q.maillons[0]) + '</span>' : '') + '</button>').join('') + '</div>' +
      '<div class="cartes-rang" id="rang">' + cartes.map(m => '<div class="carte-animal" role="button" tabindex="0" data-m="' + m + '" aria-label="' + nomDe(m) + '">' + dessin(m) + '<span>' + nomDe(m) + '</span></div>').join('') + '</div></div>';
    consigne('Qui mange qui ? Range les cartes dans l’ordre : d’abord la plante, puis celui qui la mange.', D.animal(q.animal));
    cartesEtCases('.carte-animal', '.maillon', (carte, cas) => {
      const i = +cas.dataset.i, m = carte.dataset.m;
      if (cas.classList.contains('pleine')) { refuser(carte); return false; }
      if (q.maillons[i] === m) {
        sons.bon(); carte.classList.add('fixe', 'rangee'); carte.classList.remove('porte'); carte.style.transform = ''; carte.removeAttribute('tabindex'); cas.appendChild(carte); cas.classList.add('pleine'); cas.classList.remove('aide');
        const b = $('.bulle-info', scene); if (b) b.classList.remove('visible');
        if (--reste === 0) { $('.chaine', scene).classList.add('complete'); plusTard(() => sons.pop(), 500); plusTard(() => sons.pop(), 1000); plusTard(() => terminer(q), 2000); }
        return true;
      }
      erreurs++; refuser(carte);
      const vraie = q.maillons.indexOf(m);
      info(i === 0 ? 'Presque toutes les chaînes alimentaires commencent par une plante. Cherche-la !' : vraie === 0 ? O[m].plante + ' : sa place est au début.' : 'Cherche : qui mange ' + leDe(q.maillons[vraie - 1]) + ' ?', 'aide-txt');
      if (i === 0) $('.maillon[data-i="0"]', scene).classList.add('montre');
      if (erreurs >= 2) $('.maillon[data-i="' + vraie + '"]', scene).classList.add('aide');
      return false;
    });
  }

  /* ---------- Les enquêtes difficiles (grands.js) : des étapes, un dessin à gauche, la réponse à droite ---------- */
  const typo = t => t.replace(/ ([:;!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/ ([=−×÷]) /g, '\u00a0$1\u00a0');
  const FLECHE = '<svg viewBox="0 0 24 24"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  let surTaille = null; addEventListener('resize', () => { if (surTaille && document.body.dataset.ecran === 'jeu') surTaille(); });
  function dessinerReseau(hote, v) { // les images sont des boutons ; les flèches se tracent à la taille de l'écran
    const R = window.Grands.RESEAUX[v.reseau], couche = innerHeight <= 460 && innerWidth > innerHeight, P = {}; Object.keys(R.places).forEach(x => { const p = R.places[x]; P[x] = couche ? [100 - p[1], p[0]] : p; });   // téléphone couché : les plantes à gauche, les chasseurs à droite
    hote.innerHTML = '<svg class="fleches" aria-hidden="true"></svg>' + Object.keys(R.places).map(x => '<button type="button" class="noeud' + (v.sans === x ? ' parti' : '') + '" data-n="' + x + '" aria-pressed="false" aria-label="' + nomDe(x) + '" style="left:' + P[x][0] + '%;top:' + P[x][1] + '%"' + (v.sans === x ? ' disabled' : '') + '>' + D.objet(x) + '</button>').join('');
    const tracer = () => {
      const s = $('.fleches', hote), L = hote.clientWidth, H = hote.clientHeight, r = $('.noeud', hote).offsetWidth / 2 + 3; if (!L) return; s.setAttribute('viewBox', '0 0 ' + L + ' ' + H);
      s.innerHTML = R.fleches.map(f => {
        const a = P[f[0]], b = P[f[1]], x0 = a[0] * L / 100, y0 = a[1] * H / 100, x1 = b[0] * L / 100, y1 = b[1] * H / 100, d = Math.hypot(x1 - x0, y1 - y0), ux = (x1 - x0) / d, uy = (y1 - y0) / d, w = Math.max(6, r * .28);
        const xa = x0 + ux * r, ya = y0 + uy * r, xb = x1 - ux * (r + 2), yb = y1 - uy * (r + 2);
        return '<g class="' + (v.sans === f[0] || v.sans === f[1] ? 'coupee' : '') + '"><path d="M' + xa + ' ' + ya + 'L' + (xb - ux * w) + ' ' + (yb - uy * w) + '" fill="none"/><path class="pointe" d="M' + xb + ' ' + yb + 'L' + (xb - ux * w * 1.7 - uy * w) + ' ' + (yb - uy * w * 1.7 + ux * w) + 'L' + (xb - ux * w * 1.7 + uy * w) + ' ' + (yb - uy * w * 1.7 - ux * w) + 'Z"/></g>';
      }).join('');
    };
    tracer();
  }
  function jeuGrand(q) {
    const E = window.Grands.fabriquer(q); let i = 0; surTaille = null;
    scene.classList.add('sc-grand', 'g-' + q.genre);
    scene.innerHTML = '<div class="grand"><div class="visuel" id="visuel"></div><div class="repondre9"><p class="etape9" id="etape9"></p><div id="reponses"></div><div class="retour9" id="retour9" role="status" hidden></div><button type="button" class="gros suite9" id="suite9" hidden>Suite' + FLECHE + '</button></div></div>';
    const suite = () => { if (++i < E.length) etape(); else terminer(q); };
    $('#suite9').onclick = () => { sons.clic(); suite(); };
    const dit = (t, c) => { const z = $('#retour9'); z.className = 'retour9 ' + c; z.textContent = typo(t); z.hidden = false; void z.offsetWidth; z.classList.add('visible'); dire(t); };
    function etape() {
      const e = E[i], v = $('#visuel'), rep = $('#reponses'); let erreurs = 0, fini = false; pause = false; surTaille = null;
      essai = { etape: 'grand', i: i, n: E.length, r: e.r, bon: e.bon, fini: false };
      $('#retour9').hidden = true; $('#suite9').hidden = true; $('#etape9').textContent = (e.sur ? e.sur : 'Question ' + (i + 1) + ' sur ' + E.length);
      if (v.dataset.v !== JSON.stringify(e.v)) { v.dataset.v = JSON.stringify(e.v); v.className = 'visuel v-' + Object.keys(e.v)[0]; if (e.v.reseau) dessinerReseau(v, e.v); else v.innerHTML = window.Grands.dessiner(e.v, D); }
      else $$('.noeud', v).forEach(b => { b.className = 'noeud' + (e.v.sans === b.dataset.n ? ' parti' : ''); b.disabled = e.v.sans === b.dataset.n; b.setAttribute('aria-pressed', 'false'); });
      if (e.v.reseau) surTaille = () => { const g = $$('.noeud', v).map(b => b.className); dessinerReseau(v, e.v); $$('.noeud', v).forEach((b, k) => { b.className = g[k]; }); brancher(); };
      const gagne = () => {
        fini = true; essai.fini = true; sons.bon(); 
        if (e.vite) { dit(e.dit, 'bonne'); plusTard(suite, 1500); return; }
        dit(e.ok, 'bonne'); const s = $('#suite9'); s.hidden = false; s.firstChild.textContent = i === E.length - 1 ? 'Terminer' : 'Suite'; plusTard(() => s.focus({ preventScroll: true }), 300);
      };
      const rate = () => { erreurs++; rates++; sons.oups(); souffler(900); dit(erreurs > 1 || e.r === 'choix' && e.choix.length === 2 ? e.dit : e.aide, 'aide'); };
      function brancher() { $$('.noeud', v).forEach(b => { b.onclick = () => { if (fini || pause || e.r !== 'noeuds') return; audio(); sons.clic(); const o = !b.classList.contains('pris'); b.classList.toggle('pris', o); b.classList.remove('faux'); b.setAttribute('aria-pressed', String(o)); $('#valider9').disabled = !$$('.noeud.pris', v).length; }; }); }
      if (e.r === 'choix') {
        rep.innerHTML = '<div class="choix9 n' + e.choix.length + (e.long ? ' long' : '') + '">' + e.choix.map((c, k) => '<button type="button" class="rep9" data-k="' + k + '">' + typo(c) + '</button>').join('') + '</div>';
        $$('.rep9', rep).forEach(b => { b.onclick = () => {
          if (fini || pause || b.disabled) return; audio();
          if (e.choix[+b.dataset.k] === e.bon) { b.classList.add('juste'); $$('.rep9', rep).forEach(z => { z.disabled = true; }); gagne(); } else { b.classList.add('faux'); b.disabled = true; rate(); }
        }; });
      } else {
        rep.innerHTML = '<button type="button" class="gros valider9" id="valider9" disabled>Vérifier</button>'; brancher();
        $('#valider9').onclick = () => {
          if (fini || pause) return; audio(); const pris = $$('.noeud.pris', v).map(b => b.dataset.n);
          if (pris.length === e.bon.length && pris.every(x => e.bon.indexOf(x) >= 0)) { $$('.noeud.pris', v).forEach(b => b.classList.add('juste')); $('#valider9').hidden = true; gagne(); return; }
          rate(); $$('.noeud.pris', v).forEach(b => { if (e.bon.indexOf(b.dataset.n) < 0) { b.classList.remove('pris'); b.setAttribute('aria-pressed', 'false'); b.classList.add('faux'); } });
          if (erreurs > 1) $$('.noeud', v).forEach(b => b.classList.toggle('montre', e.bon.indexOf(b.dataset.n) >= 0)); $('#valider9').disabled = !$$('.noeud.pris', v).length;
        };
      }
      consigne(e.q, ''); $('#consigne-txt').textContent = typo(e.q);
    }
    etape();
  }

  /* ---------- Fin d'enquête : la page du carnet ---------- */
  // Par-dessus la forêt (carnet, fêtes), un bouton redit à 4 ans ce qui vient d'être dit.
  let ditVoile = '';
  const direVoile = t => { ditVoile = t; dire(t); };
  const boutonRedire = () => age === '4' && window.speechSynthesis ? '<button type="button" class="redire" data-redire aria-label="Réécouter">' + $('#redire').innerHTML + '</button>' : '';
  function pageAnimal(a, q) {
    const an = A[a], e = age !== '4' && an.empreinte;
    return '<div class="page gauche"><span class="scotch"></span><div class="vignette">' + D.animal(a) + '</div><h3 class="nom-animal">' + an.nom + '</h3>' + (e ? '<div class="trace-carnet"><span>' + D.empreinte(an.empreinte) + '</span><small>son empreinte</small></div>' : '') + '</div>' +
      '<div class="page droite">' + (q ? '<div class="tampon"><span>Enquête<br>résolue !</span></div><p class="bravo">' + q.bravo + '</p>' : '<h4 class="titre-notes">Mes notes</h4>') +
      '<ul class="faits">' + (an.faits || []).map(f => '<li>' + f + '</li>').join('') + '</ul><div class="actions" id="actions"></div></div>';
  }

  let paquetRecu = '';
  function terminer(q) {
    toutArreter();
    const deja = estFait(q);
    if (!deja) { try { if (joueur()) JR.resultat(rates <= (age === '9' ? 2 : 1)); } catch (e) { /* sans joueur */ } }   // avant noter() : la sauvegarde ferait compter la réussite deux fois
    memo.fait[age][q.id] = 1;
    const etapeFinie = finie(marche) && !memo.etapes[marche];
    if (etapeFinie) {
      memo.etapes[marche] = 1; paquetRecu = '';
      // Un paquet de Cartes des sciences par étape terminée, une seule fois par album.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquetRecu = window.Paquet.donner(age === '4' ? '4' : '7', 'foret-etape-' + marche) || ''; } catch (e) { paquetRecu = ''; }
    }
    noter(); majCarnet();
    const suivante = enquetes().find(z => !estFait(z));
    const f = $('#fin'), d = $('#fin-dedans');
    d.innerHTML = '<div class="page-double arrive' + (deja ? '' : ' nouvelle') + '">' + pageAnimal(q.animal, q) + '</div>';
    $('#actions', d).innerHTML = boutonRedire() + '<button class="gros" id="fin-suite">' + (etapeFinie ? 'Continuer' : suivante ? 'Enquête suivante' : 'Retour aux saisons') + '<svg viewBox="0 0 24 24"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg></button>' +
      (etapeFinie || !suivante ? '' : '<button class="petit" id="fin-carte">Les saisons</button>');
    f.hidden = false; f.className = 'voile ouvert s-' + q.saison;
    sons.fanfare(); plusTard(() => { sons.tampon(); Fete.lancer(110); }, 750); ditVoile = q.bravo + (age === '4' ? ' Touche le gros bouton pour continuer.' : ''); plusTard(() => dire(ditVoile), 1100);
    const cri = criDe(q.animal); if (cri) plusTard(cri, 2200);
    $('#fin-suite').onclick = () => { sons.clic(); if (etapeFinie) finDEtape(); else { fermerFin(); if (suivante) lancer(suivante); else carte(); } };
    const fc = $('#fin-carte'); if (fc) fc.onclick = () => { sons.clic(); fermerFin(); carte(); };
    plusTard(() => $('#fin-suite').focus(), 900);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; Meteo.reprendre(); };

  function finDEtape() {
    toutArreter();
    const E = ETAPES[marche], tout = ETAPES.every((x, e) => finie(e)), monter = marche < 5, d = $('#fin-dedans'), id = E.conseil, s = F.SAISONS.find(z => z.id === id);
    const texte = tout ? 'Tu as résolu toutes les enquêtes. Te voilà détective de la forêt !' : 'Tu as résolu toutes les enquêtes de cette étape !';
    d.innerHTML = '<div class="finale arrive"><div class="medaille s-' + id + '">' + ICONES[id] + '</div><h3>' + (tout ? 'Toutes les étapes !' : 'Étape terminée !') + '</h3><p>' + texte + '</p><p class="conseil">' + s.conseil + '</p>' +
      '<div class="amis">' + enquetes().map(q => q.animal).filter((a, i, t) => t.indexOf(a) === i).map((a, i) => '<span style="--i:' + i + '">' + D.animal(a) + '</span>').join('') + '</div>' +
      (paquetRecu ? '<a class="paquet" id="lien-paquet" href="' + paquetRecu + '">' + ICONES.paquet + '<span><b>Un paquet de Cartes des sciences !</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="actions">' + boutonRedire() + '<button class="gros" id="fin-suite">' + (monter ? 'Continuer' : 'Retour aux saisons') + '<svg viewBox="0 0 24 24"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg></button></div></div>';
    sons.fanfare(); Fete.lancer(160); plusTard(() => Fete.lancer(120), 700);
    ditVoile = texte + ' ' + s.conseil + (paquetRecu ? ' Tu gagnes un paquet de cartes des sciences !' : '') + (age === '4' ? ' Touche le gros bouton pour continuer.' : ''); plusTard(() => dire(ditVoile), 500);
    $('#fin-suite').onclick = () => { sons.clic(); fermerFin(); if (monter) entrer(marche + 1); else carte(); };
  }

  /* ---------- Le carnet de naturaliste ---------- */
  function ouvrirCarnet() {
    taire(); sons.clic();
    const c = $('#carnet'), d = $('#carnet-dedans'), liste = animauxDuCarnet(), ok = trouves();
    const sommaire = () => {
      d.innerHTML = '<div class="carnet-couverture arrive"><header><h2>Carnet de naturaliste</h2><p>' + ok.length + ' sur ' + liste.length + (ok.length > 1 ? ' animaux trouvés' : ' animal trouvé') + '</p><button class="fermer" id="fermer-carnet" aria-label="Fermer le carnet">' +
        '<svg viewBox="0 0 24 24"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.2" stroke-linecap="round"/></svg></button>' + boutonRedire() + '</header><div class="vignettes">' +
        liste.map((a, i) => { const v = ok.indexOf(a) >= 0; return '<button class="vignette-carnet' + (v ? ' trouvee' : '') + '" style="--i:' + i + '" data-a="' + a + '"' + (v ? '' : ' disabled') + ' aria-label="' + (v ? A[a].nom : 'Animal pas encore trouvé') + '"><span class="scotch"></span>' + D.animal(a) + '<b>' + (v ? A[a].nom : '?') + '</b></button>'; }).join('') + '</div></div>';
      $('#fermer-carnet').onclick = () => { sons.clic(); taire(); c.hidden = true; Meteo.reprendre(); };
      $$('.vignette-carnet.trouvee', d).forEach(b => { b.onclick = () => { sons.pose(); fiche(b.dataset.a); }; });
      if (age === '4') direVoile('Voici ton carnet. ' + (ok.length ? (ok.length > 1 ? 'Tu as trouvé ' + ok.length + ' animaux. Touche une image pour les écouter.' : 'Tu as trouvé un animal. Touche son image pour l’écouter.') : 'Il est encore vide.') + ' Pour fermer, touche la croix.');
    };
    const fiche = a => {
      d.innerHTML = '<div class="page-double arrive">' + pageAnimal(a, null) + '</div>';
      $('#actions', d).innerHTML = boutonRedire() + '<button class="gros" id="retour-carnet"><svg viewBox="0 0 24 24"><path d="M15 5l-7 7 7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>Le carnet</button>';
      $('#retour-carnet').onclick = () => { sons.clic(); taire(); sommaire(); };
      direVoile(A[a].nom + '. ' + (A[a].faits || []).join(' ') + (age === '4' ? ' Touche le bouton vert pour revenir au carnet.' : '')); const cri = criDe(a); if (cri) setTimeout(cri, 200);
    };
    sommaire(); c.hidden = false;
  }

  function entrer(e) { marche = e; age = ETAPES[e].serie; memo.age = age; noter(); document.body.dataset.age = age; carte(); }

  /* ---------- Démarrage ---------- */
  function majSon() { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  function demarrer() {
    planter(); Vent.lancer();
    const mois = new Date().getMonth();
    mettreSaison(mois < 2 || mois === 11 ? 'hiver' : mois < 5 ? 'printemps' : mois < 8 ? 'ete' : 'automne');
    accueil(); majSon();
    $$('.age').forEach(b => { b.onclick = () => { audio(); sons.clic(); oiseaux(); entrer(choisirMarche(b.dataset.age)); }; });
    $('#marches').onclick = e => { const b = e.target.closest('.marche'); if (!b) return; audio(); sons.clic(); entrer(+b.dataset.e); };
    $('#btn-carte').onclick = () => { sons.clic(); if (document.body.dataset.ecran === 'jeu') carte(); else montrer('accueil'); };
    $('#btn-carnet').onclick = ouvrirCarnet;
    $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.clic(); } };
    $('#reecouter').onclick = () => { audio(); dire(ditCarte()); };
    $('#redire').onclick = () => { audio(); dire($('#consigne').dataset.texte); };
    document.addEventListener('click', e => { if (e.target.closest && e.target.closest('[data-redire]')) { audio(); dire(ditVoile); } });
    document.addEventListener('keydown', e => { if (e.key === 'Escape') { if (!$('#carnet').hidden) { taire(); $('#carnet').hidden = true; Meteo.reprendre(); } } });
    document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    addEventListener('pagehide', taire);
  }
  demarrer();
  // pour les essais automatiques (outils/jouer.js) : où en est la partie, rien de plus
  window.__foret = { etat: () => ({ ecran: document.body.dataset.ecran, age: age, marche: marche, saison: saisonIci, q: Q && Q.id, essai: essai, fin: !$('#fin').hidden, carnet: !$('#carnet').hidden }) };
})();
