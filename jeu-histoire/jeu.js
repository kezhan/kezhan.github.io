/* La machine à remonter le temps : six époques à visiter, pour les enfants de 4 et 7 ans.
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
  let memo = { muet: false, fait: { 4: {}, 7: {} }, tampons: { 4: {}, 7: {} } };
  try { const lu = JSON.parse(localStorage.getItem(CLE) || '{}'); memo.muet = !!lu.muet; memo.fait = Object.assign({ 4: {}, 7: {} }, lu.fait); memo.tampons = Object.assign({ 4: {}, 7: {} }, lu.tampons); } catch (e) { /* mode privé : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '';
  const missions = () => H.MISSIONS[age] || [];
  const deEp = id => missions().filter(m => m.ep === id);
  const estFait = m => !!memo.fait[age][m.id];
  const epFinie = id => deEp(id).every(estFait);
  const epOuverte = i => i === 0 || epFinie(EP[i - 1].id);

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
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(texte) {
    if (memo.muet || !('speechSynthesis' in window) || !texte) return;
    try { speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(texte.replace(/<[^>]+>/g, '')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === '4' ? .88 : .96; u.pitch = 1.1; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }
  const duree = texte => 1500 + texte.length * 72;   // le temps de dire (ou de lire) une phrase

  /* ---------- Confettis ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let L = 0, Ht = 0, p = [], marche = 0;
    const taille = () => { const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; Ht = innerHeight; c.width = L * d; c.height = Ht * d; x.setTransform(d, 0, 0, d, 0, 0); };
    function image() {
      marche = 0; x.clearRect(0, 0, L, Ht); p = p.filter(g => g.y < Ht + 30 && g.vie > 0); if (!p.length) return;
      for (const g of p) { g.vy += .16; g.x += g.vx; g.y += g.vy; g.vx *= .99; g.a += g.va; g.vie--; x.save(); x.translate(g.x, g.y); x.rotate(g.a); x.fillStyle = g.c; x.globalAlpha = Math.min(1, g.vie / 30); x.fillRect(-g.r, -g.r * .5, g.r * 2, g.r); x.restore(); }
      marche = requestAnimationFrame(image);
    }
    return {
      lancer(n) { if (calme.matches) return; taille(); const T = ['#d9a441', '#3fc1b0', '#e2574c', '#fdf3dc', '#7a5fd0', '#f2c14e']; for (let i = 0; i < n; i++) p.push({ x: L / 2 + (Math.random() - .5) * L * .5, y: Ht * .35, vx: (Math.random() - .5) * 13, vy: -4 - Math.random() * 9, a: Math.random() * 6, va: (Math.random() - .5) * .4, r: 4 + Math.random() * 6, c: T[i % T.length], vie: 150 + Math.random() * 60 }); if (!marche) marche = requestAnimationFrame(image); },
      vider() { p = []; x.clearRect(0, 0, L, Ht); }
    };
  })();

  /* ---------- Le tunnel du temps ---------- */
  const Vortex = (() => {
    const c = $('#vortex'), x = c.getContext('2d'); let L = 0, Ht = 0, t0 = 0, marche = 0, grains = [];
    const CH = ['XII', 'I', 'II', 'III', 'IV', 'V', 'VI', 'VII', 'VIII', 'IX', 'X', 'XI'];
    const taille = () => { const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; Ht = innerHeight; c.width = L * d; c.height = Ht * d; x.setTransform(d, 0, 0, d, 0, 0); };
    function dessiner(t) {
      const cx = L / 2, cy = Ht / 2, R = Math.hypot(L, Ht) / 2;
      const f = x.createRadialGradient(cx, cy, 0, cx, cy, R); f.addColorStop(0, '#5a48b0'); f.addColorStop(.35, '#2b2468'); f.addColorStop(1, '#100d26');
      x.setLineDash([]); x.fillStyle = f; x.fillRect(0, 0, L, Ht);
      x.lineCap = 'round';
      for (let i = 0; i < 26; i++) { const a = i / 26 * 6.283 + t * .5, r1 = R * (.12 + (i % 3) * .05), r2 = R * 1.1; x.strokeStyle = 'rgba(255,225,150,' + (.04 + (i % 4) * .02) + ')'; x.lineWidth = 3 + (i % 3) * 4; x.beginPath(); x.moveTo(cx + Math.cos(a) * r1, cy + Math.sin(a) * r1); x.lineTo(cx + Math.cos(a) * r2, cy + Math.sin(a) * r2); x.stroke(); }
      for (let i = 0; i < 9; i++) {
        const p = (i / 9 + t * .42) % 1, r = R * p * p * 1.15 + 6, al = Math.min(1, p / .12) * (1 - p * .45);
        x.strokeStyle = i % 2 ? 'rgba(217,164,65,' + al + ')' : 'rgba(63,193,176,' + al + ')'; x.lineWidth = 2 + p * 12;
        x.setLineDash([r * .2, r * .1]); x.lineDashOffset = (i % 2 ? 1 : -1) * t * r * 1.4; x.beginPath(); x.arc(cx, cy, r, 0, 6.283); x.stroke();
        if (i % 3 === 0 && r > 40) {
          x.setLineDash([]); x.fillStyle = 'rgba(253,243,220,' + al * .9 + ')'; x.font = '800 ' + Math.round(r * .16) + 'px "Baloo 2", sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle';
          for (let k = 0; k < 12; k++) { const a = k / 12 * 6.283 - 1.571 - t * 1.3; x.save(); x.translate(cx + Math.cos(a) * r * .8, cy + Math.sin(a) * r * .8); x.rotate(a + 1.571); x.fillText(CH[k], 0, 0); x.restore(); }
        }
      }
      x.setLineDash([]);
      for (const g of grains) { const p = (g.p + t * g.v) % 1, r = R * p * p, a = g.a + t * .8; x.fillStyle = 'rgba(255,255,255,' + Math.min(1, p * 3) * .85 + ')'; x.beginPath(); x.arc(cx + Math.cos(a) * r, cy + Math.sin(a) * r, 1 + p * 3, 0, 6.283); x.fill(); }
    }
    function image(now) { marche = requestAnimationFrame(image); dessiner((now - t0) / 1000); }
    return {
      lancer() { taille(); grains = []; for (let i = 0; i < 70; i++) grains.push({ p: Math.random(), v: .3 + Math.random() * .5, a: Math.random() * 6.283 }); t0 = performance.now(); cancelAnimationFrame(marche); if (calme.matches) dessiner(.8); else marche = requestAnimationFrame(image); },
      arreter() { cancelAnimationFrame(marche); marche = 0; }
    };
  })();

  /* ---------- Les écrans ---------- */
  let ecran = 'accueil', enCours = null, epAffichee = '';
  function montrer(nom) {
    ecran = nom; document.body.dataset.ecran = nom; document.body.dataset.age = age;
    ['accueil', 'machine', 'jeu'].forEach(e => { $('#' + e).hidden = e !== nom; });
    $('#lien-jeux').hidden = nom === 'jeu'; $('#btn-machine').hidden = nom !== 'jeu';
    $('#btn-age').hidden = nom !== 'machine'; $('#btn-carnet').hidden = nom === 'accueil';
    if (nom !== 'jeu') { $('#barre-centre').textContent = ''; document.body.dataset.ep = ''; }
    if (nom === 'jeu') ajuster();
  }
  function majCarnet() { $('#compte-carnet').textContent = missions().filter(estFait).length; }

  function accueil() { toutArreter(); enCours = null; montrer('accueil'); }
  function choisirAge(a) { age = a; $('#btn-age').innerHTML = '<b>' + a + '</b> ans'; majCarnet(); machine(true); }

  /* ---------- Le tableau de bord de la machine ---------- */
  function machine(parle) {
    toutArreter(); enCours = null; montrer('machine');
    const tout = EP.every(e => epFinie(e.id));
    $('#titre-machine').textContent = tout ? 'Tu as visité toutes les époques !' : 'Où allons-nous ?';
    $('#epoques').innerHTML = EP.map((e, i) => {
      const ms = deEp(e.id), ouverte = epOuverte(i), finie = epFinie(e.id), prochaine = ms.find(m => !estFait(m));
      return '<div class="epoque' + (ouverte ? '' : ' fermee') + (finie ? ' finie' : '') + (ouverte && !finie ? ' active' : '') + '" data-ep="' + e.id + '">' +
        '<button class="epoque-bouton" data-ep="' + e.id + '" aria-label="' + e.nom + ', ' + e.quand + (ouverte ? '' : ' (pas encore ouverte)') + '">' +
        '<span class="hublot-mini">' + SC.scene(e.id, { mini: 1 }) + (ouverte ? '' : '<span class="verrou">' + D.icone('cadenas') + '</span>') + (finie ? '<span class="tampon-mini">Visité</span>' : '') + '</span>' +
        '<span class="epoque-nom">' + e.nom + '</span><span class="epoque-quand">' + e.quand + '</span></button>' +
        '<div class="pastilles">' + ms.map((m, k) => { const libre = ouverte && (k === 0 || estFait(ms[k - 1])); return '<button class="pastille' + (estFait(m) ? ' faite' : '') + (m === prochaine && ouverte ? ' prochaine' : '') + '" data-mission="' + m.id + '"' + (libre ? '' : ' disabled') + ' aria-label="Mission ' + (k + 1) + ' : ' + m.titre + (estFait(m) ? ' (réussie)' : '') + '">' + (estFait(m) ? '<svg viewBox="0 0 24 24"><path d="M5 12.500l4.500 4.500L19 7" fill="none" stroke="currentColor" stroke-width="3.6" stroke-linecap="round" stroke-linejoin="round"/></svg>' : (k + 1)) + '</button>'; }).join('') + '</div></div>';
    }).join('');
    if (parle && age === '4') plusTard(() => dire(tout ? 'Tu as visité toutes les époques ! Tu peux rejouer.' : 'Où allons-nous ? Touche une époque.'), 300);
  }
  $('#epoques').addEventListener('click', e => {
    const p = e.target.closest('.pastille'), b = e.target.closest('.epoque-bouton');
    if (p && !p.disabled) { sons.clic(); const m = missions().find(z => z.id === p.dataset.mission); partir(m); return; }
    if (!b) return;
    const i = EP.findIndex(z => z.id === b.dataset.ep), ep = EP[i];
    if (!epOuverte(i)) { sons.oups(); const t = 'Pour aller plus loin, termine d\'abord : ' + EP[i - 1].nom + '.'; bulleMachine(t); return; }
    sons.clic(); const ms = deEp(ep.id); partir(ms.find(m => !estFait(m)) || ms[0]);
  });
  function bulleMachine(t) { const b = $('#bulle-machine'); b.innerHTML = '<span class="aide-tete">' + D.mascotte() + '</span><p>' + t + '</p>'; b.hidden = false; b.classList.remove('visible'); void b.offsetWidth; b.classList.add('visible'); if (age === '4') dire(t); plusTard(() => { b.hidden = true; }, duree(t) + 1200); }

  /* ---------- Le voyage dans le temps ---------- */
  let voyageN = 0;
  function partir(m) { if (ecran === 'jeu' && epAffichee === m.ep) lancer(m); else voyager(epDe(m.ep), () => lancer(m)); }
  function voyager(ep, puis) {
    toutArreter(); $('#bulle-machine').hidden = true;
    const v = $('#voyage'), T = VITE ? 260 : calme.matches ? 1300 : 2900;
    $('#voyage-nom').textContent = ep.nom; const cpt = $('#voyage-compteur'); cpt.textContent = 'Aujourd\'hui';
    v.hidden = false; v.className = 'voile voyage part'; Vortex.lancer(); sons.voyage(T / 1000 * .8);
    const t0 = performance.now(); let dernier = 0;
    (function compte(now) {
      const p = Math.min(1, (now - t0) / (T * .72));
      if (p > .1) { const n = Math.round(ep.ans * Math.pow((p - .1) / .9, 2.2) / (ep.ans > 900 ? 100 : 10)) * (ep.ans > 900 ? 100 : 10); if (n !== dernier) { dernier = n; cpt.textContent = n ? 'il y a ' + n.toLocaleString('fr-FR') + ' ans' : 'Aujourd\'hui'; } }
      if (p < 1 && !v.hidden) requestAnimationFrame(compte); else cpt.textContent = maj(ep.quand);
    })(t0);
    // minuteries à part : lancer() arrête toutes les autres
    const n = ++voyageN;
    setTimeout(() => { if (n !== voyageN) return; $('#fin').hidden = true; puis(); v.classList.add('arrive'); }, T * .8);
    setTimeout(() => { if (n !== voyageN) return; v.hidden = true; Vortex.arreter(); if (age === '4' && enCours) dire(enCours.dit || enCours.consigne); }, T + (VITE ? 0 : 450));
  }

  /* ---------- La scène et ses objets ---------- */
  const hublot = $('#hublot'), tableau = $('#tableau');
  function ajuster() {
    const c = $('#cadre'), w = c.clientWidth, h = c.clientHeight; if (!w || !h) return;
    const r = Math.max(.75, Math.min(1.5, w / h)); let W = w, Hh = w / r; if (Hh > h) { Hh = h; W = h * r; }
    hublot.style.width = Math.floor(W) + 'px'; hublot.style.height = Math.floor(Hh) + 'px';
  }
  window.addEventListener('resize', ajuster);
  let surObjet = null, verrou = false, modeTableau = false;
  function poser(liste) {
    const places = melange(SC.PLACES).slice(0, liste.length), g = $('.objets', hublot);
    const t = liste.map((o, i) => ({ o: o, p: places[i] })).sort((a, b) => a.p[1] - b.p[1]);
    g.innerHTML = t.map((z, i) => '<g class="objet" data-id="' + z.o.id + '" tabindex="0" role="button" aria-label="' + OB[z.o.id].un + '" transform="translate(' + z.p[0] + ' ' + z.p[1] + ') scale(' + z.p[2] + ')">' +
      '<g class="corps-objet" style="animation-delay:' + i * 70 + 'ms"><ellipse cx="0" cy="44" rx="34" ry="7" fill="#000" opacity=".16"/>' + D.g(z.o.id) + '</g>' + (z.o.cache ? '<g class="cachette">' + SC.CACHES[enCours.ep] + '</g>' : '') + '<circle class="touche" r="60" fill="transparent"/></g>').join('');
  }
  const viderObjets = () => { const g = $('.objets', hublot); if (g) g.innerHTML = ''; };
  hublot.addEventListener('click', e => { const o = e.target.closest('.objet'); if (o && surObjet && !verrou) surObjet(o.dataset.id, o); });
  hublot.addEventListener('keydown', e => { if (e.key !== 'Enter' && e.key !== ' ') return; const o = e.target.closest('.objet'); if (o && surObjet && !verrou) { e.preventDefault(); surObjet(o.dataset.id, o); } });
  const secouer = el => { el.classList.remove('non'); void el.getBoundingClientRect(); el.classList.add('non'); };
  const indice = el => { if (el) el.classList.add('indice'); };

  /* ---------- La bulle d'aide : elle explique, elle ne gronde jamais ---------- */
  let aideN = 0;
  function cacherAide() { aideN++; ['#aide-scene', '#aide-tableau'].forEach(s => { const a = $(s); if (!a) return; a.classList.remove('visible'); a.innerHTML = ''; if (s === '#aide-scene') a.hidden = true; }); }
  function aide(texte, o) {
    o = o || {}; cacherAide(); const n = aideN, hote = $(modeTableau ? '#aide-tableau' : '#aide-scene');
    hote.className = 'aide ' + (o.bon ? 'bon' : 'astuce'); hote.hidden = false;
    hote.innerHTML = '<span class="aide-tete">' + D.mascotte() + '</span><div class="aide-texte"><p>' + texte + '</p>' + (o.plus || '') + '</div>' +
      (o.suite ? '<button class="gros moyen" id="aide-suite">' + (o.etiquette || 'Continuer') + FLECHE + '</button>' : o.reste ? '' : '<button class="fermer" aria-label="Fermer l\'aide"><svg viewBox="0 0 24 24"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round"/></svg></button>');
    void hote.offsetWidth; hote.classList.add('visible');
    if (age === '4') dire(texte);
    if (o.suite) {
      const b = $('#aide-suite', hote); b.onclick = () => { if (n !== aideN) return; sons.clic(); cacherAide(); taire(); o.suite(); };
      if (age === '4') plusTard(() => { if (n === aideN) b.click(); }, duree(texte) + 900); else plusTard(() => { if (n === aideN) b.focus(); }, 300);
    } else if (!o.reste) {
      $('.fermer', hote).onclick = () => { if (n === aideN) cacherAide(); };
      if (age === '4') plusTard(() => { if (n === aideN) cacherAide(); }, duree(texte) + 600);
    }
    return hote;
  }
  function pions(i, n) { $('#plateau').innerHTML = '<div class="pions" aria-label="Étape ' + Math.min(i + 1, n) + ' sur ' + n + '">' + Array.from({ length: n }, (_, k) => '<i class="' + (k < i ? 'fait' : k === i ? 'ici' : '') + '"></i>').join('') + '</div>'; }

  /* ---------- Lancer une mission ---------- */
  function lancer(m) {
    toutArreter(); cacherAide(); Fete.vider(); $('#fin').hidden = true;
    enCours = m; const ep = epDe(m.ep); verrou = false; surObjet = null;
    montrer('jeu'); document.body.dataset.ep = m.ep;
    if (epAffichee !== m.ep || !$('.scene', hublot)) { hublot.innerHTML = SC.scene(m.ep) + '<div class="aide" id="aide-scene" hidden></div>'; epAffichee = m.ep; }
    viderObjets();
    $('#barre-centre').innerHTML = '<b>' + ep.nom + '</b><span>' + m.titre + '</span>';
    $('#consigne-txt').textContent = m.consigne; $('#plateau').innerHTML = '';
    modeTableau = m.type !== 'intrus' && m.type !== 'cache';
    tableau.hidden = !modeTableau; tableau.className = 'tableau t-' + m.type; $('#tableau-dedans').innerHTML = ''; hublot.classList.toggle('derriere', modeTableau);
    ajuster(); JEUX[m.type](m, ep);
    if (age === '4' && $('#voyage').hidden) plusTard(() => dire(m.dit || m.consigne), 350);
  }
  $('#redire').onclick = () => { if (enCours) { sons.clic(); dire(enCours.dit || enCours.consigne); } };

  const JEUX = {};

  /* ----- L'intrus : à 4 ans on le touche ; à 7 ans on explique pourquoi ----- */
  JEUX.intrus = (m, ep) => {
    let i = 0, erreurs = 0, mm;
    const manche = () => {
      mm = m.manches[i]; erreurs = 0; verrou = false; pions(i, m.manches.length);
      poser(melange(melange(ep.objets).slice(0, mm.n).concat(mm.intrus)).map(id => ({ id: id })));
    };
    const suivant = () => { i++; if (i < m.manches.length) { cacherAide(); manche(); } else { pions(i, i); terminer(m); } };
    surObjet = (id, el) => {
      const o = OB[id];
      if (id === mm.intrus) {
        verrou = true; sons.trouve(); el.classList.remove('indice'); el.classList.add('trouve');
        if (age === '4') { plusTard(() => el.classList.add('repart'), 500); aide('Oui ! ' + maj(o.le) + ' n\'existait pas encore ' + ep.au + '.', { bon: 1, suite: suivant }); }
        else raisons(mm, el, suivant);
      } else {
        erreurs++; sons.oups(); secouer(el);
        aide(age === '4' ? maj(o.le) + ' ? ' + o.dit + ' C\'est bien de cette époque. Cherche un objet d\'aujourd\'hui !' : '<b>' + maj(o.le) + '</b> est bien de cette époque. ' + o.fait + ' Cherche encore l\'intrus !');
        if (erreurs >= 2) indice($('.objet[data-id="' + mm.intrus + '"]', hublot));
      }
    };
    manche();
  };
  function raisons(mm, el, suivant) {
    let ratees = 0;
    const hote = aide(mm.q, { bon: 1, reste: 1, plus: '<div class="raisons">' + mm.raisons.map((r, k) => '<button class="raison" data-k="' + k + '">' + r.t + '</button>').join('') + '</div><p class="reponse" id="reponse" aria-live="polite"></p>' });
    hote.classList.add('question');
    $$('.raison', hote).forEach(b => { b.onclick = () => {
      const r = mm.raisons[+b.dataset.k];
      if (r.ok) { sons.bon(); el.classList.add('repart'); aide(mm.bravo, { bon: 1, suite: suivant }); }
      else { ratees++; sons.oups(); b.disabled = true; b.classList.add('non'); $('#reponse', hote).textContent = r.non; }
    }; });
  }

  /* ----- Cherche et trouve ----- */
  JEUX.cache = (m, ep) => {
    const reste = m.chercher.slice(); let erreurs = 0, veille = 0;
    const plateau = () => { $('#plateau').innerHTML = '<div class="a-trouver">' + m.chercher.map(id => '<span class="' + (reste.indexOf(id) < 0 ? 'trouve' : '') + '" title="' + OB[id].un + '">' + D.icone(id) + '</span>').join('') + '</div>'; };
    const coupDePouce = () => indice($('.objet[data-id="' + reste[0] + '"]', hublot));
    const veiller = () => { clearTimeout(veille); veille = plusTard(coupDePouce, 16000); };
    poser(melange(m.chercher.map(id => ({ id: id, cache: !!m.caches })).concat((m.leurres || []).map(id => ({ id: id }))))); plateau(); veiller();
    surObjet = (id, el) => {
      const o = OB[id], k = reste.indexOf(id);
      if (k >= 0) {
        reste.splice(k, 1); sons.trouve(); el.classList.remove('indice'); el.classList.add('trouve', 'pris'); plateau(); veiller();
        if (!reste.length) { verrou = true; aide('Bravo ! ' + maj(o.un) + '. ' + (age === '4' ? o.dit : o.fait), { bon: 1, suite: () => terminer(m) }); }
        else aide('Bravo ! ' + maj(o.un) + '. ' + (age === '4' ? o.dit : o.fait), { bon: 1 });
      } else if (m.chercher.indexOf(id) < 0) {
        erreurs++; sons.oups(); secouer(el);
        aide(maj(o.le) + ' ? ' + o.dit + ' Mais ce n\'est pas dans ta liste : regarde les images en haut.');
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
      const e = m.etapes[k]; pions(k, m.etapes.length); $('#q-habille').textContent = e.q;
      $('#choix').innerHTML = e.choix.map(id => '<button class="carte piece p-' + e.partie + '" data-id="' + id + '">' + D.piece(e.partie, id) + '</button>').join('');
      $$('#choix .carte').forEach(b => { b.onclick = () => {
        const id = b.dataset.id;
        if (id === e.bon) {
          sons.bon(); tenue[e.partie] = id; dessiner(); $('#mannequin').classList.remove('pop'); void $('#mannequin').offsetWidth; $('#mannequin').classList.add('pop');
          $$('#choix .carte').forEach(z => { z.disabled = true; }); b.classList.add('oui');
          aide(e.oui, { bon: 1, suite: () => { k++; if (k < m.etapes.length) etape(); else { pions(k, k); $('#choix').innerHTML = ''; $('#q-habille').textContent = m.qui + ' est prêt !'; $('#mannequin').classList.add('danse'); plusTard(() => terminer(m), 1300); } } });
        } else { sons.oups(); b.disabled = true; b.classList.add('non'); aide(e.non[id]); }
      }; });
    };
    dessiner(); etape();
  };

  /* ----- Avant / après : toucher les images de la plus ancienne à la plus récente ----- */
  JEUX.ordre = m => {
    let i = 0;
    const manche = () => {
      const mm = m.manches[i], n = mm.cartes.length; let k = 0, erreurs = 0; pions(i, m.manches.length);
      let ordre = melange(mm.cartes); if (ordre.join() === mm.cartes.join()) ordre = ordre.reverse();
      $('#tableau-dedans').innerHTML = '<div class="ordre"><div class="pioche" id="pioche">' + ordre.map(id => '<button class="carte image" data-id="' + id + '" aria-label="' + OB[id].un + '">' + D.icone(id) + '<span>' + maj(OB[id].un) + '</span></button>').join('') + '</div>' +
        '<div class="rangee"><span class="borne">Avant</span>' + mm.cartes.map((c, j) => '<div class="case" data-j="' + j + '"><b>' + (j + 1) + '</b></div>').join('<span class="vers">' + FLECHE + '</span>') + '<span class="borne">Après</span></div></div>';
      $$('#pioche .carte').forEach(b => { b.onclick = () => {
        if (b.dataset.id === mm.cartes[k]) {
          sons.pose(); const c = $('.case[data-j="' + k + '"]'); c.innerHTML = D.icone(b.dataset.id) + '<span>' + maj(OB[b.dataset.id].un) + '</span>'; c.classList.add('pleine'); b.classList.add('partie'); b.disabled = true; k++; cacherAide();
          if (k === n) { sons.bon(); aide('Bravo ! ' + mm.aide, { bon: 1, suite: () => { i++; if (i < m.manches.length) manche(); else { pions(i, i); terminer(m); } } }); }
        } else { erreurs++; sons.oups(); secouer(b); aide((k === 0 ? 'Pas tout à fait. ' : 'Presque ! ') + mm.aide); if (erreurs >= 2) indice($('#pioche .carte[data-id="' + mm.cartes[k] + '"]')); }
      }; });
    };
    manche();
  };

  /* ----- Comment on vivait : maison, nourriture, écriture, déplacements ----- */
  JEUX.vie = m => {
    let i = 0;
    const question = () => {
      const q = m.questions[i]; pions(i, m.questions.length);
      $('#tableau-dedans').innerHTML = '<div class="vie"><h3 class="question-vie"><span class="ic-cat">' + D.icone(q.ic) + '</span>' + q.q + '</h3><div class="reponses">' +
        q.choix.map((c, k) => '<button class="carte reponse' + (c.ic ? '' : ' sans') + '" data-k="' + k + '">' + (c.ic ? D.icone(c.ic) : '') + '<span>' + c.t + '</span></button>').join('') + '</div></div>';
      $$('.reponse', tableau).forEach(b => { b.onclick = () => {
        const c = q.choix[+b.dataset.k];
        if (c.ok) { sons.bon(); b.classList.add('oui'); $$('.reponse', tableau).forEach(z => { z.disabled = true; }); aide(c.plus, { bon: 1, suite: () => { i++; if (i < m.questions.length) question(); else { pions(i, i); terminer(m); } } }); }
        else { sons.oups(); b.disabled = true; b.classList.add('non'); aide(c.non); }
      }; });
    };
    question();
  };

  /* ----- La frise des époques et l'ordre des inventions : on glisse (ou on touche) chaque carte vers sa case ----- */
  function ranger(m, def) {
    const n = m.cartes.length, places = {}; let choisie = null, glisse = false;
    const pareil = (a, b) => a === b || (m.egaux || []).some(g => g.indexOf(a) >= 0 && g.indexOf(b) >= 0);
    $('#tableau-dedans').innerHTML = '<div class="frise n' + n + '"><div class="ligne"><span class="borne">Le plus ancien</span><div class="cases">' + m.cartes.map((c, j) => '<button class="case" data-j="' + j + '" aria-label="Case ' + (j + 1) + '"><b>' + (j + 1) + '</b></button>').join('') + '</div><span class="borne">Le plus récent</span></div>' +
      '<div class="pioche" id="pioche">' + melange(m.cartes).map(id => '<button class="carte image a-ranger" data-id="' + id + '" aria-label="' + def(id).nom + '">' + def(id).image + '<span>' + def(id).nom + '</span></button>').join('') + '</div></div>';
    pions(0, n);
    const choisir = b => { $$('#pioche .carte').forEach(z => z.classList.toggle('choisie', z === b && choisie !== b)); choisie = choisie === b ? null : b; $('.cases', tableau).classList.toggle('attend', !!choisie); };
    const tenter = (b, c) => {
      const id = b.dataset.id, j = +c.dataset.j; if (c.classList.contains('pleine')) return;
      if (pareil(id, m.cartes[j]) && !Object.keys(places).some(z => places[z] === id)) {
        places[j] = id; sons.pose(); c.classList.add('pleine'); c.innerHTML = def(id).image + '<span>' + def(id).nom + '</span><small>' + def(id).quand + '</small>'; c.disabled = true; b.remove(); choisie = null; $('.cases', tableau).classList.remove('attend'); cacherAide();
        const fait = Object.keys(places).length; pions(fait, n);
        if (fait === n) { sons.bon(); aide('Bravo, tout est à sa place ! ' + (m.egaux ? 'La roue et l\'écriture ont presque le même âge : un peu plus de 5 000 ans.' : ''), { bon: 1, suite: () => terminer(m) }); }
      } else {
        const vrai = m.cartes.indexOf(id); sons.oups(); secouer(b);
        aide((j > vrai ? 'Trop tard sur la frise ! ' : 'Trop tôt sur la frise ! ') + def(id).repere);
      }
    };
    $$('#pioche .carte').forEach(b => {
      b.addEventListener('click', () => { if (glisse) { glisse = false; return; } sons.clic(); choisir(b); });
      b.addEventListener('pointerdown', e => {
        if (e.button) return; const x0 = e.clientX, y0 = e.clientY; let bouge = false;
        const mv = z => { if (!bouge && Math.hypot(z.clientX - x0, z.clientY - y0) < 10) return; bouge = true; b.classList.add('vole'); b.style.transform = 'translate(' + (z.clientX - x0) + 'px,' + (z.clientY - y0) + 'px) scale(1.06)'; z.preventDefault(); };
        const fin = z => {
          window.removeEventListener('pointermove', mv); window.removeEventListener('pointerup', fin); window.removeEventListener('pointercancel', fin);
          if (!bouge) return;
          b.style.pointerEvents = 'none'; const sous = document.elementFromPoint(z.clientX, z.clientY); b.style.pointerEvents = '';
          b.classList.remove('vole'); b.style.transform = ''; const c = sous && sous.closest('.case'); if (c && b.isConnected) tenter(b, c);
          if (b.isConnected) { glisse = true; setTimeout(() => { glisse = false; }, 80); }   // le clic qui suit un glisser raté ne choisit pas la carte
        };
        window.addEventListener('pointermove', mv, { passive: false }); window.addEventListener('pointerup', fin); window.addEventListener('pointercancel', fin);
      });
    });
    $$('.case', tableau).forEach(c => { c.addEventListener('click', () => { if (choisie) tenter(choisie, c); else if (!c.classList.contains('pleine')) aide('Choisis d\'abord une carte, puis touche sa case sur la frise. Tu peux aussi la faire glisser.'); }); });
  }
  JEUX.frise = m => ranger(m, id => { const e = epDe(id); return { nom: e.court, quand: e.quand, repere: e.repere, image: '<span class="vignette">' + SC.scene(id, { mini: 1 }) + '</span>' }; });
  JEUX.inventions = m => ranger(m, id => { const v = H.INVENTIONS[id]; return { nom: v.nom, quand: v.quand, repere: v.repere, image: D.icone(v.ic) }; });

  /* ---------- Mission réussie ---------- */
  function terminer(m) {
    toutArreter(); cacherAide(); verrou = true;
    const deja = estFait(m), ep = epDe(m.ep); memo.fait[age][m.id] = 1;
    const tampon = epFinie(ep.id) && !memo.tampons[age][ep.id]; let paquet = '';
    if (tampon) {
      memo.tampons[age][ep.id] = 1;
      // Un paquet de cartes par époque terminée, une seule fois par album ; sans paquet.js, on s'en passe.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(age, 'histoire-' + ep.id) || ''; } catch (e) { paquet = ''; }
    }
    noter(); majCarnet();
    const suivante = missions().find(z => !estFait(z)), tout = !suivante, f = $('#fin'), d = $('#fin-dedans');
    d.innerHTML = '<div class="carte-fin arrive' + (deja ? '' : ' nouvelle') + '"><div class="souvenir">' + D.icone(m.souvenir) + '</div>' +
      '<h3>' + (tout && tampon ? 'Voyage terminé !' : tampon ? 'Époque visitée !' : 'Mission réussie !') + '</h3><p class="note-fin">' + m.note + '</p>' +
      (tampon ? '<div class="tampon-fin"><span class="hublot-mini">' + SC.scene(ep.id, { mini: 1 }) + '</span><span class="tampon"><b>' + ep.court + '</b><i>Visité</i></span></div>' : '') +
      (tout && tampon ? '<p class="note-fin fort">Tu as visité les six époques : te voilà grand voyageur du temps !</p>' : '') +
      (paquet ? '<a class="petit paquet" href="' + paquet + '">Un paquet de cartes t\'attend dans ton album</a>' : '') +
      '<div class="actions"><button class="gros" id="fin-suite">' + (!suivante ? 'Retour à la machine' : suivante.ep === m.ep ? 'Mission suivante' : 'Époque suivante') + FLECHE + '</button>' +
      (suivante ? '<button class="petit" id="fin-machine">La machine</button>' : '') + (age === '7' ? '<button class="petit" id="fin-carnet">Mon carnet</button>' : '') + '</div></div>';
    f.hidden = false; f.className = 'voile ouvert';
    sons.fanfare(); plusTard(() => { if (tampon) sons.tampon(); Fete.lancer(tampon ? 150 : 80); }, 700);
    if (age === '4') plusTard(() => dire('Bravo ! ' + m.note + (tampon ? ' Tu gagnes le tampon : ' + ep.court + '.' : '')), 900);
    $('#fin-suite').onclick = () => { sons.clic(); if (suivante) { Fete.vider(); if (suivante.ep === m.ep) lancer(suivante); else voyager(epDe(suivante.ep), () => lancer(suivante)); } else { fermerFin(); machine(true); } };
    const fm = $('#fin-machine'); if (fm) fm.onclick = () => { sons.clic(); fermerFin(); machine(true); };
    const fc = $('#fin-carnet'); if (fc) fc.onclick = () => { sons.clic(); ouvrirCarnet(ep.id); };
    plusTard(() => { const b = $('#fin-suite'); if (b) b.focus(); }, 900);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; };

  /* ---------- Le carnet de voyage ---------- */
  function ouvrirCarnet(versEp) {
    const c = $('#carnet'), d = $('#carnet-dedans'), n = missions().filter(estFait).length;
    d.innerHTML = '<div class="cahier"><header><h2>Mon carnet de voyage</h2><p>' + (n ? n + ' mission' + (n > 1 ? 's' : '') + ' sur ' + missions().length : 'Il se remplira à chaque mission réussie.') + '</p><button class="fermer" id="carnet-fermer" aria-label="Fermer le carnet"><svg viewBox="0 0 24 24"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round"/></svg></button></header><div class="pages">' +
      EP.map(e => { const ms = deEp(e.id), faites = ms.filter(estFait);
        return '<section class="page' + (faites.length ? '' : ' vide') + '" id="page-' + e.id + '"><div class="page-tete"><span class="hublot-mini">' + SC.scene(e.id, { mini: 1 }) + '</span><div><h3>' + e.nom + '</h3><small>' + maj(e.quand) + ' · ' + e.sous + '</small></div>' + (memo.tampons[age][e.id] ? '<span class="tampon"><b>' + e.court + '</b><i>Visité</i></span>' : '') + '</div>' +
          '<div class="souvenirs">' + ms.map(m => '<span class="' + (estFait(m) ? 'gagne' : '') + '" title="' + m.titre + '">' + (estFait(m) ? D.icone(m.souvenir) : '?') + '</span>').join('') + '</div>' +
          (faites.length ? '<ul class="notes">' + faites.map(m => '<li>' + m.note + '</li>').join('') + '</ul>' : '<p class="a-venir">Pas encore visité.</p>') + '</section>'; }).join('') + '</div></div>';
    c.hidden = false; c.className = 'voile ouvert'; $('#carnet-fermer').onclick = fermerCarnet; $('#carnet-fermer').focus();
    if (versEp) { const p = $('#page-' + versEp); if (p) p.scrollIntoView({ block: 'start' }); }
  }
  const fermerCarnet = () => { $('#carnet').hidden = true; };
  $('#carnet').addEventListener('click', e => { if (e.target.id === 'carnet') fermerCarnet(); });
  document.addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#carnet').hidden) fermerCarnet(); });

  /* ---------- La barre ---------- */
  $('#btn-carnet').onclick = () => { sons.clic(); ouvrirCarnet(enCours && enCours.ep); };
  $('#btn-machine').onclick = () => { sons.clic(); fermerFin(); machine(false); };
  $('#btn-age').onclick = () => { sons.clic(); accueil(); };
  const majSon = () => { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); };
  $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else sons.clic(); };
  document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
  window.addEventListener('pagehide', taire);

  /* ---------- Départ ---------- */
  document.body.insertAdjacentHTML('afterbegin', SC.defs());
  $('#vedette').innerHTML = D.machine();
  $('#mascotte-consigne').innerHTML = D.mascotte();
  $$('.age').forEach(b => { b.onclick = () => { sons.clic(); choisirAge(b.dataset.age); }; });
  majSon(); montrer('accueil');
})();
