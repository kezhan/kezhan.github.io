/* Les gardiens de la planète : le moteur du jeu.
 * Rien ne sort du navigateur : la progression et le réglage du son restent dans localStorage. */
(() => {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const G = window.G, M = window.MISSIONS;
  const calme = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  const FLECHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  /* ---------- Mémoire ---------- */
  const CLE = 'gardiens-planete';
  let memo = { muet: false, fait: { 4: {}, 7: {}, 9: {} } };
  try {   // une sauvegarde abîmée ne doit jamais empêcher de jouer : on ne garde que ce qui a la bonne forme
    const lu = JSON.parse(localStorage.getItem(CLE) || '{}') || {}; memo.muet = lu.muet === true; memo.plat = lu.plat === true;
    ['4', '7', '9'].forEach(a => { const f = lu.fait && lu.fait[a]; if (f && typeof f === 'object') M[a].forEach(m => { const n = Math.floor(+f[m.id]); if (n >= 1) memo.fait[a][m.id] = Math.min(3, n); }); });
  } catch (e) { memo = { muet: false, fait: { 4: {}, 7: {}, 9: {} } }; /* navigation privée ou sauvegarde illisible : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };

  const typo = t => String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
  (function partout(o) { Object.keys(o).forEach(k => { if (typeof o[k] === 'string') { if (/ [?!:;»]|« /.test(o[k])) o[k] = typo(o[k]); } else if (o[k] && typeof o[k] === 'object') partout(o[k]); }); })(M);

  // Six étapes (annees.js). marche : 0 (l'étoile) à 5 ; age : la série où ses missions sont gardées (4, 7 ou 9), et l'allure des écrans.
  const ETAPES = M.ETAPES; let marche = 0;
  let age = null, mission = null, iEtape = 0, erreurs = 0;
  const scene = $('#scene');

  /* ---------- Minuteries : tout s'arrête quand on quitte une mission ---------- */
  let minuteries = [];
  const apres = (fn, ms) => { const id = setTimeout(() => { minuteries = minuteries.filter(x => x !== id); fn(); }, ms); minuteries.push(id); return id; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; taire(); };

  /* ---------- Sons (WebAudio) ---------- */
  let ctx = null;
  const audio = () => { if (memo.muet) return null; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; } return ctx; };
  function note(f, debut, duree, type, vol, f2) {
    const a = audio(); if (!a) return;
    try {
      const o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (debut || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* rien */ }
  }
  const sons = {
    clic: () => note(520, 0, 0.07, 'triangle', 0.1),
    prend: () => note(440, 0, 0.08, 'triangle', 0.1, 620),
    ok: () => { note(660, 0, 0.12, 'triangle'); note(990, 0.09, 0.2, 'triangle'); },
    non: () => { note(300, 0, 0.16, 'sine', 0.14, 220); note(220, 0.14, 0.2, 'sine', 0.12, 180); },
    pop: () => note(700, 0, 0.1, 'sine', 0.14, 1200),
    eau: () => { note(900, 0, 0.09, 'sine', 0.1, 400); note(700, 0.08, 0.09, 'sine', 0.1, 300); },
    eteint: () => note(500, 0, 0.14, 'square', 0.05, 200),
    creuse: () => note(160, 0, 0.14, 'sawtooth', 0.07, 90),
    pousse: () => { [392, 494, 587, 784].forEach((f, i) => note(f, i * 0.07, 0.16, 'triangle', 0.12)); },
    etape: () => { [523, 659, 784].forEach((f, i) => note(f, i * 0.1, 0.2, 'triangle')); },
    fanfare: () => { [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.12, 0.28, 'triangle', 0.15)); }
  };

  /* ---------- Voix (consignes lues à 4 ans) ---------- */
  const LG = window.Langues && Langues.active ? Langues.langue : 'fr'; let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^(fr[-_]FR|en[-_]GB)/i.test(z.lang) && z.lang.slice(0, 2).toLowerCase() === LG) || v.find(z => z.lang.slice(0, 2).toLowerCase() === LG) || null; } catch (e) { /* pas de synthèse */ } };
  if (window.speechSynthesis) { chercherVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(texte, force, ensuite) {   // ensuite : la phrase attend la fin de la précédente au lieu de la couper
    if (memo.muet || document.hidden || !(window.speechSynthesis) || !texte || (age !== '4' && !force)) return;
    try { if (!ensuite) speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(texte.replace(/’/g, "'").replace(/\u00a0/g, ' ')); u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ if (voix) u.voice = voix; u.rate = 0.9; u.pitch = 1.1; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }

  /* ---------- La fête : des feuilles qui tombent ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let p = [], raf = 0, dernier = 0;
    const COUL = ['#3fa66a', '#6fbb52', '#ffcf4a', '#f0705a', '#4fb0dc', '#f6a0b6'];
    function boucle(t) {
      const dt = Math.min(50, t - dernier) / 16.7; dernier = t;
      x.clearRect(0, 0, c.width, c.height);
      p = p.filter(q => q.y < c.height + 30);
      p.forEach(q => {
        q.vy += 0.05 * dt; q.x += (q.vx + Math.sin(q.a * 2) * 0.8) * dt; q.y += q.vy * dt; q.a += q.va * dt;
        x.save(); x.translate(q.x, q.y); x.rotate(q.a); x.fillStyle = q.c; x.beginPath(); x.ellipse(0, 0, q.r, q.r * 0.5, 0, 0, 6.3); x.fill(); x.restore();
      });
      raf = p.length ? requestAnimationFrame(boucle) : 0; if (!raf) c.hidden = true;
    }
    return {
      lancer(n) {
        if (calme.matches) return;
        c.hidden = false; c.width = innerWidth; c.height = innerHeight;
        for (let i = 0; i < n; i++) p.push({ x: Math.random() * c.width, y: -20 - Math.random() * c.height * 0.5, vx: (Math.random() - 0.5) * 2, vy: 1.5 + Math.random() * 2.5, a: Math.random() * 6, va: (Math.random() - 0.5) * 0.2, r: 6 + Math.random() * 7, c: COUL[i % COUL.length] });
        if (!raf) { dernier = performance.now(); raf = requestAnimationFrame(boucle); }
      },
      vider() { p = []; x.clearRect(0, 0, c.width, c.height); c.hidden = true; }
    };
  })();

  /* ---------- La ville : sa couleur suit l'avancée ---------- */
  const ville = $('#ville');
  ville.innerHTML = G.ville();
  const hex = h => [1, 3, 5].map(i => parseInt(h.substr(i, 2), 16));
  const mele = (a, b, t) => { const x = hex(a), y = hex(b); return 'rgb(' + x.map((v, i) => Math.round(v + (y[i] - v) * t)).join(',') + ')'; };
  /* Le niveau suit l'enfant (joueurs.js) : il choisit la première étape ; toutes restent ouvertes */
  const JR = window.Joueurs, joueur = () => { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }, cran = () => joueur() ? JR.difficulte() : 0;
  const missions = e => ETAPES[e].missions, estFaite = (e, m) => !!memo.fait[ETAPES[e].serie][m.id], faits = e => missions(e).filter(m => estFaite(e, m)), finie = e => faits(e).length === missions(e).length;
  const choisirMarche = porte => { const c = joueur() ? cran() : porte === '4' ? 5 : 7.5; let e = c < 6 ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5; while (e < 5 && finie(e)) e++; return e; };
  const nomEtape = e => e ? 'Étape ' + e : 'Étape étoile, pour la maternelle';
  function majVille() {
    const e = age ? marche : ETAPES.reduce((m, x, k) => faits(k).length && faits(k).length / missions(k).length >= (faits(m).length / missions(m).length) ? k : m, 0), f = [].concat(...faits(e).map(m => m.villes)), t = faits(e).length / missions(e).length;
    M.ORDRE.forEach(k => document.body.classList.toggle('f-' + k, f.indexOf(k) >= 0));
    Object.keys(G.PALETTE).forEach(k => ville.style.setProperty('--' + k, mele(G.PALETTE[k][0], G.PALETTE[k][1], t)));
    document.body.style.setProperty('--t', t.toFixed(3));
    document.body.classList.toggle('ville-finie', t === 1); etat3D(e, f);
  }

  /* ---------- La ville en 3D (ville3d.js) : le dessin plat reste dessous, et reprend la main si la 3D n'est pas possible ---------- */
  let v3 = null, v3Attente = false, v3Non = false, dernier3D = null, nouveau3D = null;
  const bVue = $('#btn-vue');
  function peut3D() { try { const c = document.createElement('canvas').getContext('webgl2'); if (!c) return false; const x = c.getExtension('WEBGL_lose_context'); if (x) x.loseContext(); return true; } catch (e) { return false; } }
  function etat3D(k, f) { const s = missions(k).find(m => !estFaite(k, m)), e = { faits: f, suivante: age && s ? s.villes[0] : null, numero: s ? missions(k).indexOf(s) + 1 : 0, nouveau: nouveau3D }; nouveau3D = null; dernier3D = e; if (v3) v3.etat(e); }
  function regle3D() {
    const veut = !memo.plat && !v3Non, ici = document.body.dataset.ecran !== 'jeu' && !document.hidden;
    document.body.classList.toggle('en3d', veut && !!v3); if (v3) v3.marche(veut && ici);
    bVue.hidden = v3Non || document.body.dataset.ecran !== 'carte'; bVue.textContent = memo.plat ? '3D' : '2D'; bVue.setAttribute('aria-label', memo.plat ? 'Voir la ville en 3D' : 'Voir la ville en dessin plat');
    if (!veut || v3 || v3Attente || !ici) return;
    v3Attente = true; const non = () => { v3Non = true; if (v3) { const x = v3; v3 = null; try { x.fermer(); } catch (e) { /* rien */ } } regle3D(); };
    import('./ville3d.js').then(m => m.ouvrir({ cadre: $('#ville-cadre'), zone: $('#carte'), haut: () => { const t = $('.tete-carte'); return document.body.dataset.ecran === 'carte' ? t.getBoundingClientRect().bottom : 0; }, calme: calme.matches, joueur: joueur(), perdue: non, mission: () => { const b = $('.mission.suivante'); if (b) b.click(); } }))
      .then(v => { v3 = v; v3Attente = false; v.etat(dernier3D); regle3D(); }).catch(() => { v3Attente = false; non(); });
  }
  bVue.addEventListener('click', () => { memo.plat = !memo.plat; noter(); sons.clic(); regle3D(); });
  document.addEventListener('visibilitychange', regle3D);

  /* ---------- Écrans ---------- */
  function montrer(ecran) {
    document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(id => { $('#' + id).hidden = id !== ecran; });
    const r = $('#btn-retour'); r.hidden = ecran === 'accueil';
    $('span', r).textContent = ecran === 'jeu' ? 'Ville' : 'Accueil';
    r.setAttribute('aria-label', ecran === 'jeu' ? 'Retour à la ville' : 'Retour à l’accueil');
    regle3D();
  }
  function accueil() { toutArreter(); age = null; mission = null; document.body.dataset.age = ''; majVille(); montrer('accueil'); }

  let carteNee = 0, carteDite = '', finDite = '', objetDit = '';
  const ECOUTE = '<button type="button" class="ecoute" aria-label="Réécouter">' + $('#redire').innerHTML + '</button>';
  function carte(nouveau) {
    toutArreter(); mission = null; scene.innerHTML = '';
    carteNee = performance.now(); document.body.dataset.serie = age;
    document.body.dataset.marche = marche;
    $('#marches').innerHTML = ETAPES.map((x, e) => '<button type="button" class="marche' + (finie(e) ? ' faite' : '') + (e === marche ? ' ici' : '') + '" data-e="' + e + '" aria-pressed="' + (e === marche) + '" aria-label="' + nomEtape(e) + '">' + (e || '★') + '</button>').join('');
    const liste = missions(marche), n = faits(marche).length;
    const suivante = liste.find(m => !memo.fait[age][m.id]);
    $('#missions').style.setProperty('--n', liste.length); $('#missions').innerHTML = liste.map((m, i) => {
      const et = memo.fait[age][m.id] || 0, ouverte = true;
      return '<button type="button" class="mission' + (et ? ' faite' : '') + (ouverte ? '' : ' fermee') + (m === suivante ? ' suivante' : '') + '" data-id="' + m.id + '"' + (ouverte ? '' : ' aria-disabled="true"') + ' aria-label="Mission ' + (i + 1) + ' : ' + m.titre + (et ? ', réussie' : ouverte ? '' : ', pas encore ouverte') + '">' +
        '<span class="m-num">' + (i + 1) + '</span><span class="m-img">' + G.d(ouverte ? m.icone : 'cadenas') + '</span>' +
        '<span class="m-titre">' + m.titre + '</span>' +
        '<span class="m-etoiles">' + [1, 2, 3].map(k => '<i class="' + (k <= et ? 'on' : '') + '">' + G.d('etoileOr') + '</i>').join('') + '</span></button>';
    }).join('');
    $('#jauge').innerHTML = '<b>' + (n === liste.length ? 'Ta ville est verte et vivante\u00a0!' : n ? 'Ta ville reverdit' : 'Ta ville est toute grise…') + '</b><span class="jauge-barre" role="img" aria-label="' + n + ' missions réussies sur ' + liste.length + '">' + liste.map((m, i) => '<i class="' + (i < n ? 'on' : '') + '"></i>').join('') + '</span>' + ECOUTE;
    carteDite = n === liste.length ? 'Ta ville est verte et vivante ! Touche une mission pour la rejouer.' : 'Touche la case jaune : c’est la mission numéro ' + (liste.indexOf(suivante) + 1) + '.';
    nouveau3D = nouveau || null; montrer('carte'); majVille();
    const an = $('#annonce');
    if (nouveau) {
      an.innerHTML = '<span>' + G.d('bien') + '</span><p>' + M.VILLE[nouveau] + '</p>'; an.hidden = false; an.className = 'annonce vue';
      apres(() => { dire(M.VILLE[nouveau]); dire(carteDite, false, true); }, 300); apres(() => { an.className = 'annonce'; apres(() => { an.hidden = true; }, 500); }, 6500);
    } else { an.hidden = true; apres(() => dire(carteDite), 350); }
  }
  $('#missions').addEventListener('click', ev => {
    const b = ev.target.closest('.mission'); if (!b || performance.now() - carteNee < 450) return;   // pas de mission lancée par le deuxième toucher d'un double toucher
    if (b.classList.contains('fermee')) { sons.non(); b.classList.remove('refus'); void b.offsetWidth; b.classList.add('refus'); const s = $('.mission.suivante'); if (s) { s.classList.remove('appel'); void s.offsetWidth; s.classList.add('appel'); } dire('Cette mission est encore fermée. Touche d’abord la case jaune.'); return; }
    sons.clic(); lancer(M[age].find(m => m.id === b.dataset.id));
  });

  /* ---------- Consigne et aide ---------- */
  let consigneCourante = '';
  function consigne(t) { consigneCourante = t; $('#consigne').textContent = t; cacherAide(); }
  function cacherAide() { const a = $('#aide'); a.hidden = true; $('#consigne').hidden = false; }
  function message(texte, genre, parler) {
    const a = $('#aide'); a.className = genre; texte = typo(texte); $('.ico', a).innerHTML = G.d(genre === 'bien' ? 'bien' : 'aide'); $('p', a).textContent = texte;
    a.hidden = false; $('#consigne').hidden = true; a.classList.remove('entre'); void a.offsetWidth; a.classList.add('entre');
    if (parler !== false) dire(texte);
  }
  const aide = (t, parler) => message(t, 'astuce', parler), bien = (t, parler) => message(t, 'bien', parler);
  $('#redire').addEventListener('click', () => { const a = $('#aide'); dire(a.hidden ? consigneCourante + objetDit : $('p', a).textContent, true); });
  $('#jauge').addEventListener('click', ev => { if (ev.target.closest('.ecoute')) dire(carteDite, true); });

  /* ---------- Petits outils ---------- */
  function melange(t) { const a = t.slice(); for (let i = a.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); const x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  // Tirer n objets d'une réserve plus grande : les pièges (toujours) restent, chaque bac reçoit au moins un objet.
  function tirer(tous, n) {
    if (!n || n >= tous.length) return tous;
    const pris = tous.filter(o => o.toujours), reste = melange(tous.filter(o => !o.toujours));
    Array.from(new Set(tous.map(o => o.bac))).forEach(b => { if (!pris.some(o => o.bac === b)) { const i = reste.findIndex(o => o.bac === b); if (i >= 0) pris.push(reste.splice(i, 1)[0]); } });
    while (pris.length < n && reste.length) pris.push(reste.pop());
    return pris;
  }
  function secoue(el, cls) { el.classList.remove(cls); void el.getBoundingClientRect(); el.classList.add(cls); apres(() => el.classList.remove(cls), 700); }
  function boutonSuite(parent, texte, fn) {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'gros suite'; b.innerHTML = texte + FLECHE; parent.appendChild(b);
    const ne = performance.now();   // un double toucher sur « Vérifier » ne doit pas valider aussi « Continuer », apparu au même endroit
    b.addEventListener('click', () => { if (b.disabled || performance.now() - ne < 450) return; sons.clic(); b.disabled = true; fn(); });
    apres(() => { try { b.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 300);
    return b;
  }
  // Une cible reste oubliée ? Au bout d'un moment, elle fait signe (jamais de blocage).
  let veilleId = 0;
  function veille(trouver, delai) {
    clearTimeout(veilleId); minuteries = minuteries.filter(x => x !== veilleId);
    veilleId = apres(() => { const el = trouver(); if (el) { el.classList.remove('signe'); void el.getBoundingClientRect(); el.classList.add('signe'); try { if (el.closest('.defile')) el.scrollIntoView({ inline: 'center', block: 'nearest', behavior: calme.matches ? 'auto' : 'smooth' }); } catch (e) { /* rien */ } } veille(trouver, delai); }, delai || (age === '4' ? 9000 : 16000));
  }
  // Glisser un objet vers une cible, ou le toucher puis toucher la cible : les deux marchent.
  function glisser(el, o) {
    el.addEventListener('pointerdown', ev => {
      if (ev.button) return;
      const x0 = ev.clientX, y0 = ev.clientY; let bouge = false, survol = null;
      try { el.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ }
      const sous = (x, y) => o.cibles().find(c => { const r = c.getBoundingClientRect(); return x > r.left - 12 && x < r.right + 12 && y > r.top - 12 && y < r.bottom + 12; }) || null;
      const move = e => {
        const dx = e.clientX - x0, dy = e.clientY - y0;
        if (!bouge && Math.hypot(dx, dy) > 9) { bouge = true; el.classList.add('porte'); sons.prend(); }
        if (!bouge) return;
        el.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.08)';
        const c = sous(e.clientX, e.clientY); if (c !== survol) { if (survol) survol.classList.remove('vise'); survol = c; if (c) c.classList.add('vise'); }
      };
      const fin = e => {
        el.removeEventListener('pointermove', move); el.removeEventListener('pointerup', fin); el.removeEventListener('pointercancel', fin);
        el.classList.remove('porte'); if (survol) survol.classList.remove('vise');
        if (!bouge) { el.style.transform = ''; if (e.type === 'pointerup') o.touche(); return; }
        const c = e.type === 'pointerup' ? sous(e.clientX, e.clientY) : null;
        if (c) o.depot(c, el.style.transform); else { el.style.transform = ''; }
      };
      el.addEventListener('pointermove', move); el.addEventListener('pointerup', fin); el.addEventListener('pointercancel', fin);
    });
    el.addEventListener('keydown', ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); o.touche(); } });
    el.addEventListener('dragstart', ev => ev.preventDefault());
  }
  function vole(el, vers, puis) {
    const a = el.getBoundingClientRect(), b = vers.getBoundingClientRect();
    const base = el.style.transform && el.style.transform.indexOf('translate') === 0 ? el.style.transform.match(/translate\(([-\d.]+)px,\s*([-\d.]+)px\)/) : null;
    const dx = b.left + b.width / 2 - (a.left + a.width / 2) + (base ? +base[1] : 0), dy = b.top + b.height / 2 - (a.top + a.height / 2) + (base ? +base[2] : 0);
    el.classList.add('vole'); el.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.25)'; el.style.opacity = '0';
    apres(puis, calme.matches ? 60 : 330);
  }
  // Un tableau à toucher. Sur un petit écran debout, il est plus large que l'écran et se fait glisser, pour garder de grosses cibles.
  const tableau = (svg, cls) => '<div class="tableau-cadre' + (cls || '') + '"><div class="defile">' + svg + '</div>' +
    '<button type="button" class="bord g" aria-label="Voir plus à gauche" hidden><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg></button>' +
    '<button type="button" class="bord d" aria-label="Voir plus à droite" hidden>' + FLECHE + '</button></div>';
  function panorama() {
    const d = $('.defile', scene), g = $('.bord.g', scene), dr = $('.bord.d', scene); if (!d) return;
    const maj = () => { if (!d.isConnected) { window.removeEventListener('resize', maj); return; } const max = d.scrollWidth - d.clientWidth; g.hidden = max < 8 || d.scrollLeft < 8; dr.hidden = max < 8 || d.scrollLeft > max - 8; };
    const va = k => { sons.clic(); d.scrollBy({ left: k * d.clientWidth * 0.6, behavior: calme.matches ? 'auto' : 'smooth' }); };
    d.scrollLeft = (d.scrollWidth - d.clientWidth) / 2;
    d.addEventListener('scroll', maj, { passive: true }); window.addEventListener('resize', maj);
    g.addEventListener('click', () => va(-1)); dr.addEventListener('click', () => va(1)); maj();
  }
  const bandeauMare = e => e.mare === undefined ? '' : '<div class="bandeau mare-' + (e.mare || 'saine') + '">' + G.mare() + '</div>';

  /* ================= Les mécaniques ================= */
  const MECA = {};

  /* ----- Classer : chaque objet dans le bon bac ----- */
  MECA.classer = (e, fini) => {
    const seul = age === '4', file = melange(tirer(e.objets, e.nb)), total = file.length, rates = new Map(); let errs = 0, choisi = null, reste = total, verrou = false, dernierBon = 0;
    scene.innerHTML = bandeauMare(e) + '<div class="classer' + (seul ? ' seul' : '') + (e.produits ? ' produits' : '') + '"><div class="plateau' + (total <= 6 ? ' peu' : '') + '"></div>' +
      (seul ? '<div class="file" aria-hidden="true">' + file.map(() => '<i></i>').join('') + '</div>' : '') +
      '<div class="bacs n' + e.bacs.length + '">' + e.bacs.map(b => '<button type="button" class="bac" data-bac="' + b.id + '"><span class="bac-img">' + G.d(b.d) + '</span><span class="bac-nom">' + b.nom + '</span></button>').join('') + '</div>' +
      (e.note ? '<p class="note">' + e.note + '</p>' : '') + '</div>';
    const plateau = $('.plateau', scene), bacs = $$('.bac', scene);
    const creer = o => {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'objet'; b.dataset.bac = o.bac; b.setAttribute('aria-label', o.nom);
      b.innerHTML = G.d(o.d) + (seul ? '' : '<span>' + o.nom + '</span>');
      glisser(b, { cibles: () => bacs, depot: c => tenter(o, b, c), touche: () => choisir(o, b) });
      return b;
    };
    const choisir = (o, b) => {
      if (verrou) return;
      if (seul) { secoue(b, 'saute'); sons.clic(); dire('C’est ' + o.nom + '. Touche la bonne poubelle.'); return; }
      sons.clic(); const meme = choisi && choisi.b === b;
      $$('.objet.choisi', scene).forEach(x => x.classList.remove('choisi')); choisi = null;
      if (!meme) { choisi = { o: o, b: b }; b.classList.add('choisi'); }
    };
    const suivant = () => {
      const o = file.shift(); if (!o) return;
      const b = creer(o); b.classList.add('arrive'); plateau.innerHTML = ''; plateau.appendChild(b); choisi = { o: o, b: b };
      objetDit = ' Où va ' + o.nom + ' ?';
      if (reste < total) dire(objetDit, false, true);   // le premier objet est nommé juste après la consigne
      $$('.file i', scene).forEach((x, i) => x.classList.toggle('fait', i < total - reste));
    };
    if (seul) suivant(); else file.forEach(o => plateau.appendChild(creer(o)));
    bacs.forEach(c => c.addEventListener('click', () => { if (!choisi) { if (!verrou && performance.now() - dernierBon > 700) aide('Touche d’abord une carte, puis l’endroit où elle va.'); return; } tenter(choisi.o, choisi.b, c); }));
    function tenter(o, b, c) {
      if (verrou || !b.isConnected || b.classList.contains('vole')) return;
      veille(() => seul ? $('.bac[data-bac="' + (choisi ? choisi.o.bac : '') + '"]', scene) : null);
      if (c.dataset.bac === o.bac) {
        sons.ok(); cacherAide(); reste--; choisi = null; verrou = seul; dernierBon = performance.now();
        if (!seul && o.aide) bien(o.aide, false);   // à 7 ans, on explique aussi quand c'est juste : une bonne réponse au hasard apprend quand même
        bacs.forEach(x => x.classList.remove('indice'));
        const dans = (e.bacs.find(x => x.id === o.bac) || {}).dans; if (seul && dans) dire('Oui, ' + dans + ' !');
        const bd = $('.bandeau', scene); if (bd && e.repare) bd.className = 'bandeau mare-' + (reste === 0 ? 'reparee' : reste <= total / 2 ? 'mieux' : 'abimee');
        vole(b, $('.bac-img', c), () => {
          b.remove(); secoue(c, 'avale');
          if (reste === 0) { apres(() => fini(errs), 650); return; }
          if (seul) { verrou = false; suivant(); }
        });
      } else {
        errs++; sons.non(); b.style.transform = ''; secoue(b, 'non'); secoue(c, 'refus');
        const n = (rates.get(o) || 0) + 1; rates.set(o, n);
        const regle = (e.bacs.find(x => x.id === c.dataset.bac) || {}).regle;
        aide(!seul && n === 1 && regle ? regle + ' Cherche où va cette carte.' : o.aide);   // à 7 ans : d'abord pourquoi c'est faux, la réponse expliquée seulement à la deuxième erreur
        if (seul) dire('Touche la poubelle qui bouge.', false, true);
        if (seul || n >= 2) { const bon = $('.bac[data-bac="' + o.bac + '"]', scene); if (bon) bon.classList.add('indice'); }
      }
    }
    veille(() => seul ? $('.bac[data-bac="' + (choisi ? choisi.o.bac : '') + '"]', scene) : null, 14000);
  };

  /* ----- Ordonner : remettre des cartes dans l'ordre ----- */
  MECA.ordonner = (e, fini) => {
    const n = e.cartes.length; let ordre = melange(e.cartes.map((c, i) => i)), errs = 0, fait = false;
    while (ordre.every((v, i) => v === i)) ordre = melange(ordre);
    const rangs = new Array(n).fill(null), fixe = new Array(n).fill(false);
    scene.innerHTML = bandeauMare(e) + '<div class="ordonner n' + n + '"><div class="rangs"></div><div class="bornes"><span>' + e.debut + '</span><span>' + e.fin + '</span></div><div class="reserve"></div><div class="actions"></div></div>';
    const zr = $('.rangs', scene), zc = $('.reserve', scene), za = $('.actions', scene);
    const carteHtml = (i, place) => '<button type="button" class="carte' + (fixe[place] ? ' fixe' : '') + '" data-rang="' + i + '"' + (fixe[place] ? ' disabled' : '') + ' aria-label="' + e.cartes[i].nom + '">' + G.d(e.cartes[i].d) + '<span class="c-nom">' + e.cartes[i].nom + '</span><small class="c-detail">' + e.cartes[i].detail + '</small></button>';
    function rendre() {
      zr.innerHTML = rangs.map((c, k) => '<div class="rang' + (c === null ? '' : ' plein') + '" data-k="' + k + '"><span class="rang-n">' + (k + 1) + '</span>' + (c === null ? '' : carteHtml(c, k)) + '</div>' + (k < n - 1 ? '<span class="lien" aria-hidden="true">' + (e.lien ? '<small>' + e.lien + '</small>' : '') + FLECHE + '</span>' : '')).join('');
      zc.innerHTML = ordre.filter(i => rangs.indexOf(i) < 0).map(i => carteHtml(i, -1)).join('');
      if (!fait) za.innerHTML = '<button type="button" class="gros verifier"' + (rangs.indexOf(null) >= 0 ? ' disabled' : '') + '>Vérifier</button>';
    }
    rendre();
    let dernier = 0, dx = 0, dy = 0;
    scene.querySelector('.ordonner').addEventListener('click', ev => {
      if (fait) return;
      if (ev.timeStamp - dernier < 350 && Math.hypot(ev.clientX - dx, ev.clientY - dy) < 30) return;   // un double toucher au même endroit ne déplace pas deux cartes
      dernier = ev.timeStamp; dx = ev.clientX; dy = ev.clientY;
      const c = ev.target.closest('.carte'), v = ev.target.closest('.verifier');
      if (c && !c.disabled) {
        const i = +c.dataset.rang, k = rangs.indexOf(i);
        if (k >= 0) { rangs[k] = null; sons.clic(); } else { const libre = rangs.indexOf(null); if (libre < 0) return; rangs[libre] = i; sons.prend(); }
        cacherAide(); rendre();
      } else if (v && !v.disabled) {
        const faux = rangs.map((i, k) => i !== k);
        if (faux.some(Boolean)) {
          errs++; sons.non();
          rangs.forEach((i, k) => { if (faux[k]) rangs[k] = null; else fixe[k] = true; });
          rendre(); $$('.reserve .carte', scene).forEach(x => secoue(x, 'non'));
          aide((fixe.some(Boolean) ? 'Presque ! Les cartes bien placées restent. ' : 'Pas tout à fait. ') + e.aide);
        } else {
          fait = true; fixe.fill(true); sons.etape(); rendre(); $('.ordonner', scene).classList.add('juste'); cacherAide();
          const bd = $('.bandeau', scene); if (bd) bd.classList.add('fete');
          bien('Bravo, c’est le bon ordre ! Lis les étiquettes sous les cartes.');
          za.innerHTML = ''; boutonSuite(za, 'Continuer', () => fini(errs));
        }
      }
    });
  };

  /* ----- Quiz : choisir la bonne réponse, chaque réponse explique ----- */
  MECA.quiz = (e, fini) => {
    let k = 0, errs = 0;
    const questions = (e.melange ? melange(e.questions) : e.questions).map(q => q.choix[0].d ? q : Object.assign({}, q, { choix: melange(q.choix) }));
    function poser() {
      const q = questions[k]; cacherAide();
      scene.innerHTML = bandeauMare(e) + '<div class="quiz' + (e.trajets ? ' trajets' : '') + '">' + (e.questions.length > 1 ? '<p class="q-num">' + (e.trajets ? 'Trajet ' : 'Question ') + (k + 1) + ' sur ' + e.questions.length + '</p>' : '') +
        '<p class="question">' + q.q + '</p><div class="choix n' + q.choix.length + '">' + q.choix.map((c, i) => '<button type="button" class="reponse" data-i="' + i + '" data-ok="' + (c.ok ? 1 : 0) + '">' + (c.d ? '<span class="r-img">' + G.d(c.d) + '</span>' : '') + '<span class="r-nom">' + c.nom + '</span></button>').join('') + '</div><div class="actions"></div></div>';
      $$('.reponse', scene).forEach(b => b.addEventListener('click', () => {
        const c = q.choix[+b.dataset.i];
        if (c.ok) {
          sons.ok(); b.classList.add('juste'); $$('.reponse', scene).forEach(x => { x.disabled = true; });
          bien(c.msg);
          boutonSuite($('.actions', scene), k < e.questions.length - 1 ? (e.trajets ? 'Trajet suivant' : 'Question suivante') : 'Continuer', () => { k++; if (k < e.questions.length) poser(); else fini(errs); });
        } else { errs++; sons.non(); b.classList.add('faux'); b.disabled = true; secoue(b, 'non'); aide(c.msg); }
      }));
    }
    poser();
  };

  /* ----- La maison : éteindre les lampes, fermer les robinets ----- */
  MECA.maison = (e, fini) => {
    scene.innerHTML = tableau(G.maison(e.soir)); panorama();
    const svg = $('svg.tableau', scene); let reste = $$('.cible.marche', svg).filter(c => c.dataset.type !== 'garde').length, errs = 0;
    const cherche = () => $$('.cible.marche', svg).find(c => c.dataset.type !== 'garde');
    const toucher = c => {
      if (!c || !reste) return;
      veille(cherche);
      if (c.dataset.type === 'garde') { errs++; sons.clic(); secoue(c, 'coucou'); aide(e.garde); return; }
      if (!c.classList.contains('marche')) return;
      c.classList.remove('marche', 'signe'); cacherAide();
      if (c.dataset.type === 'robinet') sons.eau(); else sons.eteint();
      apres(sons.ok, 140);
      if (--reste === 0) { clearTimeout(veilleId); svg.classList.add('fini'); bien(e.bravo); apres(() => fini(errs), 2400); }
    };
    svg.addEventListener('click', ev => toucher(ev.target.closest('.cible')));
    svg.addEventListener('keydown', ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toucher(ev.target.closest('.cible')); } });
    veille(cherche);
  };

  /* ----- La plage : ramasser les déchets, laisser les animaux ----- */
  MECA.plage = (e, fini) => {
    const places = melange(e.objets.map(o => [o.x, o.y])), objets = e.objets.map((o, i) => Object.assign({}, o, { x: places[i][0], y: places[i][1] }));
    scene.innerHTML = tableau(G.plage(objets)); panorama();
    const svg = $('svg.tableau', scene); let reste = objets.filter(o => !o.animal).length, errs = 0;
    const cherche = () => $('.cible.dechet:not(.pris)', svg);
    const toucher = c => {
      if (!c || !reste || c.classList.contains('pris')) return;
      veille(cherche);
      const o = objets[+c.dataset.id.slice(1)];
      if (o.animal) { errs++; sons.pop(); secoue(c, 'coucou'); aide(o.dire); return; }
      c.classList.add('pris'); c.classList.remove('signe'); c.removeAttribute('tabindex'); sons.prend(); apres(sons.ok, 260); cacherAide();
      if (--reste === 0) { clearTimeout(veilleId); svg.classList.add('fini'); bien(e.bravo); apres(() => fini(errs), 2400); }
    };
    svg.addEventListener('click', ev => toucher(ev.target.closest('.cible')));
    svg.addEventListener('keydown', ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toucher(ev.target.closest('.cible')); } });
    veille(cherche);
  };

  /* ----- Planter : la terre, la pousse, l'eau ----- */
  MECA.planter = (e, fini) => {
    const OUTILS = [['pelle', 'La pelle'], ['pousse', 'La petite pousse'], ['arrosoir', 'L’arrosoir']];
    const MOTS = ['D’abord, on creuse un trou : touche la pelle, puis la terre.', 'Le trou est prêt : touche la petite pousse, puis le trou.', 'La petite pousse a soif : touche l’arrosoir, puis la pousse.'];
    scene.innerHTML = tableau(G.jardin(e.coins), e.outils ? ' avec-outils' : '') +
      (e.outils ? '<div class="outils" role="group" aria-label="Les outils">' + OUTILS.map((o, i) => '<button type="button" class="outil" data-outil="' + i + '" aria-pressed="false" aria-label="' + o[1] + '">' + G.d(o[0]) + '</button>').join('') + '</div>' : '');
    panorama();
    const svg = $('svg.tableau', scene); let reste = e.coins.length, errs = 0, outil = -1;
    const cherche = () => $('.coin:not([data-etat="3"])', svg);
    const prendre = i => { outil = i; $$('.outil', scene).forEach((b, k) => { b.setAttribute('aria-pressed', k === i ? 'true' : 'false'); b.classList.remove('indice'); }); };
    $$('.outil', scene).forEach(b => b.addEventListener('click', () => { sons.clic(); prendre(+b.dataset.outil); cacherAide(); dire(OUTILS[outil][1] + '. Maintenant, touche la terre.'); }));
    const toucher = c => {
      if (!c || !reste) return;
      const etat = +c.dataset.etat; if (etat === 3) return;
      veille(cherche); c.classList.remove('signe');
      let suite = etat + 1;
      if (e.outils) {
        if (outil !== etat) { errs++; sons.non(); secoue(c, 'coucou'); aide(MOTS[etat]); const b = $('.outil[data-outil="' + etat + '"]', scene); if (b) b.classList.add('indice'); return; }
      } else if (etat === 0) suite = 2;
      cacherAide(); c.dataset.etat = suite;
      if (suite === 1) sons.creuse(); else if (suite === 2) sons.pop(); else { c.classList.add('arrosee'); sons.eau(); apres(sons.pousse, 250); }
      if (suite === 3 && --reste === 0) { clearTimeout(veilleId); svg.classList.add('fini'); bien(e.bravo); apres(() => fini(errs), 2600); }
    };
    svg.addEventListener('click', ev => toucher(ev.target.closest('.cible')));
    svg.addEventListener('keydown', ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toucher(ev.target.closest('.cible')); } });
    veille(cherche);
  };

  /* ----- Le courant de la ville : un mélange d'énergies ----- */
  MECA.mix = (e, fini) => {
    const BESOIN = 6, PLACES = 4;
    const S = [
      { id: 'soleil', nom: 'Panneaux solaires', quoi: '2 éclairs, seulement le jour', par: e.jour ? 2 : 0, max: 4 },
      { id: 'vent', nom: 'Éoliennes', quoi: '2 éclairs, seulement s’il y a du vent', par: e.vent ? 2 : 0, max: 4 },
      { id: 'eau', nom: 'Barrage', quoi: '2 éclairs, jour et nuit (2 barrages au plus)', par: 2, max: 2 },
      { id: 'charbon', nom: 'Centrale à charbon', quoi: '3 éclairs, jour et nuit, mais elle fume', par: 3, max: 4 }
    ];
    const n = { soleil: 0, vent: 0, eau: 0, charbon: 0 }; let eco = false, errs = 0, fait = false;
    scene.innerHTML = '<div class="mix ' + (e.jour ? 'jour' : 'nuit') + (e.vent ? ' venteux' : '') + '"><div class="mix-gauche"><div class="mix-vue">' + G.quartier() + '<p class="meteo">' + (e.jour ? 'Jour' : 'Nuit') + ' · ' + (e.vent ? 'du vent' : 'pas de vent') + '</p></div>' +
      '<div class="jauge-mix"><span class="j-titre">Besoin de la ville</span><span class="j-barre besoin"></span><span class="j-titre">Ta production</span><span class="j-barre prod"></span></div></div><div class="mix-cote">' +
      '<div class="sources">' + S.map(s => '<div class="source" data-s="' + s.id + '"><span class="s-img">' + G.d(s.id) + '</span><span class="s-txt"><b>' + s.nom + '</b><small>' + s.quoi + '</small></span>' +
        '<button type="button" class="pm moins" aria-label="Retirer : ' + s.nom + '">−</button><output class="s-n" aria-live="polite">0</output><button type="button" class="pm plus" aria-label="Ajouter : ' + s.nom + '">+</button></div>').join('') + '</div>' +
      '<div class="mix-bas"><span class="places" aria-live="polite"></span>' + (e.eco ? '<button type="button" class="eco" aria-pressed="false">' + G.d('ampoule') + '<span>Éteindre ce qui ne sert pas<small>la ville a besoin de 2 éclairs de moins</small></span></button>' : '') +
      '<button type="button" class="gros lancer">Lancer le courant</button></div><div class="actions"></div></div></div>';
    const prod = () => S.reduce((t, s) => t + n[s.id] * s.par, 0), besoin = () => BESOIN - (eco ? 2 : 0), poses = () => S.reduce((t, s) => t + n[s.id], 0);
    const eclairs = (k, cls) => { let h = ''; for (let i = 0; i < k; i++) h += '<i class="' + cls + '">' + G.d('eclair') + '</i>'; return h; };
    function maj() {
      const p = prod(), b = besoin(), libres = PLACES - poses();
      $('.besoin', scene).innerHTML = eclairs(b, 'on') + eclairs(BESOIN - b, 'epargne');
      $('.prod', scene).innerHTML = eclairs(Math.min(p, 12), 'on') + (p < b ? eclairs(b - p, 'vide') : '') || '';
      S.forEach(s => {
        const r = $('.source[data-s="' + s.id + '"]', scene); $('.s-n', r).textContent = n[s.id];
        $('.moins', r).disabled = fait || n[s.id] === 0; $('.plus', r).disabled = fait || libres === 0 || n[s.id] >= s.max;
        r.classList.toggle('dort', s.par === 0); r.classList.toggle('pose', n[s.id] > 0);
      });
      $('.places', scene).textContent = libres ? libres + (libres > 1 ? ' emplacements libres' : ' emplacement libre') + ' sur ' + PLACES : 'Les ' + PLACES + ' emplacements sont pris';
      const v = $('.mix', scene); v.classList.remove('panne', 'allume', 'fume');
    }
    maj();
    $('.sources', scene).addEventListener('click', ev => {
      const b = ev.target.closest('.pm'); if (!b || b.disabled) return;
      const id = b.closest('.source').dataset.s; n[id] += b.classList.contains('plus') ? 1 : -1; sons.clic(); cacherAide(); maj();
    });
    const be = $('.eco', scene); if (be) be.addEventListener('click', () => { if (fait) return; eco = !eco; be.setAttribute('aria-pressed', eco ? 'true' : 'false'); sons.eteint(); cacherAide(); maj(); });
    $('.lancer', scene).addEventListener('click', () => {
      if (fait) return;
      const p = prod(), b = besoin(), v = $('.mix', scene);
      if (p < b) {
        errs++; sons.non(); v.classList.add('panne');
        aide(!poses() ? 'Installe d’abord des sources d’énergie avec les boutons +.' :
          n.soleil && !e.jour ? 'Panne ! La nuit, les panneaux solaires ne produisent rien. Remplace-les par une source qui marche maintenant.' :
          n.vent && !e.vent ? 'Panne ! Sans vent, les éoliennes ne tournent pas. Remplace-les par une source qui marche maintenant.' :
          e.eco && !eco && n.eau === 2 ? 'Il manque encore 2 éclairs, et on ne peut pas ajouter de barrage. Et si la ville avait besoin de moins d’électricité ?' :
          'Il manque ' + (b - p) + ' éclair' + (b - p > 1 ? 's' : '') + ' : la ville est en panne. Ajoute une source qui marche en ce moment.');
      } else if (n.charbon) {
        errs++; sons.non(); v.classList.add('allume', 'fume');
        aide('La ville est éclairée, mais la centrale à charbon fume : elle salit l’air et réchauffe le climat. Cherche un mélange sans charbon.' + (e.eco && !eco ? ' Pense aussi à ce que la ville peut éteindre…' : ''));
      } else {
        fait = true; sons.etape(); v.classList.add('allume'); maj(); v.classList.add('allume');
        bien(e.eco ? 'Bravo ! L’électricité la plus propre est celle qu’on ne gaspille pas : la ville consomme moins, et les barrages suffisent.' : e.jour ? 'Bravo ! La ville est éclairée sans fumée, grâce au soleil' + (n.eau ? ' et à l’eau.' : '.') : 'Bravo ! La ville est éclairée sans fumée, grâce au vent' + (n.eau ? ' et à l’eau.' : '.'));
        $('.lancer', scene).hidden = true; boutonSuite($('.actions', scene), 'Continuer', () => fini(errs));
      }
    });
  };

  /* ----- Calculer : une fiche, un graphique ou un tableau, et la réponse au clavier ----- */
  const DOCS = {
    fiche: d => '<div class="doc fiche-n"><span class="doc-img">' + G.d(d.d) + '</span><dl>' + d.l.map(l => '<div><dt>' + l[0] + '</dt><dd>' + l[1] + '</dd></div>').join('') + '</dl></div>',
    table: d => '<table class="doc">' + d.l.map((l, i) => '<tr>' + l.map((c, j) => (i && j ? '<td>' : '<th>') + c + (i && j ? '</td>' : '</th>')).join('') + '</tr>').join('') + '</table>',
    co2: () => '<div class="doc fiche-n"><span class="doc-img">' + G.d('voiture') + '</span><dl>' + M.CO2.map(l => '<div><dt>' + l[0] + '</dt><dd>' + l[1] + '</dd></div>').join('') + '</dl></div>',
    barres: d => { const max = Math.max.apply(null, d.v); return '<div class="doc barres" role="img" aria-label="' + d.v.map((v, i) => d.e[i] + ' ' + v + ' ' + d.u).join(', ') + '">' + d.v.map((v, i) => '<div><b>' + v + '</b><i style="--v:' + (v / max).toFixed(3) + '"></i><span>' + d.e[i] + '</span></div>').join('') + '</div>'; },
    terrain: d => '<div class="doc terrain"><div class="pre" style="--r:' + d.a / d.b + '">' + (d.p ? '<i style="width:' + d.p + '%"></i>' : '') + '<b class="larg">' + d.a + ' m</b><b class="haut">' + d.b + ' m</b></div></div>'
  };
  MECA.calcul = (e, fini) => {
    const qs = M.fabriquer(e); let k = 0, errs = 0;
    const ecoute = ev => { if (mission === null || !scene.classList.contains('m-calcul')) { document.removeEventListener('keydown', ecoute); return; } if (!$('#fin').hidden) return; const t = /^\d$/.test(ev.key) ? ev.key : ev.key === 'Backspace' ? 'x' : ev.key === 'Enter' && ev.target.tagName !== 'BUTTON' ? 'ok' : ''; const b = t && $('.pave [data-t="' + t + '"]', scene); if (b && !b.disabled) { ev.preventDefault(); b.click(); } };
    document.addEventListener('keydown', ecoute);
    const poser = () => {
      const q = qs[k]; let v = '', rate = 0, fait = false; cacherAide();
      scene.innerHTML = '<div class="calcul" data-r="' + q.r + '"><div class="enonce">' + (qs.length > 1 ? '<p class="q-num">Question ' + (k + 1) + ' sur ' + qs.length + '</p>' : '') + '<p class="question">' + typo(q.q) + '</p>' + typo(DOCS[q.doc.t](q.doc)) + '</div>' +
        '<div class="cote-pave"><p class="afficheur" aria-live="polite"><output></output> <span>' + q.u + '</span></p><div class="pave">' + ['1', '2', '3', '4', '5', '6', '7', '8', '9', 'x', '0', 'ok'].map(t => '<button type="button" data-t="' + t + '"' + (t === 'x' ? ' aria-label="Effacer"' : t === 'ok' ? ' aria-label="Valider"' : '') + '>' + (t === 'x' ? '⌫' : t === 'ok' ? 'OK' : t) + '</button>').join('') + '</div><div class="actions"></div></div></div>';
      const out = $('output', scene), rendre = () => { out.textContent = v ? M.nb(+v) : ''; $('.pave [data-t="ok"]', scene).disabled = !v; }; rendre();
      $('.pave', scene).addEventListener('mousedown', ev => ev.preventDefault());
      $$('.pave button', scene).forEach(b => b.addEventListener('click', () => {
        if (fait) return; const t = b.dataset.t;
        if (t === 'x') { v = v.slice(0, -1); sons.clic(); rendre(); return; }
        if (t !== 'ok') { if (v.length < 6) v = String(+(v + t)); sons.clic(); rendre(); return; }
        if (!v) return;
        if (+v === q.r) {
          fait = true; sons.ok(); out.parentNode.classList.add('juste'); bien('Exact ! ' + q.detail); $('.pave', scene).hidden = true;
          boutonSuite($('.actions', scene), k < qs.length - 1 ? 'Question suivante' : 'Continuer', () => { k++; if (k < qs.length) poser(); else { document.removeEventListener('keydown', ecoute); fini(errs); } });
        } else {
          errs++; rate++; sons.non(); secoue(out.parentNode, 'non'); v = ''; rendre();
          const cache = q.detail.split(/[.!]/)[0].replace(/=[^=]*$/, '= ?');      // au deuxième essai, tout le calcul sauf son résultat
          aide(rate === 1 ? q.astuce : rate === 2 ? 'Pose le calcul : ' + cache : 'La réponse est ' + M.nb(q.r) + ' ' + q.u + '. ' + q.detail);
        }
      }));
    };
    poser();
  };

  /* ----- Choisir avec un budget ----- */
  MECA.budget = (e, fini) => {
    const cartes = melange(e.cartes), pris = new Set(), best = M.meilleurs(e.cartes, e.budget).gain; let errs = 0, fait = false;
    scene.innerHTML = '<div class="budget"><div class="offres">' + cartes.map((c, i) => '<button type="button" class="offre" aria-pressed="false" data-i="' + i + '" data-cout="' + c.cout + '" data-gain="' + c.gain + '"><b>' + c.nom + '</b><span class="prix">' + c.cout + ' €</span><span class="gain">' + M.nb(c.gain) + ' ' + e.unite + ' par an</span></button>').join('') + '</div>' +
      '<div class="budget-bas"><p class="tirelire">Budget\u00a0: <b>' + e.budget + ' €</b></p><button type="button" class="gros valider" disabled>Vérifier mon choix</button><div class="actions"></div></div></div>';
    $('.offres', scene).addEventListener('click', ev => {
      const b = ev.target.closest('.offre'); if (!b || fait) return; const i = +b.dataset.i;
      if (pris.has(i)) pris.delete(i); else pris.add(i); b.setAttribute('aria-pressed', pris.has(i) ? 'true' : 'false'); sons.prend(); cacherAide(); $('.valider', scene).disabled = !pris.size;
    });
    $('.valider', scene).addEventListener('click', () => {
      const l = Array.from(pris).map(i => cartes[i]), cout = l.reduce((t, c) => t + c.cout, 0), gain = l.reduce((t, c) => t + c.gain, 0), but = e.mieux ? best : e.but;
      const total = l.map(c => c.cout).join(' + ') + (l.length > 1 ? ' = ' + cout : '') + ' €';
      if (cout > e.budget) { errs++; sons.non(); aide('Trop cher : ' + total + '. Le budget est de ' + e.budget + ' €. Que peux-tu enlever ?'); return; }
      if (gain < but) {
        errs++; sons.non();
        aide('Tu dépenses ' + cout + ' € et tu économises ' + M.nb(gain) + ' ' + e.unite + '. ' + (e.mieux ? 'On peut faire mieux ! ' : 'Il en faut ' + M.nb(but) + '. ') + (errs < 3 ? 'Cherche les choix qui rapportent beaucoup pour chaque euro.' : e.mieux ? 'Le meilleur choix économise ' + M.nb(best) + ' ' + e.unite + '.' : 'Le thermostat rapporte beaucoup : que peux-tu ajouter avec le reste ?')); return;
      }
      fait = true; sons.etape(); $$('.offre', scene).forEach(b => { b.disabled = true; }); $('.valider', scene).hidden = true;
      bien('Bravo ! ' + total + ' dépensés et ' + M.nb(gain) + ' ' + e.unite + ' économisés chaque année' + (e.mieux ? ' : impossible de faire mieux avec ce budget.' : '.'));
      boutonSuite($('.actions', scene), 'Continuer', () => fini(errs));
    });
  };

  /* ----- Les missions que l'on fait avec le doigt (gestes.js) ----- */
  let doigts = null;
  Object.assign(MECA, window.GESTES({ $, $$, scene, sons, aide, bien, dire, apres, melange, secoue, veille, age: () => age, calme: () => calme.matches, cacher: cacherAide, consigne: t => consigne(typo(t)), stop: () => clearTimeout(veilleId),
    info: t => message(t, 'astuce'), bouton: (ou, t, fn) => boutonSuite(ou, t, fn) }));

  /* ================= Le déroulement d'une mission ================= */
  function lancer(m) {
    toutArreter(); mission = m; iEtape = 0; erreurs = 0;
    $('#titre-mission').textContent = 'Mission ' + (missions(marche).indexOf(m) + 1) + ' · ' + m.titre;
    montrer('jeu'); etape();
  }
  function etape() {
    const e = mission.etapes[iEtape], n = mission.etapes.length, moi = mission;
    $('#pas').innerHTML = n > 1 ? mission.etapes.map((x, i) => '<i class="' + (i < iEtape ? 'fait' : i === iEtape ? 'ici' : '') + '"></i>').join('') : '';
    $('#pas').setAttribute('aria-label', n > 1 ? 'Étape ' + (iEtape + 1) + ' sur ' + n : '');
    consigne(e.consigne); scene.className = 'scene m-' + e.type; scene.scrollTop = 0;
    objetDit = ''; apres(() => dire(e.consigne + objetDit), 450);
    doigts = MECA[e.type](e, errs => {
      if (mission !== moi) return;
      erreurs += errs; iEtape++; clearTimeout(veilleId);
      if (iEtape < n) { sons.etape(); etape(); } else finir();
    });
  }

  function finir() {
    minuteries.forEach(clearTimeout); minuteries = [];   // la voix finit sa phrase : le bravo n'est pas coupé
    const m = mission, deja = memo.fait[age][m.id] || 0, et = age === '4' ? 3 : erreurs === 0 ? 3 : erreurs <= 3 ? 2 : 1;
    if (!deja) { try { if (joueur()) JR.resultat(et >= 2); } catch (e) { /* sans joueur */ } }      // avant noter() : la sauvegarde ferait compter la réussite deux fois
    memo.fait[age][m.id] = Math.max(et, deja); noter();
    // Un paquet de Cartes des sciences par mission réussie, une seule fois (le jeu marche aussi sans paquet.js).
    let paquet = '';
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(age === '4' ? '4' : '7', 'gardiens-' + age + '-' + m.id) || ''; } catch (e) { paquet = ''; }
    const tout = finie(marche), premiere = !deja;
    const titre = tout && premiere ? 'La ville est sauvée !' : 'Mission réussie !';
    const texte = tout && premiere ? 'Toutes les missions sont réussies : bravo, la planète peut compter sur toi !' : premiere ? 'Grâce à toi, la ville change. Va vite voir !' : 'Encore réussi ! Les bons gestes, ça s’entretient.';
    $('#fin-dedans').innerHTML = '<div class="fin-carte' + (tout && premiere ? ' finale' : '') + '"><div class="fin-etoiles" role="img" aria-label="' + et + ' étoile' + (et > 1 ? 's' : '') + ' sur 3">' + [1, 2, 3].map(k => '<i class="' + (k <= et ? 'on' : '') + '" style="--i:' + k + '">' + G.d('etoileOr') + '</i>').join('') + '</div>' +
      '<h2>' + typo(titre) + '</h2><p class="fin-texte">' + typo(texte) + '</p>' +
      (age !== '4' && m.savoir ? '<div class="savoir"><b>Le sais-tu\u00a0?</b><p>' + m.savoir + '</p></div>' : m.retiens ? '<div class="savoir retiens"><b>À retenir</b><p>' + m.retiens + '</p></div>' : '') +
      (paquet ? '<a class="paquet" id="lien-paquet" href="' + paquet + '"><svg viewBox="0 0 60 70" aria-hidden="true"><rect x="6" y="6" width="48" height="60" rx="7" fill="#3f8fd4"/><rect x="6" y="6" width="48" height="16" rx="7" fill="#2f6fae"/><path d="M30 28l4.5 9.5 10.5 1.2-7.8 7.2 2.1 10.3L30 51l-9.3 5.2 2.1-10.3-7.8-7.2 10.5-1.2Z" fill="#ffcf4a"/></svg><span><b>Un paquet de Cartes des sciences\u00a0!</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="actions"><button type="button" class="gros" id="fin-suite">Voir la ville' + FLECHE + '</button>' + ECOUTE + '</div></div>';
    const f = $('#fin'); f.hidden = false; f.className = 'voile ouvert';
    sons.fanfare(); Fete.lancer(tout && premiere ? 160 : 90);
    finDite = titre + ' ' + (m.retiens || texte) + (paquet ? ' Tu gagnes un paquet de cartes ! Touche le cadre jaune pour l’ouvrir, ou le bouton vert pour voir la ville.' : ' Touche le bouton vert pour voir la ville.');
    apres(() => dire(finDite, false, true), 600);
    $('#fin-dedans .ecoute').addEventListener('click', () => dire(finDite, true));
    $('#fin-suite').addEventListener('click', () => { sons.clic(); fermerFin(); carte(premiere ? m.villes[0] : null); });
    apres(() => { try { $('#fin-suite').focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 700);
  }
  function fermerFin() { toutArreter(); Fete.vider(); $('#fin').hidden = true; }

  /* ---------- Boutons de la barre ---------- */
  const entrer = e => { marche = e; age = ETAPES[e].serie; document.body.dataset.age = age; carte(); };
  $$('.age').forEach(b => b.addEventListener('click', () => { audio(); sons.etape(); entrer(choisirMarche(b.dataset.age)); }));
  $('#marches').addEventListener('click', ev => { const b = ev.target.closest('.marche'); if (!b) return; audio(); sons.clic(); entrer(+b.dataset.e); });
  $('#btn-retour').addEventListener('click', () => { sons.clic(); if (document.body.dataset.ecran === 'jeu') carte(); else accueil(); });
  const majSon = () => { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); };
  $('#btn-son').addEventListener('click', () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.ok(); } });
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  document.addEventListener('keydown', ev => { if (ev.key === 'Escape' && !$('#fin').hidden) $('#fin-suite').click(); });

  v3Non = !peut3D(); majSon(); accueil();
  document.documentElement.classList.add('pret');
  window.Gardiens = { vue3D: () => v3, lire: () => doigts && doigts.lire ? doigts.lire() : null, ecran: MECA.ecran, entrer, etat: () => ({ marche, age, mission: mission && mission.id, etape: iEtape }), jouer: (e, id) => { entrer(e); lancer(missions(e).find(m => m.id === id)); } };      // pour les robots d'essai
})();
