/* La fabrique d'histoires : écouter, lire, comprendre et inventer des histoires, pour les enfants de 4 et 7 ans.
 * Rien n'est envoyé nulle part : la progression et la bibliothèque restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const H = window.Histoires, D = window.Dessins, P = H.PERSOS;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const suite = n => Array.from({ length: n }, (x, i) => i);
  // Typographie : apostrophes courbes, espaces insécables avant ? ! : ; et dans les guillemets.
  const typo = s => String(s).replace(/'/g, '’').replace(/ ([?!;:»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/— /g, '—\u00a0');
  const html = s => typo(s).replace(/&/g, '&amp;').replace(/</g, '&lt;');
  const paras = t => t.split('\n').map(l => '<p>' + html(l) + '</p>').join('');
  const attr = s => html(s).replace(/"/g, '&quot;');

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-histoires-v1';
  let memo = { muet: false, fait: { 4: {}, 7: {}, 9: {} }, biblio: [] };
  try { const lu = JSON.parse(localStorage.getItem(CLE) || '{}'); memo.muet = !!lu.muet;
    // une mémoire abîmée est reprise morceau par morceau : ce qui est illisible est oublié, le reste est gardé
    ['4', '7', '9'].forEach(a => { const f = lu.fait && lu.fait[a]; if (f && typeof f === 'object') Object.keys(f).forEach(k => { if ([1, 2, 3].indexOf(f[k]) >= 0) memo.fait[a][k] = f[k]; }); });
    memo.biblio = Array.isArray(lu.biblio) ? lu.biblio.filter(b => b && /^[47]$/.test(b.age) && H.composer(b.age, b)).slice(0, 12) : []; } catch (e) { /* mode privé : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '', livre = null, erreurs = 0;
  const porte = () => age === '4' ? '4' : '7';      // l'atelier et la bibliothèque ont deux écritures ; les livres, trois séries
  /* Le niveau suit l'enfant (joueurs.js) */
  const JR = window.Joueurs, joueur = () => { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }, cran = () => joueur() ? JR.difficulte() : 0;
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  const nbLus = a => H.LIVRES[a].filter(h => memo.fait[a][h.id]).length, finie = a => nbLus(a) >= H.LIVRES[a].length;
  const serieDe = p => p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && nbLus('9') > 0) ? '9' : p;
  const livres = () => H.LIVRES[age] || [];
  const etoilesDe = h => memo.fait[age][h.id] || 0;
  const nbFaits = () => livres().filter(etoilesDe).length;
  const mesHistoires = () => memo.biblio.filter(b => String(b.age) === porte());
  const MAX_BIBLIO = 12;

  /* ---------- Dessins d'interface ---------- */
  const trait = (d, e) => '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + d + '" fill="none" stroke="currentColor" stroke-width="' + (e || 3.2) + '" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  const ICONES = {
    droite: trait('M9 5l7 7-7 7'), gauche: trait('M15 5l-7 7 7 7'), coche: trait('M5 12.500l4.500 4.500L19 7', 3.6), croix: trait('M6 6l12 12M18 6 6 18', 3.6),
    son: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9.500h3.500L12 6v12l-4.500-3.500H4z" fill="currentColor"/><path d="M15.500 9a4.500 4.500 0 0 1 0 6M18 6.500a8 8 0 0 1 0 11" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/></svg>',
    etoile: '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6 6.600.9-4.800 4.600 1.200 6.500-5.900-3.200-5.900 3.200 1.200-6.500-4.800-4.600 6.600-.9Z" fill="currentColor" stroke="#1d2b4f" stroke-width="1.500" stroke-linejoin="round"/></svg>',
    de: '<svg viewBox="0 0 48 48" aria-hidden="true"><rect x="6" y="6" width="36" height="36" rx="9" fill="#fff" stroke="#1d2b4f" stroke-width="3" transform="rotate(-8 24 24)"/><g fill="#7b4bb8"><circle cx="16" cy="17" r="3.400"/><circle cx="31" cy="15" r="3.400"/><circle cx="24" cy="24" r="3.400"/><circle cx="17" cy="33" r="3.400"/><circle cx="32" cy="31" r="3.400"/></g></svg>',
    corbeille: trait('M5 7h14M10 7V4h4v3M7 7l1 13h8l1-13M10 11v6M14 11v6', 2.2),
    paquet: '<svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e8743b" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3f78c4" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fbf3e0" stroke="#1d2b4f" stroke-width="3"/><path d="M40 28l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2c14e" stroke="#1d2b4f" stroke-width="2.400" stroke-linejoin="round"/><path d="M24 78h32" stroke="#1d2b4f" stroke-width="3" stroke-linecap="round"/></svg>',
    debut: '<svg viewBox="0 0 54 24" aria-hidden="true"><rect x="2" y="3" width="14" height="18" rx="4" fill="currentColor"/><rect x="20" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/><rect x="38" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/></svg>',
    milieu: '<svg viewBox="0 0 54 24" aria-hidden="true"><rect x="2" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/><rect x="20" y="3" width="14" height="18" rx="4" fill="currentColor"/><rect x="38" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/></svg>',
    fin: '<svg viewBox="0 0 54 24" aria-hidden="true"><rect x="2" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/><rect x="20" y="3" width="14" height="18" rx="4" fill="none" stroke="currentColor" stroke-width="2.500"/><rect x="38" y="3" width="14" height="18" rx="4" fill="currentColor"/></svg>'
  };
  const etoiles = n => '<span class="etoiles" aria-hidden="true">' + [1, 2, 3].map(i => '<i class="' + (i <= n ? 'pleine' : '') + '">' + ICONES.etoile + '</i>').join('') + '</span>';

  /* ---------- Le décor : une étagère de livres au pied de l'écran, des étoiles de papier ---------- */
  function decorer() {
    let g = 7919; const r = () => (g = (g * 16807) % 2147483647) / 2147483647;
    const teintes = ['#e8504a', '#f2a23a', '#f2c14e', '#6fbb52', '#4fb6e8', '#5b6fb0', '#9b7bd6', '#f2867c', '#3f8f6a'];
    let s = '<rect y="146" width="1200" height="14" fill="#8a5a36"/><rect y="142" width="1200" height="6" fill="#a06a3f"/>', x = -6;
    while (x < 1200) {
      const l = 22 + r() * 26, h = 70 + r() * 62, c = teintes[Math.floor(r() * teintes.length)], penche = r() < .1;
      s += '<g' + (penche ? ' transform="rotate(-9 ' + x + ' 146)"' : '') + '><rect x="' + x.toFixed(1) + '" y="' + (146 - h).toFixed(1) + '" width="' + l.toFixed(1) + '" height="' + h.toFixed(1) + '" rx="3" fill="' + c + '"/>' +
        '<rect x="' + (x + 3).toFixed(1) + '" y="' + (146 - h + 10).toFixed(1) + '" width="' + (l - 6).toFixed(1) + '" height="5" rx="2" fill="#fff" opacity=".55"/><rect x="' + (x + 3).toFixed(1) + '" y="' + (146 - 18).toFixed(1) + '" width="' + (l - 6).toFixed(1) + '" height="4" rx="2" fill="#1d2b4f" opacity=".25"/></g>';
      x += l + (penche ? 14 : 1.5);
    }
    $('#etagere').innerHTML = s;
    let a = '';
    for (let i = 0; i < 16; i++) a += '<i style="left:' + (r() * 96).toFixed(1) + '%;top:' + (r() * 78).toFixed(1) + '%;--t:' + (10 + r() * 22).toFixed(0) + 'px;--d:' + (r() * 6).toFixed(1) + 's">' + ICONES.etoile + '</i>';
    $('.astres').innerHTML = a;
  }

  /* ---------- La fête de fin d'histoire : une pluie d'étoiles et de petits papiers ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, Ht = 0;
    const TEINTES = ['#e8504a', '#f2c14e', '#6fbb52', '#4fb6e8', '#9b7bd6', '#fff', '#ff8fb3'];
    function image() {
      marche = 0; x.clearRect(0, 0, L, Ht); if (!bouts.length) return;
      bouts = bouts.filter(b => b.y < Ht + 40 && b.vie > 0);
      for (const b of bouts) {
        b.vy += .16; b.vx *= .99; b.x += b.vx; b.y += b.vy; b.a += b.va; b.vie--;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f) { for (let i = 0; i < 10; i++) { const q = i % 2 ? b.r * .45 : b.r, t = i * Math.PI / 5; x.lineTo(Math.sin(t) * q, -Math.cos(t) * q); } } else x.rect(-b.r * .6, -b.r * .35, b.r * 1.2, b.r * .7);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; }, lancer(n) {
      if (calme.matches) return;
      const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; Ht = innerHeight; c.width = L * d; c.height = Ht * d; x.setTransform(d, 0, 0, d, 0, 0);
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: Ht * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 6 + Math.random() * 8, c: TEINTES[i % TEINTES.length], f: i % 3 === 0, vie: 150 + Math.random() * 60 }); }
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
    page() { souffle(0, .22, 2400, .22); souffle(.1, .16, 3600, .12); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    retire() { note(520, 0, .1, 'triangle', .1, 360); },
    oups() { note(392, 0, .16, 'sine', .12); note(330, .15, .26, 'sine', .12); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); },
    etoile(i) { note([784, 988, 1319][i % 3], 0, .4, 'sine', .14); note([784, 988, 1319][i % 3] * 2, .05, .3, 'sine', .05); },
    magie() { [659, 784, 988, 1175, 1568].forEach((f, i) => note(f, i * .06, .3, 'sine', .1)); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); }
  };

  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); speechSynthesis.addEventListener && speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(texte) {
    if (memo.muet || !('speechSynthesis' in window) || !texte) return;
    try { speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(typo(texte).replace(/[«»—]/g, ' ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === '4' ? .86 : .94; u.pitch = 1.08; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }
  // Le temps de laisser la voix finir avant de passer à la suite (les 7 ans lisent : la voix ne parle que si on la demande).
  const pause = t => age === '4' && !memo.muet ? 1300 + (t || '').length * 62 : 1500;

  /* ---------- Écrans ---------- */
  let minuteries = [], scene = null, sous = '';
  const plusTard = (f, ms) => { const m = setTimeout(f, ms); minuteries.push(m); return m; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; taire(); };
  const pastille = t => '<span class="pastille">' + html(t) + '</span>';

  function montrer(ecran) {
    toutArreter();
    document.body.dataset.ecran = ecran; document.body.dataset.age = document.body.dataset.serie = age;
    ['accueil', 'rayon', 'jeu'].forEach(e => { $('#' + e).hidden = e !== ecran; });
    const b = $('#btn-rayon'); b.hidden = ecran === 'accueil';
    $('span', b).textContent = ecran === 'rayon' ? 'Accueil' : 'Livres';
    b.setAttribute('aria-label', ecran === 'rayon' ? 'Retour à l\u2019accueil' : 'Retour aux livres');
    $('#barre-centre').className = ''; $('#barre-centre').innerHTML = ecran === 'rayon' ? pastille(nbFaits() + ' / ' + livres().length + ' livres') : '';
    $('#reecouter').hidden = ecran !== 'rayon' || age !== '4' || !window.speechSynthesis;
    $('#btn-relire').hidden = true; sous = '';
    if (ecran === 'jeu') { scene = $('#scene'); scene.className = 'scene'; scene.innerHTML = ''; }
    mesurer();
  }
  // La place libre pour le jeu, donnée au CSS : les images se taillent dessus, dans les deux sens de l'écran.
  function mesurer() {
    const s = $('#scene'), l = $('#livres');
    if (s && s.clientWidth) { s.style.setProperty('--sl', s.clientWidth + 'px'); s.style.setProperty('--sh', s.clientHeight + 'px'); }
    if (l && l.clientWidth) { l.style.setProperty('--rl', l.clientWidth + 'px'); l.style.setProperty('--rh', l.clientHeight + 'px'); }
  }

  /* Accueil : les images des histoires défilent dans un livre ouvert */
  function accueil() {
    const toutes = melange(H.LIVRES['4'].concat(H.LIVRES['7'], H.LIVRES['9']).map(h => h.pages[h.pages.length - 1].s)); let i = 0;
    const v = $('#vedette'); v.innerHTML = '<div class="grand-livre"><div class="page-image"></div><div class="plume">' + D.objet('plume') + '</div></div>';
    const tourner = () => { const a = $('.page-image', v); a.classList.remove('entre'); void a.offsetWidth; a.innerHTML = D.scene(toutes[i++ % toutes.length]); a.classList.add('entre'); };
    tourner(); setInterval(() => { if (document.body.dataset.ecran === 'accueil' && !document.hidden) tourner(); }, 3600);
  }

  /* Le rayon : six livres, l'atelier et la bibliothèque */
  function couverture(h, classe) {
    return '<span class="couv ' + (classe || '') + '" style="--c:' + (h.c || '#9b7bd6') + '"><span class="couv-image">' + D.scene(h.pages[0].s) + '</span></span>';
  }
  function rayon() {
    livre = null; montrer('rayon');
    const hs = livres(), prochaine = hs.find(h => !etoilesDe(h)), n = mesHistoires().length;
    $('#plusFacile').hidden = age === '4'; $('#plusDifficile').hidden = age === '9' || age === '7' && !(finie('7') || nbLus('9') > 0 || cran() >= 8.8);
    $('#titre-rayon').textContent = age === '4' ? 'Choisis une histoire' : 'Choisis une histoire à lire';
    $('#livres').innerHTML = hs.map((h, i) => {
      const e = etoilesDe(h), cache = age !== '4' && !e, titre = cache ? 'Histoire ' + (i + 1) : h.titre;
      return '<button type="button" class="livre' + (e ? ' lu' : '') + (h === prochaine ? ' prochaine' : '') + '" data-id="' + h.id + '" aria-label="' + attr(titre + (e ? ', terminée, ' + e + ' étoile' + (e > 1 ? 's' : '') : cache ? ', titre à trouver' : '')) + '">' +
        couverture(h) + '<span class="livre-titre">' + html(titre) + '</span>' + etoiles(e) + '</button>';
    }).join('') +
      '<button type="button" class="livre special atelier" id="tuile-atelier"><span class="couv" style="--c:#7b4bb8"><span class="couv-image dessin-seul">' + D.objet('plume') + '</span></span><span class="livre-titre">' + (age === '4' ? 'J’invente une histoire' : 'J’écris mon histoire') + '</span></button>' +
      '<button type="button" class="livre special etagere-perso" id="tuile-biblio"><span class="couv" style="--c:#3f8f6a"><span class="couv-image dessin-seul">' + D.objet('etoile') + '</span></span><span class="livre-titre">Mes histoires <b>' + n + '</b></span></button>';
    $$('#livres .livre[data-id]').forEach(b => { b.onclick = () => { audio(); sons.clic(); ouvrirLivre(hs.find(h => h.id === b.dataset.id)); }; });
    $('#tuile-atelier').onclick = () => { audio(); sons.magie(); atelier(); };
    $('#tuile-biblio').onclick = () => { audio(); sons.clic(); bibliotheque(); };
    if (age === '4') dire(CHOISIR);
  }
  const CHOISIR = 'Choisis une histoire, ou invente la tienne !';

  /* ---------- Outils de jeu ---------- */
  function consigne(texte, o) {
    o = o || {}; const c = $('#consigne');
    $('#consigne-txt').textContent = typo(texte); c.dataset.dit = o.dit || texte;
    c.classList.remove('saute'); void c.offsetWidth; c.classList.add('saute');
    if (!o.muet && (age === '4' || o.parle)) dire(o.dit || texte);
    mesurer();
  }
  // Remplir la scène sans perdre le clavier : si l'enfant jouait au clavier, on redonne la main au premier bouton.
  function peindre(classe, dedans) {
    const clavier = scene.contains(document.activeElement);
    scene.className = 'scene ' + classe; scene.innerHTML = (sous ? '<span class="sous-pas" aria-hidden="true">' + sous + '</span>' : '') + dedans; mesurer();
    if (clavier) { const b = $('button:not([disabled])', scene); if (b) b.focus(); }
  }
  // Faire glisser une carte vers une case (au doigt ou à la souris) ; un simple appui reste un clic.
  function glissable(elm, opt) {
    let depart = null, bouge = false, survol = null;
    const sous2 = (x, y) => document.elementsFromPoint(x, y).find(e => e !== elm && !elm.contains(e) && e.matches && e.matches(opt.cibles));
    elm.addEventListener('pointerdown', e => {
      if (elm.disabled || (e.button && e.button !== 0)) return;
      depart = { x: e.clientX, y: e.clientY }; bouge = false; try { elm.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } audio();
    });
    elm.addEventListener('pointermove', e => {
      if (!depart) return; const dx = e.clientX - depart.x, dy = e.clientY - depart.y;
      if (!bouge && Math.hypot(dx, dy) > 10) { bouge = true; elm.classList.add('porte'); }
      if (!bouge) return;
      elm.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.05)';
      const c = sous2(e.clientX, e.clientY); if (c !== survol) { if (survol) survol.classList.remove('survol'); survol = c || null; if (survol) survol.classList.add('survol'); }
    });
    const fin = e => {
      if (!depart) return; depart = null; if (survol) survol.classList.remove('survol'); survol = null;
      if (!bouge) return;
      elm.dataset.glisse = '1'; setTimeout(() => { delete elm.dataset.glisse; }, 80); // le clic qui suit le lâcher ne compte pas
      const c = e.type === 'pointerup' ? sous2(e.clientX, e.clientY) : null;
      elm.classList.remove('porte'); elm.style.transform = '';
      if (c) opt.surDepot(c);
    };
    elm.addEventListener('pointerup', fin); elm.addEventListener('pointercancel', fin);
  }

  /* ---------- Une question à choix : images, personnages, visages ou phrases ---------- */
  function qcm(o, fini) {
    let errs = 0, clos = false;
    peindre('sc-qcm ' + o.classe, '<div class="qcm">' + (o.haut ? '<div class="haut">' + o.haut + '</div>' : '') + '<div class="bas">' + (o.puce ? '<p class="puce">' + html(o.puce) + '</p>' : '') +
      '<div class="options" style="--n:' + o.options.length + '">' + o.options.map((p, k) => '<button type="button" class="option ' + (p.classe || '') + '" data-k="' + k + '"' + (p.label ? ' aria-label="' + attr(p.label) + '"' : '') + '>' + p.html + '<i class="marque" aria-hidden="true"></i></button>').join('') + '</div></div></div>');
    consigne(o.texte, { dit: o.dit });
    $$('.option', scene).forEach(b => {
      b.onclick = () => {
        if (clos || b.disabled) return; audio(); const p = o.options[+b.dataset.k];
        if (p.bon) {
          clos = true; sons.bon(); b.classList.add('juste'); $('.marque', b).innerHTML = ICONES.coche;
          $$('.option', scene).forEach(z => { if (z !== b) { z.classList.add('eteinte'); z.disabled = true; } });
          if (o.bravo) consigne(o.bravo, { muet: !!o.surJuste });
          if (o.surJuste) o.surJuste(p);
          plusTard(() => fini(errs), pause(o.bravo));
        } else {
          errs++; sons.oups(); b.classList.add('faux'); $('.marque', b).innerHTML = ICONES.croix; b.disabled = true;
          plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); }, 650);
          consigne(o.aideDe ? o.aideDe(p) : o.aide || 'Essaie encore.');
        }
      };
    });
  }
  // Plusieurs questions à la suite, avec un petit compteur.
  function serie(items, faire, fini) {
    let k = 0, errs = 0;
    const va = () => { sous = (k + 1) + '/' + items.length; faire(items[k], e => { errs += e; k++; if (k < items.length) va(); else { sous = ''; fini(errs); } }); };
    va();
  }

  /* ---------- Remettre dans l'ordre : des images (4 ans) ou des phrases (7 ans) ---------- */
  function ordonner(o, fini) {
    const n = o.items.length; let ordre, essais = 0, errs = 0, bloque = false;
    do { ordre = melange(suite(n)); } while (ordre.every((v, k) => v === k));
    peindre('sc-ordre ' + o.classe, '<div class="ordre" style="--n:' + n + '"><div class="cases">' + suite(n).map(k => '<div class="case" data-k="' + k + '"><b aria-hidden="true">' + (k + 1) + '</b></div>').join('') + '</div>' +
      '<div class="reserve">' + ordre.map(v => '<div class="place" data-v="' + v + '"><button type="button" class="carte-o" data-v="' + v + '" aria-label="' + attr(o.labels[v]) + '">' + o.items[v] + '<i class="marque" aria-hidden="true"></i></button></div>').join('') + '</div></div>');
    consigne(o.texte);
    const cases = $$('.case', scene), carteDe = c => $('.carte-o', c), libre = () => cases.find(c => !carteDe(c));
    const ranger = b => { $('.place[data-v="' + b.dataset.v + '"]', scene).appendChild(b); b.classList.remove('faux'); b.setAttribute('aria-label', o.labels[+b.dataset.v]); };
    const poser = (b, c) => {
      const occupant = carteDe(c); if (occupant) { if (occupant.disabled) return; ranger(occupant); }
      c.appendChild(b); b.setAttribute('aria-label', 'Place ' + (+c.dataset.k + 1) + ' : ' + o.labels[+b.dataset.v]); sons.pose();
      if (!libre()) verifier();
    };
    function verifier() {
      bloque = true;
      const faux = cases.filter(c => +carteDe(c).dataset.v !== +c.dataset.k);
      cases.forEach(c => { const b = carteDe(c); if (faux.indexOf(c) < 0) { b.classList.add('juste'); b.disabled = true; $('.marque', b).innerHTML = ICONES.coche; } });
      if (!faux.length) { sons.bon(); consigne(o.bravo); plusTard(() => fini(errs), pause(o.bravo) + 300); return; }
      errs++; essais++; sons.oups(); faux.forEach(c => { const b = carteDe(c); b.classList.add('faux'); $('.marque', b).innerHTML = ICONES.croix; });
      plusTard(() => {
        faux.forEach(c => ranger(carteDe(c))); bloque = false;
        if (essais >= 2) { // un coup de pouce : la première carte mal placée se range toute seule
          const c = faux[0], b = $('.carte-o[data-v="' + c.dataset.k + '"]', scene);
          c.appendChild(b); b.classList.add('juste'); b.disabled = true; $('.marque', b).innerHTML = ICONES.coche; sons.pose();
          consigne('Je t\'aide : regarde la place numéro ' + (+c.dataset.k + 1) + '. À toi de finir !');
          if (!libre()) verifier();
        } else consigne(o.aide);
      }, 900);
    }
    $$('.carte-o', scene).forEach(b => {
      b.onclick = () => {
        if (bloque || b.disabled || b.dataset.glisse) return; audio();
        if (b.parentNode.classList.contains('case')) { sons.retire(); ranger(b); } else { const c = libre(); if (c) poser(b, c); }
        b.focus();
      };
      glissable(b, { cibles: '.case, .reserve', surDepot: c => { if (bloque) return; if (c.classList.contains('case')) poser(b, c); else if (b.parentNode.classList.contains('case')) { sons.retire(); ranger(b); } } });
    });
  }

  /* ---------- La liseuse : une image, un texte, on tourne les pages ---------- */
  function liseuse(o, fini) {
    const n = o.pages.length; let i = 0, devine = !o.suite, premiere = true;
    function afficher() {
      const p = o.pages[i], dernier = i === n - 1;
      peindre('sc-liseuse', '<div class="liseuse"><div class="cadre">' + D.scene(p.s) + '<span class="folio" aria-hidden="true">' + (i + 1) + '/' + n + '</span></div>' +
        '<div class="cote-texte"><div class="texte-page" tabindex="0">' + paras(p.t) + '</div>' +
        '<div class="commandes"><button type="button" class="rond" id="l-avant" aria-label="Page précédente"' + (i ? '' : ' disabled') + '>' + ICONES.gauche + '</button>' +
        '<button type="button" class="rond" id="l-ecoute" aria-label="Écouter cette page">' + ICONES.son + '</button>' +
        '<button type="button" class="gros" id="l-apres">' + (dernier ? html(o.finTexte || 'Fini') + ICONES.coche : 'La suite' + ICONES.droite) + '</button></div></div></div>');
      if (premiere) { premiere = false; consigne(o.texte, { muet: true }); }
      if (o.parle) { const debut = i === 0 && o.dit ? o.dit + ' ' : '', fin = i === 0 && !dernier && age === '4' ? ' Touche le gros bouton pour tourner la page.' : ''; plusTard(() => dire(debut + p.t + fin), 350); plusTard(() => { const b = $('#l-apres'); if (b) b.classList.add('appel'); }, 1200 + (debut + p.t).length * 68); }
      $('#l-avant').onclick = () => { if (!i) return; sons.page(); i--; afficher(); };
      $('#l-ecoute').onclick = () => { audio(); dire(p.t); };
      $('#l-apres').onclick = () => {
        audio(); toutArreter();
        if (dernier) { sons.clic(); return fini(0); }
        if (!devine && i === n - 2) { devine = true; return deviner(); }
        sons.page(); i++; afficher();
      };
    }
    function deviner() { // avant la dernière page : que va-t-il se passer ?
      qcm({ texte: o.suite.q, classe: 'q-images', options: melange([{ html: D.scene(o.pages[n - 1].s), bon: true, label: 'Première idée' }, { html: D.scene(o.suite.faux), label: 'Autre idée' }]).map((x, k) => Object.assign(x, { label: 'Idée ' + (k + 1) })),
        bravo: 'Bien deviné ! Écoute la fin.', aide: 'Hé non ! Regarde bien l\'autre image.' }, () => { i = n - 1; afficher(); });
    }
    afficher();
  }

  /* ---------- Les étapes d'un livre ---------- */
  const cadre = s => '<div class="cadre">' + D.scene(s) + '</div>';
  const papier = t => '<div class="papier">' + paras(t) + '</div>';
  const TYPES = { qui: 'Qui ?', ou: 'Où ?', quand: 'Quand ?', pourquoi: 'Pourquoi ?', quoi: 'Quoi ?', devine: 'À deviner !' };
  const ETAPES = {
    // 4 ans
    ecoute(h, fini) { liseuse({ pages: h.pages, suite: h.suite, parle: true, texte: 'Écoute bien l\'histoire, puis touche la flèche.', dit: h.titre + '.' }, fini); },
    images(h, fini) {
      ordonner({ classe: 'o-images', items: h.pages.map(p => D.scene(p.s)), labels: h.pages.map(p => 'Image : ' + p.t), texte: 'Remets les images dans l\'ordre de l\'histoire. Touche d\'abord le début !',
        bravo: 'Bravo ! L\'histoire est dans le bon ordre.', aide: 'Presque ! Les images avec une coche sont bien rangées. Replace les autres.' }, fini);
    },
    qui(h, fini) {
      const q = h.qui;
      qcm({ texte: q.q, classe: 'q-persos', options: melange([q.bon].concat(q.autres)).map(x => ({ html: D.perso(x, 'joie') + '<span class="nom">' + html(P[x].nom) + '</span>', bon: x === q.bon, label: P[x].long, long: P[x].long })),
        bravo: 'Oui ! C\'est ' + P[q.bon].long + '.', aideDe: p => 'Non, ça, c\'est ' + p.long + '. Essaie encore.' }, fini);
    },
    emotion(h, fini) {
      const e = h.emotion, g = P[e.qui].g === 'f' ? 1 : 0;
      qcm({ texte: e.q, classe: 'q-visages cote', haut: cadre(h.pages[e.page].s), options: melange([e.bon].concat(e.autres)).map(m => ({ html: D.tete(e.qui, m, e.opt) + '<span class="nom">' + html(H.HUMEURS[m].mot[g]) + '</span>', bon: m === e.bon, label: H.HUMEURS[m].mot[g], m: m })),
        bravo: 'Oui ! ' + P[e.qui].nom + ' ' + H.HUMEURS[e.bon].phrase[g] + '.', aideDe: p => 'Non, ' + P[e.qui].nom + ' n\'est pas ' + H.HUMEURS[p.m].mot[g] + '. Regarde bien son visage sur l\'image.' }, fini);
    },
    intrus(h, fini) {
      const deux = melange(suite(h.pages.length)).slice(0, 2);
      qcm({ texte: 'Une image ne va pas avec cette histoire. Laquelle ?', classe: 'q-images', options: melange(deux.map(k => ({ html: D.scene(h.pages[k].s) })).concat([{ html: D.scene(h.intrus), bon: true }])).map((x, k) => Object.assign(x, { label: 'Image ' + (k + 1) })),
        bravo: 'Bien vu ! Cette image vient d\'une autre histoire.', aide: 'Cette image est bien dans l\'histoire. Cherche encore.' }, fini);
    },
    // 7 ans
    lecture(h, fini) { liseuse({ pages: h.pages, texte: 'Lis l\'histoire, page après page.', finTexte: 'J\'ai tout lu' }, fini); },
    questions(h, fini) {
      serie(h.questions, (q, apres) => qcm({ texte: q.q, classe: 'q-textes', puce: TYPES[q.type], options: melange(q.r.map((t, k) => ({ html: '<span>' + html(t) + '</span>', bon: k === 0 }))),
        bravo: q.type === 'devine' ? 'Bien deviné ! Il fallait réfléchir à toute l\'histoire.' : 'Bonne réponse !', aide: 'Pas tout à fait. Tu peux relire l\'histoire.' }, apres), fini);
    },
    vraifaux(h, fini) {
      serie(melange(h.vf), (v, apres) => qcm({ texte: 'Vrai ou faux ?', classe: 'q-vf cote', haut: papier(v[0]), options: [{ html: ICONES.coche + '<span>Vrai</span>', bon: v[1], classe: 'b-vrai' }, { html: ICONES.croix + '<span>Faux</span>', bon: !v[1], classe: 'b-faux' }],
        bravo: v[1] ? 'Oui, c\'est vrai !' : 'Oui, c\'est faux !', aide: 'Hé non ! Relis bien l\'histoire.' }, apres), fini);
    },
    phrases(h, fini) {
      ordonner({ classe: 'o-phrases', items: h.ordre.map(p => '<span>' + html(p) + '</span>'), labels: h.ordre, texte: 'Remets les phrases dans l\'ordre de l\'histoire.',
        bravo: 'Bravo ! Les phrases sont dans le bon ordre.', aide: 'Presque ! Les phrases avec une coche sont bien rangées. Replace les autres.' }, fini);
    },
    parties(h, fini) {
      const NOMS = { debut: 'Début', milieu: 'Milieu', fin: 'Fin' }, BRAVO = { debut: 'Oui ! Au début, on découvre les personnages.', milieu: 'Oui ! Au milieu, il se passe quelque chose.', fin: 'Oui ! À la fin, tout s\'arrange.' };
      serie(melange([[h.pages[0].t, 'debut'], [h.pages[1 + Math.floor(Math.random() * 2)].t, 'milieu'], [h.pages[3].t, 'fin']]), (x, apres) => qcm({ texte: 'Ce passage, c\'est le début, le milieu ou la fin de l\'histoire ?', classe: 'q-textes q-parties cote', haut: papier(x[0]),
        options: ['debut', 'milieu', 'fin'].map(k => ({ html: ICONES[k] + '<span>' + NOMS[k] + '</span>', bon: k === x[1] })), bravo: BRAVO[x[1]], aide: 'Pas tout à fait. Souviens-toi de l\'ordre de l\'histoire.' }, apres), fini);
    },
    liaison(h, fini) {
      const bouts = h.liaison.split(/\{[^}]+\}/), trous = (h.liaison.match(/\{[^}]+\}/g) || []).map(t => t.slice(1, -1).split('|')); let k = 0, errs = 0;
      const texte = () => bouts.map((b, j) => html(b) + (j < trous.length ? '<span class="trou' + (j < k ? ' plein' : j === k ? ' ici' : '') + '">' + (j < k ? html(trous[j][0]) : '…') + '</span>' : '')).join('');
      function afficher() {
        peindre('sc-qcm q-liaison cote', '<div class="qcm"><div class="haut"><div class="papier trous"><p>' + texte() + '</p></div></div><div class="bas"><div class="options" style="--n:3">' + melange(trous[k]).map(m => '<button type="button" class="option" data-m="' + attr(m) + '"><span>' + html(m) + '</span><i class="marque" aria-hidden="true"></i></button>').join('') + '</div></div></div>');
        $$('.option', scene).forEach(b => {
          b.onclick = () => {
            if (b.disabled) return; audio();
            if (b.dataset.m === typo(trous[k][0])) { sons.bon(); k++; if (k < trous.length) { consigne('Oui ! Et le mot suivant ?'); afficher(); } else { $('.papier p', scene).innerHTML = texte(); $$('.option', scene).forEach(z => { z.disabled = true; z.classList.add(z === b ? 'juste' : 'eteinte'); }); $('.marque', b).innerHTML = ICONES.coche; consigne('Bravo ! Le texte est complet.'); plusTard(() => fini(errs), 1700); } }
            else { errs++; sons.oups(); b.classList.add('faux'); b.disabled = true; $('.marque', b).innerHTML = ICONES.croix; plusTard(() => { b.classList.remove('faux'); b.classList.add('eteinte'); }, 650); consigne('Ce mot ne va pas ici. Relis la phrase avec un autre mot.'); }
          };
        });
      }
      consigne('Choisis le bon petit mot pour relier les phrases.'); afficher();
    },
    ponct(h, fini) {
      const BRAVO = { '.': 'Oui ! Le point termine une phrase dite calmement.', '?': 'Oui ! Le point d\'interrogation sert à poser une question.', '!': 'Oui ! Le point d\'exclamation montre que l\'on s\'écrie.' };
      serie(h.ponct, (p, apres) => qcm({ texte: 'Quelle phrase faut-il choisir ? Regarde bien le dernier signe.', classe: 'q-textes q-ponct cote', haut: papier(p.qui),
        options: ['.', '?', '!'].map(s => ({ html: '<span>' + html(p.base + (s === '.' ? '' : ' ')) + '<b class="signe">' + s + '</b></span>', bon: s === p.bon, label: p.base + ' ' + ({ '.': 'point', '?': 'point d\'interrogation', '!': 'point d\'exclamation' })[s] })),
        bravo: BRAVO[p.bon], aide: 'Lis la situation : est-ce une question, un cri, ou une phrase calme ?', surJuste: () => dire(p.base + (p.bon === '.' ? '.' : ' ' + p.bon)) }, apres), fini);
    },
    // la série difficile : prouver, comprendre un mot par sa phrase, se mettre à la place de quelqu'un, résumer
    preuves(h, fini) {
      serie(h.preuves, (q, apres) => qcm({ texte: q.q, classe: 'q-textes q-preuves', puce: 'La preuve', options: melange(q.r.map((t, k) => ({ html: '<span>« ' + html(t) + ' »</span>'.replace('« ', '«\u00a0').replace(' »', '\u00a0»'), bon: k === 0 }))),
        bravo: 'Oui ! Cette phrase le prouve.', aide: 'Cette phrase est bien dans l\'histoire, mais elle ne le prouve pas. Tu peux relire.' }, apres), fini);
    },
    mots(h, fini) {
      serie(h.mots, (m, apres) => qcm({ texte: 'Dans cette phrase, que veut dire « ' + m[0] + ' » ?', classe: 'q-textes q-mots cote', haut: papier(m[1]), options: melange(m.slice(2).map((t, k) => ({ html: '<span>' + html(t) + '</span>', bon: k === 0 }))),
        bravo: 'Oui ! La phrase t\'a aidé à trouver le sens.', aide: 'Essaie de mettre ces mots à la place dans la phrase. Est-ce que l\'histoire tient encore ?' }, apres), fini);
    },
    pensees(h, fini) {
      serie(h.pensees, (q, apres) => qcm({ texte: 'Qui, dans l\'histoire, pourrait penser cela ?', classe: 'q-persos q-pensees', puce: '« ' + q.t + ' »', options: melange([q.bon].concat(q.autres)).map(x => ({ html: D.perso(x, 'neutre') + '<span class="nom">' + html(P[x].nom) + '</span>', bon: x === q.bon, label: P[x].long, long: P[x].long })),
        bravo: 'Oui ! C\'est bien l\'idée de ' + P[q.bon].long + '.', aideDe: p => 'Mets-toi à la place de ' + p.long + '. A-t-on des raisons de penser cela ?' }, apres), fini);
    },
    resume(h, fini) {
      qcm({ texte: 'Quel résumé raconte vraiment cette histoire ?', classe: 'q-textes q-resume', options: melange(h.resume.map((t, k) => ({ html: '<span>' + html(t) + '</span>', bon: k === 0 }))),
        bravo: 'Oui ! L\'essentiel y est, et rien n\'est faux.', aide: 'Attention, ce résumé raconte une chose qui n\'arrive pas dans l\'histoire.' }, fini);
    },
    titre(h, fini) {
      qcm({ texte: 'Quel est le meilleur titre pour cette histoire ?', classe: 'q-textes q-titre cote', haut: cadre(h.pages[0].s), options: melange([h.titre].concat(h.autres).map((t, k) => ({ html: '<span>' + html(t) + '</span>', bon: k === 0 }))),
        bravo: 'Oui ! Voilà un titre qui raconte bien l\'histoire.', aide: 'Ce titre ne va pas avec cette histoire. Cherche encore.' }, fini);
    }
  };
  const PAS = { 4: ['ecoute', 'images', 'qui', 'emotion', 'intrus'], 7: ['lecture', 'questions', 'vraifaux', 'phrases', 'parties', 'liaison', 'ponct', 'titre'], 9: ['lecture', 'questions', 'preuves', 'mots', 'phrases', 'pensees', 'liaison', 'resume'] };

  function ouvrirLivre(h) {
    livre = h; erreurs = 0; montrer('jeu');
    const pas = PAS[age], connu = age === '4' || etoilesDe(h); let i = 0;
    const aller = () => {
      toutArreter(); sous = '';
      $('#barre-centre').className = 'avec-points'; $('#barre-centre').innerHTML = pastille(connu ? h.titre : 'Histoire ' + (livres().indexOf(h) + 1)) + '<span class="points" role="img" aria-label="Étape ' + (i + 1) + ' sur ' + pas.length + '">' + pas.map((z, k) => '<i class="' + (k === i ? 'ici' : k < i ? 'fait' : '') + '"></i>').join('') + '</span>';
      $('#btn-relire').hidden = age === '4' || i === 0;
      ETAPES[pas[i]](h, e => { erreurs += e || 0; i++; if (i < pas.length) aller(); else finLivre(h); });
    };
    aller();
  }

  /* Relire le texte pendant les questions (7 ans) : chercher la réponse dans le texte, c'est déjà lire. */
  function ouvrirRelire() {
    if (!livre) return; sons.page(); taire();
    const v = $('#relire'), d = $('#relire-dedans');
    d.innerHTML = '<div class="feuille arrive"><button type="button" class="fermer" id="fermer-relire" aria-label="Fermer">' + ICONES.croix + '</button><h2>' + (etoilesDe(livre) ? html(livre.titre) : 'L’histoire') + '</h2>' + livre.pages.map(p => '<div class="bloc"><span class="mini">' + D.scene(p.s) + '</span><div>' + paras(p.t) + '</div></div>').join('') + '</div>';
    v.hidden = false; const f = $('#fermer-relire'); f.onclick = () => { sons.clic(); v.hidden = true; $('#btn-relire').focus(); }; f.focus();
  }

  /* ---------- Fin d'une histoire ---------- */
  function ouvrirFin(dedans, classe) { const f = $('#fin'); $('#fin-dedans').innerHTML = dedans; f.hidden = false; f.className = 'voile ouvert ' + (classe || ''); }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; };
  const lienPaquet = a => a ? '<a class="paquet" href="' + a + '">' + ICONES.paquet + '<span><b>Un paquet de cartes à collectionner !</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '';

  function finLivre(h) {
    toutArreter();
    const e = erreurs <= 1 ? 3 : erreurs <= 4 ? 2 : 1, avant = etoilesDe(h); memo.fait[age][h.id] = Math.max(avant, e);
    if (!avant) { try { if (joueur()) JR.resultat(e >= 2); } catch (z) { /* sans joueur */ } }      // avant noter() : la sauvegarde ferait compter la réussite deux fois
    const nb = nbFaits(), total = livres().length, tout = !avant && nb === total; let paquet = '';
    // Un paquet de cartes à mi-chemin, un autre quand tous les livres sont lus : une seule fois par album.
    if (!avant && (nb === 3 || nb === total)) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(porte(), 'histoires-' + age + '-' + nb) || ''; } catch (z) { paquet = ''; } }
    noter();
    const suivante = livres().find(z => !etoilesDe(z));
    const texte = tout ? 'Tu as terminé les six histoires. Quel talent ! À toi d\'en inventer.' : e === 3 ? 'Bravo ! Tu as très bien compris l\'histoire.' : 'Bravo ! Tu as terminé l\'histoire.';
    ouvrirFin('<div class="fin-carte arrive">' + couverture(h, 'grande') + '<div class="fin-texte"><p class="fin-sur">' + (tout ? 'Toutes les histoires sont lues !' : 'Histoire terminée') + '</p><h2>' + html(h.titre) + '</h2>' + etoiles(e) + '<p class="bravo">' + html(texte) + '</p>' + lienPaquet(paquet) +
      '<div class="actions"><button type="button" class="gros" id="fin-suite">' + (suivante ? 'Histoire suivante' : age === '4' ? 'J’invente une histoire' : 'J’écris mon histoire') + ICONES.droite + '</button><button type="button" class="petit" id="fin-rayon">Les livres</button></div></div></div>');
    $('.etoiles', $('#fin')).setAttribute('aria-hidden', 'false'); $('.etoiles', $('#fin')).setAttribute('role', 'img'); $('.etoiles', $('#fin')).setAttribute('aria-label', e + ' étoile' + (e > 1 ? 's' : '') + ' sur 3');
    sons.fanfare(); for (let k = 0; k < e; k++) plusTard(() => sons.etoile(k), 900 + k * 320);
    plusTard(() => Fete.lancer(tout ? 170 : 100), 600); if (tout) plusTard(() => Fete.lancer(120), 1400);
    plusTard(() => dire(texte + (paquet ? ' Tu gagnes un paquet de cartes !' : '') + (age === '4' ? ' Touche le gros bouton pour continuer.' : '')), 1000);
    $('#fin-suite').onclick = () => { sons.clic(); fermerFin(); if (suivante) ouvrirLivre(suivante); else atelier(); };
    $('#fin-rayon').onclick = () => { sons.clic(); fermerFin(); rayon(); };
    plusTard(() => $('#fin-suite').focus(), 700);
  }

  /* ---------- L'atelier : des cartes pour inventer son histoire ---------- */
  const TAS = { h: H.HEROS, l: H.LIEUX, p: H.PROBLEMES, a: H.AIDES, f: H.FINS };
  const NOMS_TAS = { h: 'Le héros', l: 'Le lieu', p: 'Le problème', a: 'L’ami', f: 'La fin' };
  function imageCarte(k, c) {
    if (k === 'h') return D.perso(c.q, 'joie');
    if (k === 'l') return D.lieu(c.l);
    if (k === 'a') return '<span class="bande n' + c.n + '">' + suite(c.n).map(() => D.perso(c.q, 'joie')).join('') + '</span>';
    return D.objet(c.o);
  }
  function atelier() {
    livre = null; montrer('jeu');
    const etapes = age === '4' ? ['h', 'l', 'p', 'f'] : ['h', 'l', 'p', 'a', 'f'], choix = { age: porte() }; let i = 0, avant = '';
    const CONS = { h: 'Choisis ton héros.', l: 'Où se passe ton histoire ?', p: 'Aïe ! Quel problème arrive ?', a: 'Qui vient aider ton héros ?', f: 'Comment finit ton histoire ?' };
    $('#barre-centre').innerHTML = pastille(age === '4' ? 'J’invente' : 'J’écris');
    function etape() {
      const k = etapes[i], tas = TAS[k];
      peindre('sc-atelier', '<div class="atelier"><div class="choisis" role="group" aria-label="Mes cartes">' + etapes.map((z, j) => {
        const c = choix[z] && TAS[z].find(x => x.id === choix[z]);
        return '<button type="button" class="mini-carte' + (j === i ? ' ici' : '') + (c ? ' prise' : '') + '" data-j="' + j + '"' + (c && j !== i ? '' : ' disabled') + ' aria-label="' + attr(NOMS_TAS[z] + (c ? ' : ' + c.carte + '. Changer' : j === i ? ' : à choisir' : '')) + '">' + (c ? imageCarte(z, c) : '<b>?</b>') + '</button>';
      }).join('') + '</div><div class="cartes" style="--n:' + (tas.length + 1) + '">' + tas.map(c => '<button type="button" class="carte-a t-' + k + '" data-id="' + c.id + '"><span class="carte-image">' + imageCarte(k, c) + '</span><span class="carte-nom">' + html(c.carte) + '</span></button>').join('') +
        '<button type="button" class="carte-a hasard" data-id=""><span class="carte-image">' + ICONES.de + '</span><span class="carte-nom">Au hasard</span></button></div></div>');
      consigne(CONS[k], { dit: avant + CONS[k] }); avant = '';
      $$('.mini-carte', scene).forEach(b => { b.onclick = () => { sons.clic(); i = +b.dataset.j; etape(); }; });
      $$('.carte-a', scene).forEach(b => {
        b.onclick = () => {
          audio(); const c = b.dataset.id ? tas.find(x => x.id === b.dataset.id) : tas[Math.floor(Math.random() * tas.length)];
          choix[k] = c.id; sons.pose(); avant = c.carte + ' ! ';
          $$('.carte-a', scene).forEach(z => { z.disabled = true; z.classList.add(z.dataset.id === c.id ? 'prise' : 'eteinte'); });
          // on revient à la première carte qui manque (si l'enfant a changé une carte déjà choisie, on file à la fin)
          plusTard(() => { i = etapes.findIndex(z => !choix[z]); if (i < 0) resultat(choix); else etape(); }, 520);
        };
      });
    }
    etape();
  }
  function resultat(choix) {
    const hist = H.composer(age, choix);
    sons.magie(); $('#barre-centre').innerHTML = pastille(hist.titre);
    liseuse({ pages: hist.pages, parle: true, texte: 'Voici ton histoire : ' + hist.titre + '.', dit: 'Voici ton histoire.', finTexte: 'Fin' }, () => finAtelier(choix, hist));
  }
  const dejaGardee = c => memo.biblio.some(b => String(b.age) === String(c.age) && ['h', 'l', 'p', 'a', 'f'].every(k => b[k] === c[k]));
  function finAtelier(choix, hist) {
    toutArreter();
    const plein = () => memo.biblio.length >= MAX_BIBLIO;
    ouvrirFin('<div class="fin-carte arrive">' + couverture({ c: '#7b4bb8', pages: hist.pages }, 'grande') + '<div class="fin-texte"><p class="fin-sur">Une histoire inventée par toi</p><h2>' + html(hist.titre) + '</h2><p class="bravo" id="fin-mot" role="status">' + (dejaGardee(choix) ? 'Cette histoire est déjà dans ta bibliothèque.' : plein() ? 'Ta bibliothèque est pleine : efface une histoire pour garder celle-ci.' : 'Veux-tu la garder dans ta bibliothèque ?') + '</p>' +
      '<div class="actions"><button type="button" class="gros" id="fin-garder"' + (dejaGardee(choix) || plein() ? ' hidden' : '') + '>' + ICONES.etoile + 'Garder mon histoire</button><button type="button" class="gros clair" id="fin-encore">Une autre histoire' + ICONES.droite + '</button><button type="button" class="petit" id="fin-rayon">Les livres</button></div></div></div>');
    sons.fanfare(); plusTard(() => Fete.lancer(90), 400);
    if (age === '4') plusTard(() => dire(dejaGardee(choix) || plein() ? 'Bravo pour ton histoire !' : 'Bravo ! Veux-tu garder ton histoire ? Touche l\'étoile.'), 700);
    $('#fin-garder').onclick = () => {
      memo.biblio.push({ age: age, h: choix.h, l: choix.l, p: choix.p, a: choix.a, f: choix.f }); noter(); sons.bon(); Fete.lancer(60);
      $('#fin-garder').hidden = true; $('#fin-mot').textContent = 'C’est fait ! Ton histoire est rangée dans « Mes histoires ».'; if (age === '4') dire('C\'est fait ! Ton histoire est rangée.'); $('#fin-encore').focus();
    };
    $('#fin-encore').onclick = () => { sons.magie(); fermerFin(); atelier(); };
    $('#fin-rayon').onclick = () => { sons.clic(); fermerFin(); rayon(); };
    plusTard(() => { const b = $('#fin-garder'); (b.hidden ? $('#fin-encore') : b).focus(); }, 600);
  }

  /* ---------- Ma bibliothèque : les histoires gardées ---------- */
  function bibliotheque() {
    livre = null; montrer('jeu'); $('#barre-centre').innerHTML = pastille('Mes histoires');
    const liste = mesHistoires();
    if (!liste.length) {
      peindre('sc-biblio vide', '<div class="biblio-vide"><div class="grand-dessin">' + D.objet('plume') + '</div><p>Ta bibliothèque est encore vide.</p><button type="button" class="gros" id="b-inventer">' + (age === '4' ? 'J’invente une histoire' : 'J’écris mon histoire') + ICONES.droite + '</button></div>');
      consigne('Invente une histoire, puis garde-la : elle viendra se ranger ici.');
      $('#b-inventer').onclick = () => { sons.magie(); atelier(); };
      return;
    }
    peindre('sc-biblio', '<div class="biblio" style="--n:' + liste.length + '">' + liste.map((b, k) => { const hist = H.composer(age, b); return '<div class="garde" data-k="' + k + '"><button type="button" class="livre ouvrir">' + couverture({ c: ['#7b4bb8', '#3f8f6a', '#e8504a', '#4fb6e8', '#f2a23a'][k % 5], pages: hist.pages }) + '<span class="livre-titre">' + html(hist.titre) + '</span></button>' +
      '<button type="button" class="effacer" aria-label="' + attr('Effacer l\'histoire ' + hist.titre) + '">' + ICONES.corbeille + '</button></div>'; }).join('') + '</div>');
    consigne(age === '4' ? 'Voici tes histoires. Touche un livre pour l\'écouter.' : 'Voici tes histoires. Touche un livre pour le relire.');
    $$('.garde', scene).forEach(g => {
      const b = liste[+g.dataset.k], hist = H.composer(age, b);
      $('.ouvrir', g).onclick = () => { audio(); sons.page(); $('#barre-centre').innerHTML = pastille(hist.titre); liseuse({ pages: hist.pages, parle: true, texte: hist.titre, dit: hist.titre + '.', finTexte: 'Fin' }, () => bibliotheque()); };
      $('.effacer', g).onclick = () => {
        if (g.classList.contains('sur')) { memo.biblio.splice(memo.biblio.indexOf(b), 1); noter(); sons.retire(); bibliotheque(); return; }
        // deux appuis pour effacer : le premier demande, le second confirme
        $$('.garde.sur', scene).forEach(z => z.classList.remove('sur')); g.classList.add('sur'); sons.clic();
        consigne('Effacer « ' + hist.titre + ' » ? Touche encore la corbeille pour dire oui.');
        plusTard(() => { g.classList.remove('sur'); }, 5000);
      };
    });
  }

  /* ---------- Démarrage ---------- */
  function majSon() { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#btn-son').onclick = () => { memo.muet = !memo.muet; if (memo.muet) taire(); else { audio(); sons.clic(); } majSon(); noter(); };
  $('#btn-rayon').onclick = () => { audio(); sons.clic(); fermerFin(); $('#relire').hidden = true; if (document.body.dataset.ecran === 'rayon') montrer('accueil'); else rayon(); };
  $('#redire').onclick = () => { audio(); const m = memo.muet; memo.muet = false; dire($('#consigne').dataset.dit); memo.muet = m; };
  $('#btn-relire').onclick = ouvrirRelire;
  $('#plusFacile').onclick = () => { audio(); sons.clic(); age = age === '9' ? '7' : '4'; rayon(); };
  $('#plusDifficile').onclick = () => { audio(); sons.clic(); age = age === '4' ? '7' : '9'; rayon(); };
  $$('.age').forEach(b => { b.onclick = () => { age = serieDe(b.dataset.age); audio(); sons.clic(); rayon(); }; });
  $('#reecouter').onclick = () => { audio(); const m = memo.muet; memo.muet = false; dire(CHOISIR); memo.muet = m; };
  document.addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#relire').hidden) $('#fermer-relire').click(); });
  $('#relire').addEventListener('click', e => { if (e.target.id === 'relire') $('#fermer-relire').click(); });
  addEventListener('resize', mesurer); addEventListener('orientationchange', () => setTimeout(mesurer, 200));
  if (window.ResizeObserver) { const o = new ResizeObserver(mesurer); o.observe($('#scene')); o.observe($('#livres')); }
  addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', () => {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { taire(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  decorer(); majSon(); accueil();
})();
