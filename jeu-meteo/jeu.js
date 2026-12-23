/* La station météo : observer le ciel, mesurer, comprendre l'eau et annoncer le temps, pour les enfants de 4 et 7 ans.
 * Rien n'est envoyé nulle part : la progression et le carnet restent dans localStorage. */
(function () {
  'use strict';
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const M = window.Meteo, D = window.Dessins;
  const calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  const melange = t => { t = t.slice(); for (let i = t.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [t[i], t[j]] = [t[j], t[i]]; } return t; };
  const borne = (v, a, b) => Math.max(a, Math.min(b, v));
  const el = (nom, classe, html) => { const e = document.createElement(nom); if (classe) e.className = classe; if (html != null) e.innerHTML = html; return e; };
  // La typographie française : pas de retour à la ligne avant « ! ? : ; », ni entre un nombre et son unité.
  const typo = s => String(s).replace(/ ([!?;:»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (°C|mm|km|m|degrés?|secondes?|litres?)(?![a-zé])/g, '$1\u00a0$2');
  // Ce que la voix doit prononcer.
  const pourVoix = s => String(s).replace(/−/g, 'moins ').replace(/°C/g, 'degrés').replace(/(\d)[ \u00a0]?mm(?![a-z])/g, '$1 millimètres').replace(/(\d)[ \u00a0]?km(?![a-z])/g, '$1 kilomètres').replace(/1,50[ \u00a0]m(?![a-z])/, '1 mètre 50').replace(/[«»…]/g, ' ');
  const FLECHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  const COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.5 4.5L19 7" fill="none" stroke="currentColor" stroke-width="3.6" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  const PAQUET = '<svg viewBox="0 0 80 100" aria-hidden="true"><rect x="12" y="10" width="56" height="80" rx="8" fill="#e8743b" transform="rotate(-8 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#3f78c4" transform="rotate(6 40 50)"/><rect x="12" y="10" width="56" height="80" rx="8" fill="#fbf3e0" stroke="#1f3558" stroke-width="3"/><path d="M40 28l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2Z" fill="#f2c14e" stroke="#1f3558" stroke-width="2.4" stroke-linejoin="round"/><path d="M24 78h32" stroke="#1f3558" stroke-width="3" stroke-linecap="round"/></svg>';

  /* ---------- Mémoire ---------- */
  const CLE = 'jeu-meteo-v1';
  let memo = { muet: false, age: '', fait: { 4: {}, 7: {} }, chapitres: { 4: {}, 7: {} } };
  try { const lu = JSON.parse(localStorage.getItem(CLE) || '{}'); memo = Object.assign(memo, lu); memo.fait = Object.assign({ 4: {}, 7: {} }, lu.fait); memo.chapitres = Object.assign({ 4: {}, 7: {} }, lu.chapitres); } catch (e) { /* mode privé : on joue sans mémoire */ }
  const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } };
  let age = '';
  const missions = () => M.MISSIONS[age] || [];
  const estFait = q => !!memo.fait[age][q.id];

  /* ---------- La fête : une pluie de gouttes, de flocons et de petits soleils ---------- */
  const Fete = (() => {
    const c = $('#fete'), x = c.getContext('2d'); let bouts = [], marche = 0, L = 0, H = 0;
    const TEINTES = ['#ffd447', '#4f9be8', '#fff', '#ff8a5c', '#8fd07a', '#bfe4f7', '#e8483a'];
    function image() {
      marche = 0; x.clearRect(0, 0, L, H); if (!bouts.length) return;
      bouts = bouts.filter(b => b.vie > 0 && b.y < H + 40);
      for (const b of bouts) {
        b.vy += .16; b.vx *= .99; b.x += b.vx; b.y += b.vy; b.a += b.va; b.vie--;
        x.save(); x.translate(b.x, b.y); x.rotate(b.a); x.globalAlpha = Math.min(1, b.vie / 30); x.fillStyle = b.c; x.beginPath();
        if (b.f === 0) { x.moveTo(0, -b.r); x.bezierCurveTo(b.r, 0, b.r * .8, b.r, 0, b.r); x.bezierCurveTo(-b.r * .8, b.r, -b.r, 0, 0, -b.r); }
        else if (b.f === 1) { for (let i = 0; i < 8; i++) { const a = i * Math.PI / 4, r = i % 2 ? b.r * .5 : b.r; x.lineTo(Math.cos(a) * r, Math.sin(a) * r); } }
        else x.arc(0, 0, b.r * .55, 0, 6.28);
        x.fill(); x.restore();
      }
      marche = requestAnimationFrame(image);
    }
    return { vider() { bouts = []; }, lancer(n) {
      if (calme.matches) return;
      const d = Math.min(window.devicePixelRatio || 1, 2); L = innerWidth; H = innerHeight; c.width = L * d; c.height = H * d; x.setTransform(d, 0, 0, d, 0, 0);
      for (let i = 0; i < (n || 90); i++) { const a = -Math.PI / 2 + (Math.random() - .5) * 2.2, v = 6 + Math.random() * 11; bouts.push({ x: L / 2 + (Math.random() - .5) * L * .3, y: H * .55, vx: Math.cos(a) * v * 1.4, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - .5) * .3, r: 6 + Math.random() * 8, c: TEINTES[i % TEINTES.length], f: i % 3, vie: 150 + Math.random() * 60 }); }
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
  function souffle(quand, duree, freq, vol, genre) {
    const a = audio(); if (!a) return; const t = a.currentTime + (quand || 0), n = Math.floor(a.sampleRate * duree), buf = a.createBuffer(1, n, a.sampleRate), d = buf.getChannelData(0);
    for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / n);
    const s = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(); s.buffer = buf; fl.type = genre || 'bandpass'; fl.frequency.value = freq; fl.Q.value = .8; g.gain.value = vol || .2;
    s.connect(fl).connect(g).connect(a.destination); s.start(t);
  }
  const sons = {
    clic() { note(520, 0, .09, 'triangle', .12, 700); },
    tic() { note(880, 0, .06, 'square', .05, 660); },
    cran() { note(700, 0, .03, 'triangle', .05); },
    oups() { note(392, 0, .16, 'sine', .12); note(330, .15, .26, 'sine', .12); },
    bon() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * .08, .3, 'triangle', .14)); },
    pose() { note(440, 0, .1, 'triangle', .13, 660); },
    plic() { note(1400, 0, .08, 'sine', .1, 500); note(1700, .12, .08, 'sine', .08, 600); },
    couleur(i) { note([523, 587, 659, 784, 880, 1047][i] || 523, 0, .32, 'triangle', .15); },
    vent() { souffle(0, 1.3, 700, .3); },
    pluie() { souffle(0, 2.2, 3600, .16, 'highpass'); },
    vapeur() { souffle(0, .5, 2400, .12); note(300, 0, .4, 'sine', .06, 620); },
    tonnerre() { souffle(0, 2.4, 110, .9, 'lowpass'); souffle(.25, 1.8, 70, .8, 'lowpass'); note(58, 0, 1.6, 'sine', .3, 38); },
    fanfare() { [[523, 0], [659, .13], [784, .26], [1047, .42], [784, .58], [1047, .7], [1319, .86]].forEach(n => { note(n[0], n[1], .36, 'triangle', .13); note(n[0] / 2, n[1], .36, 'sine', .07); }); }
  };
  let voix = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voix = v.find(z => /^fr[-_]FR/i.test(z.lang)) || v.find(z => /^fr/i.test(z.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); speechSynthesis.addEventListener && speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(texte) {
    if (memo.muet || !('speechSynthesis' in window) || !texte) return;
    try { speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(pourVoix(texte)); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === '4' ? .88 : .95; u.pitch = 1.1; speechSynthesis.speak(u); } catch (e) { /* rien */ }
  }

  /* ---------- Écrans ---------- */
  let minuteries = [];
  const plusTard = (f, ms) => { const m = setTimeout(f, ms); minuteries.push(m); return m; };
  const toutArreter = () => { minuteries.forEach(clearTimeout); minuteries = []; taire(); };
  const zone = $('#zone-scene'), scene = $('#scene'), panneau = $('#panneau'), suite = $('#suite');

  function montrer(ecran) {
    toutArreter();
    document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(e => { $('#' + e).hidden = e !== ecran; });
    $('#btn-carte').hidden = ecran === 'accueil'; $('#btn-carnet').hidden = ecran === 'accueil';
    $('#btn-carte span').textContent = ecran === 'carte' ? 'Âge' : 'Station';
    $('#btn-carte').setAttribute('aria-label', ecran === 'carte' ? 'Changer d’âge' : 'Retour à la station');
    if (ecran !== 'jeu') $('#barre-centre').innerHTML = ecran === 'carte' ? '<span class="pastille">' + age + ' ans</span>' : '';
    majCarnet();
  }
  const majCarnet = () => { if (age) $('#compte-carnet').textContent = missions().filter(estFait).length + '/' + missions().length; };

  /* Accueil : la fenêtre de la station change de temps, et Lou change d'habits */
  const VEDETTES = [['soleil', ['chapeau', 'lunettes', 'sandales']], ['pluie', ['imper', 'bottes', 'parapluie']], ['arcenciel', ['imper', 'bottes']], ['neige', ['bonnet', 'echarpe', 'manteau', 'moufles', 'bottes']], ['vent', ['echarpe']]];
  function accueil() {
    let i = Math.floor(Math.random() * VEDETTES.length); const v = $('#vedette');
    const tourner = () => { const t = VEDETTES[i++ % VEDETTES.length]; v.innerHTML = '<div class="vedette-ecran entre">' + D.scene({ t: 'paysage', temps: t[0], lou: t[1], vent: t[0] === 'vent' ? 1 : 0, manche: t[0] === 'vent' }, true) + '</div>'; };
    tourner(); setInterval(() => { if (document.body.dataset.ecran === 'accueil' && !document.hidden) tourner(); }, 3600);
  }

  function carte() {
    montrer('carte');
    const prochaine = missions().find(q => !estFait(q));
    $('#chapitres').innerHTML = M.CHAPITRES[age].map(c => {
      const ms = missions().filter(q => q.chap === c.id), finie = ms.every(estFait);
      return '<section class="chapitre' + (finie ? ' fini' : '') + '"><header>' + D.picto(c.picto) + '<h3>' + typo(c.nom) + '</h3>' + (finie ? '<span class="ruban">' + COCHE + '</span>' : '') + '</header><div class="liste">' +
        ms.map(q => '<button class="mission' + (estFait(q) ? ' faite' : '') + (q === prochaine ? ' prochaine' : '') + '" data-id="' + q.id + '" aria-label="' + q.titre + (estFait(q) ? ' (mission réussie)' : '') + '">' +
          '<span class="medaillon">' + D.picto(q.picto) + '<i class="ok">' + COCHE + '</i></span><span class="nom">' + typo(q.titre) + '</span></button>').join('') + '</div></section>';
    }).join('');
    $$('#chapitres .mission').forEach(b => { b.onclick = () => { audio(); sons.clic(); lancer(missions().find(q => q.id === b.dataset.id)); }; });
    $('.titre-carte').textContent = prochaine ? 'Choisis une mission' : 'Toutes les missions sont réussies !';
  }

  /* ---------- Outils de jeu ---------- */
  let mission = null, iManche = 0, fini = false, erreurs = 0;
  function consigne(texte, image, bravo) {
    $('#consigne-txt').textContent = typo(texte); $('#consigne-img').innerHTML = image || ''; $('#consigne-img').hidden = !image;
    const c = $('#consigne'); c.classList.toggle('bravo', !!bravo); c.classList.remove('saute'); void c.offsetWidth; c.classList.add('saute');
    c.dataset.texte = texte; dire(texte); ajuster(); requestAnimationFrame(ajuster); // le panneau peut encore changer de taille dans la même foulée
  }
  // une petite bulle d'aide, posée sur la scène
  function info(texte) {
    const b = $('#aide'), ref = zone.hidden ? panneau : zone; b.textContent = typo(texte); b.hidden = false; b.style.top = ref.offsetTop + 8 + 'px'; b.style.left = ref.offsetLeft + ref.offsetWidth / 2 + 'px'; b.classList.remove('visible'); void b.offsetWidth; b.classList.add('visible'); dire(texte);
    clearTimeout(info.m); info.m = setTimeout(() => { b.hidden = true; }, 4200);
  }
  function rate(elm, texte) {
    erreurs++; sons.oups();
    if (elm) { elm.classList.remove('non'); void elm.offsetWidth; elm.classList.add('non'); }
    if (texte) info(texte);
  }
  function reussi(texte) {
    if (fini) return; fini = true; $('#aide').hidden = true; sons.bon();
    consigne(texte, '', true); suite.hidden = false;
    const dernier = iManche === mission.manches.length - 1;
    suite.setAttribute('aria-label', dernier ? 'Terminer la mission' : 'Continuer');
    $$('#points i')[iManche] && $$('#points i')[iManche].classList.add('fait');
    plusTard(() => { try { suite.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 500);
  }
  // La scène garde ses proportions (8 sur 5) et prend toute la place libre ; --s est la taille d'une unité du dessin.
  function ajuster() {
    if (zone.hidden) return;
    const l = zone.clientWidth, h = zone.clientHeight, w = Math.max(100, Math.min(l, h * 1.6));
    scene.style.width = w + 'px'; scene.style.height = w / 1.6 + 'px'; scene.style.setProperty('--s', w / 800 + 'px');
  }
  function dessiner(spec) {
    zone.hidden = false; $('#jeu').classList.remove('sans-scene');
    scene.innerHTML = D.scene(spec); const sv = $('svg', scene); sv.classList.add('s-' + spec.t);
    if (spec.t === 'cycle') { if (spec.sim) sv.dataset.nuage = '0'; else Object.assign(sv.dataset, { nuage: '5', pluie: '1', riviere: '1', vapeur: spec.fleches ? '0' : '1' }); }
    ajuster(); return sv;
  }
  const poser = (e, c) => { e.style.left = (c.x - c.l / 2) / 8 + '%'; e.style.top = (c.y - c.h / 2) / 5 + '%'; e.style.width = c.l / 8 + '%'; e.style.height = c.h / 5 + '%'; };
  // Faire glisser un élément vers une cible (au doigt ou à la souris). Un simple appui, ou la touche Entrée, appelle surAppui.
  function glissable(elm, opt) {
    let depart = null, bouge = false, survol = null;
    const sous = (x, y) => document.elementsFromPoint(x, y).find(e => e !== elm && e.matches && e.matches(opt.cibles));
    elm.addEventListener('pointerdown', e => {
      if (elm.disabled || fini || (e.button && e.button !== 0)) return;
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
      elm.dataset.pointe = '1'; setTimeout(() => { delete elm.dataset.pointe; }, 500); // le clic qui suit éventuellement ne compte pas une seconde fois
      if (!bouge) { if (e.type === 'pointerup') opt.surAppui(); return; }
      const c = e.type === 'pointerup' ? sous(e.clientX, e.clientY) : null;
      elm.classList.remove('porte'); elm.style.transform = '';
      if (c) opt.surDepot(c);
    };
    elm.addEventListener('pointerup', fin); elm.addEventListener('pointercancel', fin);
    elm.addEventListener('click', () => { if (!elm.dataset.pointe) opt.surAppui(); });
  }

  function lancer(q) { mission = q; iManche = 0; montrer('jeu'); jouer(); }
  function jouer() {
    toutArreter(); const m = mission.manches[iManche]; fini = false; erreurs = 0;
    scene.innerHTML = ''; scene.className = 'scene'; panneau.innerHTML = ''; panneau.className = ''; suite.hidden = true; $('#aide').hidden = true;
    $('#barre-centre').innerHTML = '<span class="pastille">' + D.picto(mission.picto) + '<b>' + typo(mission.titre) + '</b></span><span class="points" id="points" role="img" aria-label="Étape ' + (iManche + 1) + ' sur ' + mission.manches.length + '">' +
      mission.manches.map((z, i) => '<i class="' + (i === iManche ? 'ici' : i < iManche ? 'fait' : '') + '"></i>').join('') + '</span>';
    TYPES[m.type](m); ajuster();
  }
  function suivant() {
    if (!fini) return; sons.clic();
    if (++iManche < mission.manches.length) jouer(); else terminer(mission);
  }

  /* ---------- Choisir la bonne réponse : un dessin, une fenêtre ou une phrase ---------- */
  function jeuQcm(m) {
    const genre = m.mode || 'texte';
    if (m.scene) dessiner(m.scene); else { zone.hidden = true; $('#jeu').classList.add('sans-scene'); }
    consigne(m.dis);
    panneau.className = 'p-' + genre + ' n' + m.choix.length; panneau.setAttribute('role', 'group'); panneau.setAttribute('aria-label', 'Les réponses');
    const liste = (m.melange === false ? m.choix : melange(m.choix)).map(c => typeof c === 'string' ? { id: c, p: genre === 'picto' ? c : null, txt: c, nom: genre === 'picto' ? M.NOMS[c] : c } : c);
    liste.forEach(c => {
      const b = el('button', 'choix', c.scene ? D.scene(c.scene, true) : c.p ? D.picto(c.p) : '<span>' + typo(c.txt) + '</span>');
      b.type = 'button'; b.dataset.id = c.id; b.setAttribute('aria-label', pourVoix(c.nom));
      b.onclick = () => {
        if (fini || b.classList.contains('faux')) return; audio();
        if (c.id === m.bon) { b.classList.add('juste'); $$('.choix', panneau).forEach(z => { if (z !== b) z.classList.add('eteint'); }); reussi(m.bravo); return; }
        b.classList.add('faux'); b.setAttribute('aria-disabled', 'true');
        rate(b, genre === 'texte' ? 'Pas tout à fait. Regarde bien, et essaie encore !' : 'Ça, c’est ' + c.nom + '. Cherche encore !');
        if (erreurs >= 2) { const bon = $$('.choix', panneau).find(z => z.dataset.id === m.bon); if (bon) bon.classList.add('indice'); }
      };
      panneau.appendChild(b);
    });
  }

  /* ---------- Habiller Lou ---------- */
  function jeuHabille(m) {
    const porte = []; let sv;
    const peindre = () => { sv = dessiner({ t: 'paysage', temps: m.temps, lou: porte, bonhomme: false }); const z = el('div', 'lou-cible'); poser(z, { x: 450, y: 332, l: 250, h: 320 }); scene.appendChild(z); };
    peindre(); consigne(m.dis, D.picto(m.temps));
    panneau.className = 'p-habits'; panneau.setAttribute('role', 'group'); panneau.setAttribute('aria-label', 'Les habits');
    const mettre = (b, h) => {
      if (fini || b.disabled) return; audio();
      if (m.bons.indexOf(h) < 0) { const pour = M.HABITS[h].pour[0]; rate(b, M.REFUS[m.temps][pour]); return; }
      porte.push(h); b.disabled = true; b.classList.add('mis'); sons.pose(); peindre();
      const l = $('.lou', sv); if (l) l.classList.add('hop');
      if (porte.length === m.bons.length) reussi(m.bravo); else if (age === '4') dire(M.HABITS[h].nom + ' !');
    };
    melange(m.bons.concat(m.autres)).forEach(h => {
      const b = el('button', 'habit', D.habit(h) + '<i class="ok">' + COCHE + '</i>'); b.type = 'button'; b.setAttribute('aria-label', M.HABITS[h].nom);
      glissable(b, { cibles: '.lou-cible', surDepot: () => mettre(b, h), surAppui: () => mettre(b, h) });
      panneau.appendChild(b);
    });
  }

  /* ---------- Régler le thermomètre ---------- */
  function jeuRegle(m) {
    const large = m.max - m.min > 60, petit = age === '4';
    const cfg = petit ? { x: 120, haut: 70, bas: 400, min: m.min, max: m.max, enfant: true } : { x: 110, haut: 70, bas: 400, min: m.min, max: m.max, trait: large ? 5 : 1, chiffre: large ? 20 : 5, demi: large ? 10 : 0 };
    let v = m.val, attente = 0;
    const sv = dessiner({ t: 'regle', cfg: cfg, vue: m.vue, val: v }), liq = $('.th-liq', sv), bulbe = $('.th-bulbe', sv), nom = $('.b-nom', sv);
    consigne(m.dis, D.picto(m.exact != null ? 'thermometre' : m.maxi != null && m.mini == null ? 'froid' : 'chaud'));
    const prise = el('div', 'th-prise'); poser(prise, { x: cfg.x + 30, y: 250, l: 230, h: 480 });
    prise.tabIndex = 0; prise.setAttribute('role', 'slider'); prise.setAttribute('aria-label', 'Le thermomètre'); prise.setAttribute('aria-orientation', 'vertical');
    prise.setAttribute('aria-valuemin', m.min); prise.setAttribute('aria-valuemax', m.max); scene.appendChild(prise);
    const bon = z => m.exact != null ? z === m.exact : (m.maxi == null || z <= m.maxi) && (m.mini == null || z >= m.mini);
    const sortie = !petit && m.exact == null ? el('output', 'valeur') : null;
    const peindre = () => {
      const y = D.thermoY(cfg, v), c = D.couleurDe(m.vue === 'bocal' ? (v <= 0 ? -1 : v < 100 ? 20 : 30) : v);
      liq.setAttribute('y', y); liq.setAttribute('height', cfg.bas + 20 - y); liq.setAttribute('fill', c); bulbe.setAttribute('fill', c);
      sv.dataset.etat = m.vue === 'bocal' ? D.etatEau(v) : D.etatMare(v);
      if (m.vue === 'bocal') { sv.style.setProperty('--feu', borne((v - 10) / 90, 0, 1.15)); if (nom) nom.textContent = D.NOM_ETAT[sv.dataset.etat]; }
      prise.setAttribute('aria-valuenow', v); prise.setAttribute('aria-valuetext', pourVoix((v < 0 ? '−' + -v : v) + ' °C'));
      if (sortie) sortie.textContent = typo((v < 0 ? '−' + -v : v) + ' °C');
    };
    const changer = z => {
      if (fini) return; z = borne(Math.round(z / m.pas) * m.pas, m.min, m.max); if (z === v) return;
      v = z; sons.cran(); peindre();
      if (m.exact == null) { clearTimeout(attente); attente = plusTard(() => { if (bon(v)) reussi(m.bravo); }, 700); }
    };
    let tient = false;
    const deY = e => { const r = scene.getBoundingClientRect(); changer(D.thermoV(cfg, (e.clientY - r.top) / r.height * 500)); };
    prise.addEventListener('pointerdown', e => { if (fini) return; tient = true; try { prise.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } audio(); deY(e); });
    prise.addEventListener('pointermove', e => { if (tient) deY(e); });
    const lache = () => { tient = false; }; prise.addEventListener('pointerup', lache); prise.addEventListener('pointercancel', lache);
    prise.addEventListener('keydown', e => { const d = { ArrowUp: 1, ArrowRight: 1, ArrowDown: -1, ArrowLeft: -1, PageUp: 5, PageDown: -5 }[e.key]; if (d) { e.preventDefault(); changer(v + d * m.pas); } });
    panneau.className = 'p-regle';
    const moins = el('button', 'rond-plus', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h14" stroke="currentColor" stroke-width="4" stroke-linecap="round"/></svg>' + (petit ? D.picto('froid') : '')), plus = el('button', 'rond-plus', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h14M12 5v14" stroke="currentColor" stroke-width="4" stroke-linecap="round"/></svg>' + (petit ? D.picto('chaud') : ''));
    moins.type = plus.type = 'button'; moins.setAttribute('aria-label', 'Plus froid'); plus.setAttribute('aria-label', 'Plus chaud');
    const pasBouton = petit ? 5 : m.pas;
    moins.onclick = () => { audio(); changer(v - pasBouton); }; plus.onclick = () => { audio(); changer(v + pasBouton); };
    panneau.appendChild(moins); if (sortie) panneau.appendChild(sortie); panneau.appendChild(plus);
    if (m.exact != null) {
      const ok = el('button', 'gros valider', COCHE + '<span>Valider</span>'); ok.type = 'button';
      ok.onclick = () => { if (fini) return; audio(); if (bon(v)) reussi(m.bravo); else rate(ok, v > m.exact ? 'Trop haut ! Descends encore un peu.' : 'Trop bas ! Monte encore un peu.'); };
      panneau.appendChild(ok);
    }
    peindre();
  }

  /* ---------- Poser des étiquettes ou des dessins au bon endroit ---------- */
  function jeuPose(m) {
    dessiner(m.scene); consigne(m.dis);
    let choisi = null; const places = {}, ratesDe = {};
    const contenu = j => j.txt ? '<span>' + typo(j.txt) + '</span>' : j.h ? D.habit(j.h) : D.picto(j.p);
    const lacher = () => { if (choisi) choisi.classList.remove('choisi'); choisi = null; scene.classList.remove('attend'); };
    const cases = m.cases.map(c => {
      const b = el('button', 'case' + (m.bacs ? ' bac' : '') + (m.jetons[0].txt ? ' mot' : '')); b.type = 'button'; poser(b, c); b.dataset.id = c.id;
      b.setAttribute('aria-label', (m.bacs ? 'Ranger pour ' : 'Poser ici : ') + c.nom);
      b.onclick = () => { audio(); if (choisi) essayer(choisi, b); else info(m.bacs ? 'Touche d’abord une chose à ranger.' : m.jetons[0].txt ? 'Touche d’abord un mot.' : 'Touche d’abord un dessin.'); };
      scene.appendChild(b); return b;
    });
    panneau.className = 'p-jetons' + (m.jetons[0].txt ? ' mots' : '') + ' n' + m.jetons.length; panneau.setAttribute('role', 'group'); panneau.setAttribute('aria-label', m.jetons[0].txt ? 'Les mots à placer' : 'Les dessins à placer');
    const reste = () => m.jetons.filter(j => j.va && !j.fait).length;
    const annonce = () => 'Bonjour ! Voici la météo de l’île aux Nuages. ' + m.cases.map(c => M.REGIONS[c.id] + ', ' + M.BULLETIN[$('.case[data-id="' + c.id + '"]', scene).dataset.j] + '.').join(' ') + ' Bonne journée !';
    const antenne = () => { const p = el('div', 'presentatrice', '<svg viewBox="-20 -12 240 312" aria-hidden="true">' + D.lou([]) + '</svg>' + D.picto('micro')); scene.appendChild(p); reussi(annonce()); };
    function essayer(b, c) {
      const j = b.jeton, id = c.dataset.id; lacher(); if (fini) return;
      if (m.libre) { c.innerHTML = contenu(j); c.dataset.j = j.id; c.classList.add('pleine'); sons.pose(); if (cases.every(z => z.dataset.j)) { const a = $('.valider', panneau); a.disabled = false; a.classList.add('pret'); } return; }
      if (j.va === id && (m.bacs || !places[id])) {
        places[id] = 1; j.fait = true; b.disabled = true; b.classList.add('pose'); sons.pose();
        if (m.bacs) c.appendChild(el('span', 'range', contenu(j))); else { c.innerHTML = contenu(j); c.dataset.j = j.id; c.classList.add('pleine'); c.classList.remove('indice'); }
        if (!reste()) { if (m.bulletin) antenne(); else reussi(m.bravo); } else if (age === '4') dire(j.nom + ' !');
        return;
      }
      ratesDe[j.id] = (ratesDe[j.id] || 0) + 1;
      rate(b, !j.va ? 'Ce temps-là n’est pas dans le bulletin. Relis bien !' : m.bacs ? 'Pas de ce côté. Essaie l’autre !' : 'Pas tout à fait. Essaie une autre place !');
      if (j.va && ratesDe[j.id] >= 2) { const but = cases.find(z => z.dataset.id === j.va); if (but) but.classList.add('indice'); }
    }
    (m.melange === false || m.libre ? m.jetons : melange(m.jetons)).forEach(j => {
      j.fait = false;
      const b = el('button', 'jeton', contenu(j)); b.type = 'button'; b.jeton = j; b.setAttribute('aria-label', j.nom || j.txt);
      const choisir = () => {
        if (fini || b.disabled) return; audio(); sons.clic();
        if (choisi === b) { lacher(); return; }
        lacher(); choisi = b; b.classList.add('choisi'); scene.classList.add('attend'); if (age === '4') dire(j.nom);
      };
      glissable(b, { cibles: '.case', surDepot: c => essayer(b, c), surAppui: choisir });
      panneau.appendChild(b);
    });
    if (m.libre) { const a = el('button', 'gros valider', D.picto('micro') + '<span>À l’antenne !</span>'); a.type = 'button'; a.disabled = true; a.onclick = () => { if (!fini) { audio(); antenne(); } }; panneau.appendChild(a); }
  }

  /* ---------- Fabriquer la pluie : le cycle de l'eau qui tourne ---------- */
  function jeuSim(m) {
    const sv = dessiner({ t: 'cycle', sim: true, mots: m.mots }); let etape = 0, chauffe = 0, occupe = false;
    const soleil = $('.c-soleil', sv), nuage = $('.c-nuage', sv), mot = k => { const e = $('.c-mot[data-m="' + k + '"]', sv); if (e) e.classList.add('vu'); };
    panneau.className = 'p-action';
    const b = el('button', 'gros action'); b.type = 'button'; panneau.appendChild(b);
    const viser = (cible, picto, texte) => { soleil.classList.toggle('cible', cible === soleil); nuage.classList.toggle('cible', cible === nuage); b.innerHTML = D.picto(picto) + '<span>' + typo(texte) + '</span>'; b.disabled = !cible; };
    function agir() {
      if (fini || occupe) return; audio();
      if (etape === 0) {
        chauffe++; sons.vapeur(); sv.dataset.vapeur = '1'; sv.dataset.nuage = String(chauffe); mot('evaporation');
        soleil.classList.remove('chauffe'); void soleil.getBoundingClientRect(); soleil.classList.add('chauffe');
        if (chauffe < 3) return;
        etape = 1; occupe = true; viser(null, 'nuages', 'Le nuage se forme…');
        plusTard(() => { occupe = false; mot('condensation'); consigne(m.etapes[1], D.picto('vent')); viser(nuage, 'vent', 'Pousser le nuage'); }, 1500);
      } else if (etape === 1) {
        etape = 2; occupe = true; sons.vent(); sv.dataset.nuage = '4'; sv.dataset.vapeur = '0'; viser(null, 'vent', 'Le vent souffle…');
        plusTard(() => { occupe = false; consigne(m.etapes[2], D.picto('pluie')); viser(nuage, 'pluie', 'Faire pleuvoir'); }, 1900);
      } else if (etape === 2) {
        etape = 3; occupe = true; sons.pluie(); sv.dataset.nuage = '5'; sv.dataset.pluie = '1'; mot('precipitations'); viser(null, 'pluie', 'Il pleut !');
        plusTard(() => { sv.dataset.riviere = '1'; mot('ruissellement'); sons.plic(); }, 1100);
        plusTard(() => reussi(m.bravo), 3000);
      }
    }
    b.onclick = agir;
    sv.addEventListener('click', e => { if (e.target.closest && e.target.closest('.cible')) agir(); });
    consigne(m.etapes[0], D.picto('soleil')); viser(soleil, 'soleil', 'Chauffer la mer');
  }

  /* ---------- L'arc-en-ciel : faire sortir le soleil, puis colorier ---------- */
  function jeuArc(m) {
    const sv = dessiner({ t: 'arc' }), bandes = $$('.bande', sv); let i = 0;
    consigne(m.dis, D.picto('soleil'));
    panneau.className = 'p-action';
    const b = el('button', 'gros action', D.picto('soleil') + '<span>Faire sortir le soleil</span>'); b.type = 'button'; panneau.appendChild(b);
    const cible = $('.a-nuage', sv); cible.classList.add('cible');
    const sortir = () => {
      if (sv.dataset.soleil) return; audio(); sv.dataset.soleil = '1'; cible.classList.remove('cible'); sons.bon();
      plusTard(colorier, 1300);
    };
    b.onclick = sortir; sv.addEventListener('click', e => { if (e.target.closest && e.target.closest('.a-nuage, .a-soleil')) sortir(); });
    function colorier() {
      consigne(m.dis2, D.picto('arcenciel'));
      panneau.innerHTML = ''; panneau.className = 'p-pots'; panneau.setAttribute('role', 'group'); panneau.setAttribute('aria-label', 'Les couleurs');
      const viser = () => { bandes.forEach((z, k) => z.classList.toggle('clignote', k === i)); };
      bandes.forEach((z, k) => z.style.setProperty('--c', M.COULEURS[k].c));
      melange(M.COULEURS).forEach(c => {
        const p = el('button', 'pot'); p.type = 'button'; p.style.setProperty('--c', c.c); p.setAttribute('aria-label', c.id);
        p.onclick = () => {
          if (fini || p.disabled) return; audio();
          if (c !== M.COULEURS[i]) { rate(p); return; }
          bandes[i].style.stroke = c.c; bandes[i].classList.add('peinte'); p.disabled = true; p.classList.add('vide'); sons.couleur(i); i++;
          if (i === 6) { viser(); reussi(m.bravo); } else { viser(); if (age === '4') dire(c.id + ' !'); }
        };
        panneau.appendChild(p);
      });
      viser();
    }
  }

  /* ---------- L'orage : compter les secondes entre l'éclair et le tonnerre ---------- */
  function jeuOrage(m) {
    const sv = dessiner({ t: 'orage' }); consigne(m.dis, D.picto('orage'));
    const chrono = el('div', 'chrono'); chrono.setAttribute('aria-hidden', 'true'); scene.appendChild(chrono);
    let rejoue = false;
    function bouton() {
      panneau.innerHTML = ''; panneau.className = 'p-action';
      const b = el('button', 'gros action', D.picto('orage') + '<span>' + (rejoue ? 'Relancer l’éclair' : 'Lancer l’éclair') + '</span>'); b.type = 'button'; b.onclick = () => { audio(); b.disabled = true; eclair(); }; panneau.appendChild(b); return b;
    }
    function eclair() {
      chrono.innerHTML = ''; sv.classList.remove('boum', 'zap'); void sv.getBoundingClientRect(); sv.classList.add('zap');
      for (let k = 1; k <= m.n; k++) plusTard(() => { chrono.appendChild(el('i')); sons.tic(); }, k * 1000);
      plusTard(() => { sv.classList.add('boum'); sons.tonnerre(); }, m.n * 1000 + 120);
      plusTard(questions, m.n * 1000 + 1700);
    }
    function questions() {
      sv.classList.remove('zap'); consigne(m.dis2, D.picto('orage'));
      panneau.innerHTML = ''; panneau.className = 'p-texte nombres n' + (m.choix.length + 1); panneau.setAttribute('role', 'group'); panneau.setAttribute('aria-label', 'Les réponses');
      m.choix.forEach(c => {
        const b = el('button', 'choix', '<span>' + c + '</span>'); b.type = 'button'; b.dataset.id = c; b.setAttribute('aria-label', c + ' secondes');
        b.onclick = () => {
          if (fini || b.classList.contains('faux')) return; audio();
          if (c === m.bon) { b.classList.add('juste'); reussi(m.bravo); } else { b.classList.add('faux'); rate(b, 'Recompte les points, ou relance l’éclair !'); }
        };
        panneau.appendChild(b);
      });
      const r = el('button', 'choix revoir', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12a7 7 0 1 0 2.5-5.4M5 4v4h4" fill="none" stroke="currentColor" stroke-width="2.8" stroke-linecap="round" stroke-linejoin="round"/></svg>'); r.type = 'button'; r.setAttribute('aria-label', 'Relancer l’éclair');
      r.onclick = () => { if (fini) return; audio(); rejoue = true; bouton().disabled = true; eclair(); }; panneau.appendChild(r);
    }
    bouton();
  }

  const TYPES = { qcm: jeuQcm, habille: jeuHabille, regle: jeuRegle, pose: jeuPose, sim: jeuSim, arc: jeuArc, orage: jeuOrage };

  /* ---------- Fin de mission : un autocollant pour le carnet ---------- */
  function terminer(q) {
    toutArreter();
    const deja = estFait(q); memo.fait[age][q.id] = 1;
    const chap = M.CHAPITRES[age].find(c => c.id === q.chap), ms = missions().filter(z => z.chap === q.chap), chapFini = ms.every(estFait) && !memo.chapitres[age][q.chap];
    let paquet = '';
    if (chapFini) {
      memo.chapitres[age][q.chap] = 1;
      // Un paquet de Cartes des sciences par chapitre terminé, une seule fois par album.
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(age, 'meteo-' + q.chap) || ''; } catch (e) { paquet = ''; }
    }
    noter(); majCarnet();
    const suivante = missions().find(z => !estFait(z)), tout = !suivante && chapFini;
    const f = $('#fin'), d = $('#fin-dedans');
    d.innerHTML = '<div class="diplome arrive' + (deja ? '' : ' nouveau') + '"><div class="autocollant">' + D.picto(q.picto) + '</div><p class="sur">' + (tout ? 'Bravo, météorologue !' : 'Mission réussie !') + '</p><h3>' + typo(q.titre) + '</h3>' +
      '<p class="savoir">' + typo(q.savoir) + '</p>' +
      (chapFini ? '<p class="chap-fini">' + COCHE + typo(tout ? 'Tu as réussi toutes les missions de la station !' : 'Tu as terminé « ' + chap.nom + ' » !') + '</p>' : '') +
      (paquet ? '<a class="paquet" id="lien-paquet" href="' + paquet + '">' + PAQUET + '<span><b>Un paquet de Cartes des sciences !</b><small>Touche pour l’ouvrir dans ton album</small></span></a>' : '') +
      '<div class="actions"><button class="gros" id="fin-suite" type="button"><span>' + (suivante ? 'Mission suivante' : 'Retour à la station') + '</span>' + FLECHE + '</button>' + (suivante ? '<button class="petit" id="fin-carte" type="button">La station</button>' : '') + '</div></div>';
    f.hidden = false;
    sons.fanfare(); plusTard(() => Fete.lancer(chapFini ? 170 : 110), 300); if (chapFini) plusTard(() => Fete.lancer(120), 1000);
    plusTard(() => dire((tout ? 'Bravo, météorologue ! Tu as réussi toutes les missions. ' : 'Mission réussie ! ') + q.savoir + (paquet ? ' Tu gagnes un paquet de cartes des sciences !' : '')), 900);
    $('#fin-suite').onclick = () => { sons.clic(); fermerFin(); if (suivante) lancer(suivante); else carte(); };
    const fc = $('#fin-carte'); if (fc) fc.onclick = () => { sons.clic(); fermerFin(); carte(); };
    plusTard(() => { try { $('#fin-suite').focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 700);
  }
  const fermerFin = () => { toutArreter(); Fete.vider(); $('#fin').hidden = true; };

  /* ---------- Le carnet météo : les autocollants gagnés ---------- */
  function ouvrirCarnet() {
    taire(); sons.clic();
    const c = $('#carnet'), d = $('#carnet-dedans'), liste = missions(), ok = liste.filter(estFait);
    const fermer = () => { taire(); c.hidden = true; $('#btn-carnet').focus(); };
    const sommaire = () => {
      d.innerHTML = '<div class="carnet-couverture arrive"><header><h2>Mon carnet météo</h2><p>' + ok.length + ' sur ' + liste.length + (ok.length > 1 ? ' autocollants gagnés' : ' autocollant gagné') + '</p><button class="fermer" id="fermer-carnet" type="button" aria-label="Fermer le carnet">' +
        '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="3.2" stroke-linecap="round"/></svg></button></header><div class="vignettes">' +
        liste.map((q, i) => { const v = estFait(q); return '<button type="button" class="vignette' + (v ? ' gagnee' : '') + '" style="--i:' + i + '" data-id="' + q.id + '"' + (v ? '' : ' disabled') + ' aria-label="' + (v ? q.titre : 'Autocollant pas encore gagné') + '">' + D.picto(q.picto) + '<b>' + (v ? typo(q.titre) : '?') + '</b></button>'; }).join('') + '</div></div>';
      $('#fermer-carnet').onclick = () => { sons.clic(); fermer(); };
      $$('.vignette.gagnee', d).forEach(b => { b.onclick = () => { sons.pose(); fiche(liste.find(q => q.id === b.dataset.id)); }; });
      $('#fermer-carnet').focus();
    };
    const fiche = q => {
      d.innerHTML = '<div class="diplome arrive"><div class="autocollant">' + D.picto(q.picto) + '</div><p class="sur">Le savais-tu ?</p><h3>' + typo(q.titre) + '</h3><p class="savoir">' + typo(q.savoir) + '</p>' +
        '<div class="actions"><button class="gros" id="retour-carnet" type="button"><span>Le carnet</span></button><button class="petit" id="rejouer" type="button">Rejouer la mission</button></div></div>';
      $('#retour-carnet').onclick = () => { sons.clic(); taire(); sommaire(); };
      $('#rejouer').onclick = () => { sons.clic(); taire(); c.hidden = true; lancer(q); };
      dire(q.titre + '. ' + q.savoir); $('#retour-carnet').focus();
    };
    sommaire(); c.hidden = false;
  }

  /* ---------- Démarrage ---------- */
  function majSon() { const b = $('#btn-son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  function demarrer() {
    accueil(); majSon();
    $$('.age').forEach(b => { b.onclick = () => { age = b.dataset.age; memo.age = age; noter(); document.body.dataset.age = age; audio(); sons.clic(); carte(); }; });
    $('#btn-carte').onclick = () => { sons.clic(); if (document.body.dataset.ecran === 'jeu') carte(); else montrer('accueil'); };
    $('#btn-carnet').onclick = ouvrirCarnet;
    $('#btn-son').onclick = () => { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.clic(); } };
    $('#redire').onclick = () => { audio(); dire($('#consigne').dataset.texte); };
    suite.onclick = suivant;
    document.addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#carnet').hidden) { taire(); $('#carnet').hidden = true; $('#btn-carnet').focus(); } });
    document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });
    addEventListener('pagehide', taire);
    addEventListener('resize', ajuster);
    if (window.ResizeObserver) new ResizeObserver(ajuster).observe(zone);
  }
  demarrer();
})();
