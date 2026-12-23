// La station météo : le moteur. Il joue les manches décrites dans missions.js avec les dessins de dessin.js.
// Une erreur n'est jamais comptée contre l'enfant : elle ouvre une bulle qui explique (et qui est lue à voix haute à 4 ans).
// La progression est gardée dans localStorage, c'est tout.
(function () {
  'use strict';
  var M = window.METEO, D = window.Dessin;
  function $(id) { return document.getElementById(id); }
  function el(nom, cl, html) { var e = document.createElement(nom); if (cl) e.className = cl; if (html != null) e.innerHTML = html; return e; }
  var calme = !!(window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches);
  var TEMPS = ['soleil', 'pluie', 'neige', 'vent', 'orage', 'nuages'], SAISONS = ['printemps', 'ete', 'automne', 'hiver'];

  /* ───────── mémoire ───────── */
  // Une sauvegarde abîmée (texte illisible, valeurs absurdes) ne doit ni bloquer le jeu ni se propager : on ne reprend que ce qui a du sens.
  var memo = { son: true, 4: { faits: [], etoiles: {} }, 7: { faits: [], etoiles: {} } };
  function relire(lu) {
    if (!lu || typeof lu !== 'object') return;
    if (lu.son === false) memo.son = false;
    ['4', '7'].forEach(function (a) {
      var p = lu[a], nb = M[a].length, n;
      if (!p || typeof p !== 'object') return;
      if (Array.isArray(p.faits)) p.faits.forEach(function (i) { if (typeof i === 'number' && i % 1 === 0 && i >= 0 && i < nb && memo[a].faits.indexOf(i) < 0) memo[a].faits.push(i); });
      if (p.etoiles && typeof p.etoiles === 'object') memo[a].faits.forEach(function (i) { n = p.etoiles[i]; if (typeof n === 'number' && n >= 1) memo[a].etoiles[i] = Math.min(3, Math.floor(n)); });
    });
  }
  try { relire(JSON.parse(localStorage.getItem('meteo-progres') || 'null')); } catch (e) {}
  function garder() { try { localStorage.setItem('meteo-progres', JSON.stringify(memo)); } catch (e) {} }

  var age = null, iM = 0, iK = 0, mission = null, manches = [], manche = null, erreurs = 0, resolu = false, apres = null, minuteries = [], comptes = [];
  function plusTard(fn, ms) { var t = setTimeout(fn, ms); minuteries.push(t); return t; }
  function oublier() { minuteries.forEach(clearTimeout); minuteries = []; comptes.forEach(clearTimeout); comptes = []; }
  // Un enfant tape souvent deux fois : pendant un court instant après l'arrivée d'un nouvel écran, ses boutons n'écoutent pas encore,
  // pour que le second toucher ne réponde pas à la question suivante ou ne saute pas ce qu'il y a à lire.
  var sourd = 0;
  function patience(ms) { sourd = Date.now() + ms; }
  function tropTot() { return Date.now() < sourd; }

  /* ───────── le hasard : d'une partie à l'autre, ni les mêmes mesures ni les réponses à la même place ───────── */
  function melanger(t) { t = t.slice(); for (var i = t.length - 1, j, x; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  var deja = {};     // la variante jouée la dernière fois, manche par manche : on en change
  function tirer(mi) {
    var liste = mi.manches.slice(), iv = -1;
    (mi.permute || []).forEach(function (g) { var m = melanger(g.map(function (i) { return mi.manches[i]; })); g.forEach(function (i, k) { liste[i] = m[k]; }); });
    return liste.map(function (base, k) {
      var m = {}, c, v, cle = age + '/' + mi.id + '/' + mi.manches.indexOf(base), n = base.var ? base.var.length : 0;
      for (c in base) if (c !== 'var') m[c] = base[c];
      if (n) {
        if (!base.suit || iv < 0 || iv >= n) { do iv = Math.floor(Math.random() * n); while (n > 1 && iv === deja[cle]); }
        deja[cle] = iv; v = base.var[iv]; for (c in v) m[c] = v[c];
      }
      if (m.q2 && k > 0 && liste[k - 1].q2) m.q = m.q2;
      if (m.options && !m.fixe) { do m.options = melanger(m.options); while (m.type === 'ordre' && m.options.join() === m.ordre.join()); }
      return m;
    });
  }

  /* ───────── la typographie française : espaces insécables avant ? ! : ; », après «, et entre un nombre et son unité ───────── */
  function typo(s) {
    return String(s).replace(/ ([?!;:»])/g, '\u202f$1').replace(/« /g, '«\u202f').replace(/(\d) (°C|mm|km|litres?|degrés?|secondes?|mètres?|jours?)(?![a-zé])/g, '$1\u00a0$2').replace(/ (÷|=|−|\+) /g, '\u00a0$1 ');
  }

  /* ───────── sons (Web Audio, rien à télécharger) ───────── */
  var son = (function () {
    var ac = null;
    function audio() {
      if (!memo.son || document.hidden) return null;
      if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
      if (ac.state === 'suspended') { try { ac.resume(); } catch (e) {} }
      return ac;
    }
    function note(fq, d, o) {
      var a = audio(); if (!a) return; o = o || {};
      var t = a.currentTime + (o.quand || 0), osc = a.createOscillator(), g = a.createGain();
      osc.type = o.type || 'sine'; osc.frequency.setValueAtTime(fq, t); if (o.vers) osc.frequency.exponentialRampToValueAtTime(o.vers, t + d);
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(o.vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      osc.connect(g); g.connect(a.destination); osc.start(t); osc.stop(t + d + 0.05);
    }
    function bruit(d, o) {
      var a = audio(); if (!a) return; o = o || {};
      var n = Math.floor(a.sampleRate * d), buf = a.createBuffer(1, n, a.sampleRate), x = buf.getChannelData(0), i;
      for (i = 0; i < n; i++) x[i] = Math.random() * 2 - 1;
      var src = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(), t = a.currentTime + (o.quand || 0);
      src.buffer = buf; fl.type = o.filtre || 'lowpass'; fl.frequency.setValueAtTime(o.f || 800, t); if (o.vers) fl.frequency.exponentialRampToValueAtTime(o.vers, t + d);
      if (o.q) fl.Q.value = o.q;
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(o.vol || 0.2, t + (o.monte || 0.02)); g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      src.connect(fl); fl.connect(g); g.connect(a.destination); src.start(t);
    }
    return {
      reveil: audio, pause: function () { try { if (ac && ac.state === 'running') ac.suspend(); } catch (e) {} }, reprise: function () { try { if (ac && memo.son && ac.state === 'suspended') ac.resume(); } catch (e) {} },
      clic: function () { note(520, 0.08, { vers: 760, vol: 0.09 }); },
      pop: function () { note(440, 0.1, { vers: 880, vol: 0.12, type: 'triangle' }); },
      tic: function () { note(900, 0.05, { type: 'triangle', vol: 0.1 }); },
      juste: function () { note(659, 0.16, { type: 'triangle' }); note(988, 0.3, { type: 'triangle', quand: 0.13 }); },
      doux: function () { note(330, 0.2, { vers: 262, vol: 0.1 }); },
      bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (fq, i) { note(fq, 0.3, { quand: i * 0.11, vol: 0.13, type: 'triangle' }); }); },
      fanfare: function () { [392, 523, 659, 784, 659, 784, 1047].forEach(function (fq, i) { note(fq, 0.26, { quand: i * 0.16, vol: 0.13, type: 'triangle' }); note(fq / 2, 0.26, { quand: i * 0.16, vol: 0.07 }); }); },
      soleil: function () { [784, 988, 1175].forEach(function (fq, i) { note(fq, 0.5, { quand: i * 0.07, vol: 0.07 }); }); },
      pluie: function () { bruit(1.8, { filtre: 'highpass', f: 2400, vol: 0.09, monte: 0.3 }); for (var i = 0; i < 6; i++) note(900 + Math.random() * 900, 0.06, { quand: 0.1 + i * 0.22 + Math.random() * 0.1, vol: 0.04, vers: 500 }); },
      neige: function () { [1568, 1319, 1760, 1175].forEach(function (fq, i) { note(fq, 0.7, { quand: i * 0.22, vol: 0.05 }); }); },
      vent: function () { bruit(1.9, { filtre: 'bandpass', f: 300, vers: 900, q: 2.5, vol: 0.32, monte: 0.7 }); },
      tonnerre: function (quand) { bruit(2.2, { f: 220, vers: 50, vol: 0.55, quand: quand || 0, monte: 0.06 }); bruit(1.2, { f: 90, vol: 0.5, quand: (quand || 0) + 0.25, monte: 0.2 }); },
      bulle: function () { note(300, 0.22, { vers: 900, vol: 0.09 }); }
    };
  })();
  // La voix : seulement si l'appareil sait parler français. (Une voix étrangère lisant du français, c'est pire que le silence.)
  // Tant que la liste des voix n'est pas arrivée (elle arrive souvent après coup), on laisse le navigateur choisir d'après la langue.
  var voix = null, parle = !!(window.speechSynthesis && window.SpeechSynthesisUtterance);
  function choisirVoix() {
    try {
      var toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return /^fr/i.test(x.lang); });
      voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang) && x.localService; })[0] || v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
      parle = !!voix || !toutes.length;
    } catch (e) { parle = false; }
    var r = $('redire'); if (r) r.hidden = !parle || document.body.getAttribute('data-ecran') !== 'jeu';
  }
  function dire(texte) {
    if (!memo.son || !parle || !texte) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(texte.replace(/[\u00a0\u202f]/g, ' ').replace(/−\s?/g, 'moins ').replace(/÷/g, 'divisé par').replace(/\(°C\)/g, '').replace(/°C/g, 'degrés').replace(/(\d) mm\b/g, '$1 millimètres').replace(/\(mm\)/g, '').replace(/(\d) km\b/g, '$1 kilomètres'));
      u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.92; speechSynthesis.speak(u);
    } catch (e) {}
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) {} }

  /* ───────── le ciel qui tombe : pluie, neige, feuilles, confettis (canvas) ───────── */
  var ciel = (function () {
    var cv = $('meteo'), c = cv.getContext('2d'), W = 0, H = 0, mode = '', parts = [], confs = [], dernier = 0, sale = false, tourne = 0;
    var NB = { pluie: 110, orage: 180, bruine: 46, neige: 90, vent: 30 };
    function taille() {
      var r = Math.min(window.devicePixelRatio || 1, 2); W = window.innerWidth; H = window.innerHeight;
      cv.width = Math.round(W * r); cv.height = Math.round(H * r); c.setTransform(r, 0, 0, r, 0, 0); if (calme) fige(); else { sale = true; marche(); }
    }
    function nouveau(p, haut) {
      p.x = Math.random() * (W + 200) - 100; p.y = haut ? -20 - Math.random() * 60 : Math.random() * H; p.a = Math.random() * 6.3; p.k = Math.random();
      if (mode === 'vent') { p.x = haut ? -40 - Math.random() * 200 : Math.random() * W; p.y = Math.random() * H * 0.9; }
      return p;
    }
    function regler(m) {
      if (m === mode) return; mode = m; parts = [];
      var n = Math.round((NB[m] || 0) * Math.min(1.4, Math.max(0.45, W * H / 968000)));
      for (var i = 0; i < n; i++) parts.push(nouveau({}, false));
      if (calme) fige(); else marche();
    }
    function dessine(dt, T) {
      var i, p, v;
      c.clearRect(0, 0, W, H); sale = parts.length > 0 || confs.length > 0;
      if (mode === 'pluie' || mode === 'orage' || mode === 'bruine') {
        v = mode === 'orage' ? 1150 : mode === 'bruine' ? 620 : 880;
        c.strokeStyle = mode === 'bruine' ? 'rgba(255,255,255,.75)' : 'rgba(214,236,255,.85)'; c.lineWidth = mode === 'bruine' ? 2 : 2.6; c.lineCap = 'round'; c.beginPath();
        for (i = 0; i < parts.length; i++) {
          p = parts[i]; p.y += v * (0.8 + p.k * 0.4) * dt; p.x -= v * (mode === 'orage' ? 0.34 : 0.16) * dt; if (p.y > H + 20) nouveau(p, true);
          c.moveTo(p.x, p.y); c.lineTo(p.x + (mode === 'orage' ? 8 : 4), p.y - (14 + p.k * 12));
        }
        c.stroke();
      } else if (mode === 'neige') {
        c.fillStyle = 'rgba(255,255,255,.95)';
        for (i = 0; i < parts.length; i++) {
          p = parts[i]; p.y += (45 + p.k * 60) * dt; p.x += Math.sin(T * 1.2 + p.a) * 26 * dt; if (p.y > H + 10) nouveau(p, true);
          c.beginPath(); c.arc(p.x, p.y, 2.2 + p.k * 3.4, 0, 6.3); c.fill();
        }
      } else if (mode === 'vent') {
        for (i = 0; i < parts.length; i++) {
          p = parts[i]; p.x += (330 + p.k * 320) * dt; p.y += Math.sin(T * 3 + p.a) * 60 * dt; p.a += dt * 0.2; if (p.x > W + 40) nouveau(p, true);
          if (i % 3 === 0) { c.strokeStyle = 'rgba(255,255,255,.7)'; c.lineWidth = 3; c.lineCap = 'round'; c.beginPath(); c.moveTo(p.x, p.y); c.quadraticCurveTo(p.x - 30, p.y - 8, p.x - 64 - p.k * 40, p.y); c.stroke(); }
          else { c.save(); c.translate(p.x, p.y); c.rotate(T * 5 + p.a * 9); c.fillStyle = ['#e8742a', '#d9482f', '#f2b13c', '#7bbf4a'][i % 4]; c.beginPath(); c.ellipse(0, 0, 9, 4.5, 0, 0, 6.3); c.fill(); c.restore(); }
        }
      }
      for (i = confs.length - 1; i >= 0; i--) {
        p = confs[i]; p.vie -= dt; if (p.vie <= 0) { confs.splice(i, 1); continue; }
        p.vy = Math.min(p.vy + 640 * dt, 210); p.vx *= 1 - 1.6 * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.rot += p.vr * dt;
        c.save(); c.translate(p.x, p.y); c.rotate(p.rot); c.globalAlpha = Math.min(1, p.vie); c.fillStyle = p.coul; c.fillRect(-p.r, -p.r * 0.45, p.r * 2, p.r * 0.9); c.restore();
      }
    }
    function fige() { dessine(0, 0); }
    // La boucle s'arrête dès qu'il n'y a plus rien à faire tomber (accueil, carte, beau temps) et quand l'onglet est caché.
    function boucle(t) {
      var dt = dernier ? Math.min(0.05, (t - dernier) / 1000) : 0; dernier = t; tourne = 0;
      if (calme || document.hidden) return;
      if (parts.length || confs.length || sale) dessine(dt, t / 1000);
      if (parts.length || confs.length || sale) tourne = requestAnimationFrame(boucle); else dernier = 0;
    }
    function marche() { if (!tourne && !calme && !document.hidden && (parts.length || confs.length || sale)) { dernier = 0; tourne = requestAnimationFrame(boucle); } }
    function confettis(x, y, n) {
      if (calme) return;
      var coul = ['#ff6b5a', '#ffc93c', '#3fbf9f', '#3aa7e8', '#9a55c9', '#fff'];
      for (var i = 0; i < n; i++) confs.push({ x: x + (Math.random() - 0.5) * 60, y: y, vx: (Math.random() - 0.5) * 640, vy: -260 - Math.random() * 480, vie: 2.2 + Math.random(), r: 5 + Math.random() * 5, rot: Math.random() * 6, vr: (Math.random() - 0.5) * 14, coul: coul[i % coul.length] });
      marche();
    }
    window.addEventListener('resize', taille); taille();
    return { regler: regler, confettis: confettis, marche: marche };
  })();

  /* ───────── le paysage et son état ───────── */
  $('monde').innerHTML = D.paysage();
  var paysage = $('paysage'), lou = $('lou'), extra = $('extra');
  var scene = { t: 'soleil', s: 'ete', arc: 0, gel: 0, vue: '', h: [] }, orageT = 0, compteActif = false;
  function appliquer(muet) {
    var avant = paysage.getAttribute('data-temps');
    paysage.setAttribute('data-temps', scene.t); paysage.setAttribute('data-saison', scene.s);
    paysage.setAttribute('data-arc', scene.arc ? '1' : '0'); paysage.setAttribute('data-gel', scene.gel ? '1' : '0'); paysage.setAttribute('data-vue', scene.vue || '');
    lou.setAttribute('class', scene.h.map(function (h) { return 'p-' + h; }).join(' '));
    ciel.regler(scene.arc ? 'bruine' : scene.t === 'pluie' || scene.t === 'orage' || scene.t === 'neige' || scene.t === 'vent' ? scene.t : '');
    if (!muet && avant !== scene.t && son[scene.t]) son[scene.t]();
    clearTimeout(orageT); if (scene.t === 'orage' && !calme && !compteActif) orageT = setTimeout(function tonne() { eclair(true); orageT = setTimeout(tonne, 3200 + Math.random() * 3200); }, 900);
  }
  function poser(sc, muet) { sc = sc || {}; scene = { t: sc.t || 'soleil', s: sc.s || 'ete', arc: sc.arc ? 1 : 0, gel: sc.gel ? 1 : 0, vue: sc.vue || '', h: (sc.h || []).slice() }; appliquer(muet); }
  function changer(p) { for (var k in p) scene[k] = p[k]; appliquer(); }
  function eclair(avecSon) {
    paysage.classList.remove('flash'); void paysage.getBoundingClientRect(); paysage.classList.add('flash');
    setTimeout(function () { paysage.classList.remove('flash'); }, 900);
    if (avecSon) son.tonnerre(0.45);
  }
  function louSaute() { lou.classList.add('saute'); setTimeout(function () { lou.classList.remove('saute'); }, 900); }

  /* ───────── écrans ───────── */
  function ecran(nom) {
    document.body.setAttribute('data-ecran', nom);
    $('accueil').hidden = nom !== 'accueil'; $('carte').hidden = nom !== 'carte'; $('bravo').hidden = nom !== 'bravo';
    $('pupitre').hidden = nom !== 'jeu'; $('consigne').hidden = nom !== 'jeu'; $('maison').hidden = nom === 'accueil' || nom === 'carte';
    $('redire').hidden = nom !== 'jeu' || !parle;
    if (nom !== 'jeu') { $('tableau').hidden = true; $('bulle').hidden = true; extra.innerHTML = ''; paysage.removeAttribute('data-cycle'); paysage.classList.remove('crue'); compteActif = false; }
    mesurer();
  }
  function mesurer() {
    var p = $('pupitre'), c = $('consigne'), r = document.documentElement.style;
    r.setProperty('--ph', (p.hidden ? 0 : p.offsetHeight) + 'px');
    // Écran en hauteur : on resserre le décor autour de la colline (sauf pour le cycle de l'eau, qui a besoin de la mer et de la montagne).
    var etroit = window.innerWidth / Math.max(1, window.innerHeight - (p.hidden ? 0 : p.offsetHeight)) < 1.05 && !paysage.hasAttribute('data-cycle');
    if (paysage.getAttribute('data-etroit') !== (etroit ? '1' : '0')) { paysage.setAttribute('viewBox', etroit ? '280 -140 640 900' : '0 0 1200 760'); paysage.setAttribute('data-etroit', etroit ? '1' : '0'); } r.setProperty('--ch', Math.round(c.hidden ? 60 : c.getBoundingClientRect().bottom) + 'px');
  }
  window.addEventListener('resize', mesurer);
  if (window.ResizeObserver) new ResizeObserver(mesurer).observe($('pupitre'));

  function versAccueil() { oublier(); taire(); poser({ t: 'soleil', s: 'ete' }, true); ecran('accueil'); patience(350); M.enCours = null; }
  function versCarte() {
    oublier(); taire(); poser({ t: 'soleil', s: 'printemps' }, true); M.enCours = null;
    var ol = $('missions'), faits = memo[age].faits, prochain = 0; while (faits.indexOf(prochain) >= 0) prochain++;
    ol.innerHTML = '';
    M[age].forEach(function (mi, i) {
      var li = el('li'), b = el('button', faits.indexOf(i) >= 0 ? 'fait' : i === prochain ? 'ici' : ''), n = memo[age].etoiles[i] || 0;
      b.type = 'button'; b.disabled = i > prochain; b.setAttribute('data-m', i);
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + mi.titre + (i > prochain ? ' (à débloquer)' : faits.indexOf(i) >= 0 ? ' (réussie)' : ''));
      b.innerHTML = '<span class="no">' + (i + 1) + '</span>' + D.ic(mi.icone) + '<b>' + mi.titre + '</b><span class="et" aria-hidden="true">' + (faits.indexOf(i) >= 0 ? '★★★'.slice(0, n || 1) + '<i>' + '★★★'.slice(n || 1) + '</i>' : i > prochain ? '<span class="cadenas"></span>' : '') + '</span>';
      b.addEventListener('click', function () { if (tropTot()) return; son.clic(); lancer(i); });
      li.appendChild(b); ol.appendChild(li);
    });
    ecran('carte'); patience(350);
    var ici = ol.querySelector('.ici') || ol.querySelector('button'); if (ici) ici.focus({ preventScroll: true });
  }
  function lancer(i) { iM = i; mission = M[age][i]; manches = tirer(mission); iK = 0; erreurs = 0; ecran('jeu'); jouer(); }

  /* ───────── une manche ───────── */
  function consigne(texte) { $('texte').textContent = typo(texte); if (age === '4') dire(texte); }
  function bulle(texte) {
    var b = $('bulle'); $('bulleTexte').textContent = typo(texte); b.hidden = false; b.classList.remove('pop'); void b.offsetWidth; b.classList.add('pop');
    if (age === '4') dire(texte);
  }
  function rater(texte, bouton) {
    erreurs++; son.doux(); if (bouton) { bouton.classList.add('non'); bouton.disabled = true; }
    bulle(texte);
  }
  function montrerSavoir(texte, suite) {
    $('bulle').hidden = true; $('options').hidden = true; $('savoir').hidden = false; $('savoirTexte').innerHTML = typo(texte); apres = suite;
    patience(600); mesurer(); $('continuer').focus({ preventScroll: true });
  }
  function reussir() {
    if (resolu) return; resolu = true; oublier(); son.juste(); if (manche.ap) changer(manche.ap);
    louSaute(); ciel.confettis(window.innerWidth / 2, window.innerHeight * 0.55, 26);
    montrerSavoir(manche.savoir || 'Bravo !', suivante); if (age === '4') dire(manche.savoir || 'Bravo !');
  }
  function suivante() { iK++; if (iK < manches.length) jouer(); else finMission(); }
  $('continuer').addEventListener('click', function () { if (tropTot()) return; son.clic(); var s = apres; apres = null; if (s) s(); });

  function bouton(o, m) {
    var dessin = !m.texte && D.ic(o), b = el('button', 'opt ' + (dessin ? 'image' : 'texte'));
    b.type = 'button'; b.setAttribute('data-o', o);
    if (dessin) { b.innerHTML = dessin + '<span class="nom">' + (M.OPT[o] || o) + '</span>'; b.setAttribute('aria-label', M.OPT[o] || o); }
    else b.textContent = typo(m.texte ? M.OPT[o] : o);
    return b;
  }
  function tableau(t) {
    var T = $('tableau'); compteActif = false;
    if (!t) { T.hidden = true; T.innerHTML = ''; T.removeAttribute('data-k'); return; }
    T.hidden = false; T.setAttribute('data-k', t.k); T.innerHTML = t.k === 'compte' ? D.tab.compte() : D.tab[t.k](t);
    if (t.k === 'orbite') preparerOrbite(t);
    if (t.k === 'carte' && t.montre) for (var z in t.montre) poserPicto(z, t.montre[z]);
    if (t.k === 'compte') { compteActif = true; $('rejouer').addEventListener('click', function () { if (resolu) return; son.clic(); compter(t.sec); }); plusTard(function () { compter(t.sec); }, 900); }
  }
  function jouer() {
    oublier(); manche = M.enCours = manches[iK]; resolu = false; apres = null; patience(350);
    var m = manche, O = $('options');
    $('bulle').hidden = true; $('savoir').hidden = true; O.hidden = false; O.innerHTML = ''; O.className = '';
    extra.innerHTML = ''; paysage.removeAttribute('data-cycle'); paysage.classList.remove('crue');
    document.body.setAttribute('data-type', m.type);
    poser(m.sc); tableau(m.tab);
    $('pas').innerHTML = manches.map(function (x, k) { return '<li class="' + (k < iK ? 'fait' : k === iK ? 'ici' : '') + '"></li>'; }).join('');
    consigne(m.q);
    ({ choix: mChoix, multi: mMulti, regle: mRegle, ordre: mOrdre, orbite: mOrbite, carte: mCarte, cycle: mCycle, info: mInfo })[m.type](m, O);
    mesurer();
  }

  // Une seule bonne réponse. À 4 ans, une mauvaise carte du temps montre quand même ce qu'elle fait, deux secondes.
  function mChoix(m, O) {
    O.className = m.options.length > 4 ? 'serre' : '';
    m.options.forEach(function (o) {
      var b = bouton(o, m);
      b.addEventListener('click', function () {
        if (resolu || tropTot()) return;
        if (o === m.bon) { b.classList.add('oui'); reussir(); return; }
        rater((m.aides && m.aides[o]) || m.aide || 'Essaie encore.', b);
        if (m.ap && m.ap.t && TEMPS.indexOf(o) >= 0) { changer({ t: o }); plusTard(function () { if (!resolu) changer({ t: (m.sc && m.sc.t) || 'soleil' }); }, 2400); }
        if (m.ap && m.ap.s && SAISONS.indexOf(o) >= 0) { changer({ s: o }); plusTard(function () { if (!resolu) changer({ s: (m.sc && m.sc.s) || 'ete' }); }, 2400); }
      });
      O.appendChild(b);
    });
  }
  // Plusieurs bonnes réponses à trouver : les habits de Lou, ou les deux ingrédients de l'arc-en-ciel.
  function mMulti(m, O) {
    var reste = m.bons.length;
    O.className = m.options.length > 4 ? 'serre' : '';
    m.options.forEach(function (o) {
      var b = bouton(o, m);
      b.addEventListener('click', function () {
        if (resolu || b.disabled || tropTot()) return;
        if (m.bons.indexOf(o) < 0) { rater((m.aides && m.aides[o]) || m.aide || 'Essaie encore.', b); return; }
        b.classList.add('oui'); b.disabled = true; reste--; $('bulle').hidden = true;
        if (m.genre === 'habit') { scene.h.push(o); appliquer(); son.pop(); louSaute(); } else changer({ t: o });
        if (!reste) plusTard(reussir, m.genre === 'habit' ? 500 : 900);
      });
      O.appendChild(b);
    });
  }
  // Régler le thermomètre, degré par degré, puis valider.
  function mRegle(m, O) {
    var v = m.tab.v;
    O.className = 'regle';
    [[-5, '−5'], [-1, '−1'], [1, '+1'], [5, '+5']].forEach(function (p) {
      var b = el('button', 'opt pas' + (p[0] < 0 ? ' froid' : ' chaud'), p[1]); b.type = 'button'; b.setAttribute('data-pas', p[0]);
      b.setAttribute('aria-label', (p[0] < 0 ? 'Baisser de ' : 'Monter de ') + Math.abs(p[0]) + (Math.abs(p[0]) > 1 ? ' degrés' : ' degré'));
      b.addEventListener('click', function () {
        if (resolu || tropTot()) return; v = Math.max(-20, Math.min(40, v + p[0])); son.tic(); D.tab.reglerThermo($('tableau'), v);
        if (!!scene.gel !== (v <= 0)) changer({ gel: v <= 0 ? 1 : 0 });
      });
      O.appendChild(b);
    });
    var ok = el('button', 'opt valider', '<span class="mot">Valider</span><span class="pic">✓</span>'); ok.type = 'button'; ok.id = 'valider';
    ok.addEventListener('click', function () {
      if (resolu || tropTot()) return;
      if (v === m.cible) reussir(); else rater(m.aide + (v > m.cible ? ' Pour l’instant, le liquide est trop haut.' : ' Pour l’instant, le liquide est trop bas.'));
    });
    O.appendChild(ok);
  }
  // Toucher les étiquettes dans le bon ordre.
  function mOrdre(m, O) {
    var k = 0; O.className = 'ordre';
    m.options.forEach(function (o) {
      var b = bouton(o, m);
      b.addEventListener('click', function () {
        if (resolu || b.classList.contains('oui') || tropTot()) return;
        if (o !== m.ordre[k]) { erreurs++; son.doux(); b.classList.remove('hesite'); void b.offsetWidth; b.classList.add('hesite'); bulle((m.aides && m.aides[m.ordre[k]]) || m.aide); return; }
        k++; b.classList.add('oui'); b.insertBefore(el('span', 'rang', String(k)), b.firstChild); b.style.order = k; son.pop(); $('bulle').hidden = true;
        if (k === m.ordre.length) plusTard(reussir, 400);
      });
      O.appendChild(b);
    });
  }
  function mInfo(m, O) {
    var b = el('button', 'opt valider', '<span class="mot">J’ai bien observé</span><span class="pic">➜</span>'); b.type = 'button'; b.id = 'observe';
    b.addEventListener('click', function () { if (tropTot()) return; son.clic(); suivante(); }); O.className = 'seul'; O.appendChild(b); patience(600);
  }

  /* ───────── la Terre autour du Soleil ───────── */
  var DIT = {
    ete: 'Fin juin, le nord de la Terre penche le plus vers le Soleil : l’été commence en France.', automne: 'Fin septembre, le nord ne penche ni vers le Soleil ni à l’opposé : l’automne commence en France.',
    hiver: 'Fin décembre, le nord de la Terre penche le plus à l’opposé du Soleil : l’hiver commence en France.', printemps: 'Fin mars, le nord ne penche ni vers le Soleil ni à l’opposé : le printemps commence en France.'
  };
  function preparerOrbite(t) {
    var T = $('tableau'), terres = T.querySelectorAll('.terre');
    if (t.montre) { T.firstChild.classList.add('tout'); return; }
    Array.prototype.forEach.call(terres, function (g) {
      function touche() {
        var s = g.getAttribute('data-s'), m = manche;
        if (tropTot()) return;
        if (t.libre) { son.pop(); g.classList.add('vu'); bulle(DIT[s]); changer({ s: s, t: s === 'hiver' ? 'neige' : 'soleil' }); return; }
        if (resolu || g.classList.contains('non')) return;
        if (s === m.bon) { g.classList.add('vu', 'bon'); reussir(); } else { g.classList.add('non'); rater(m.aide); }
      }
      g.addEventListener('click', touche);
      g.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); touche(); } });
    });
  }
  function mOrbite(m, O) { O.className = 'seul'; O.appendChild(el('p', 'geste', 'Touche une des quatre Terres sur le schéma.')); }

  /* ───────── la carte du bulletin ───────── */
  function poserPicto(z, o) {
    var g = $('tableau').querySelector('.zone[data-z="' + z + '"]'); if (!g) return;
    g.querySelector('.picto').innerHTML = o ? D.ic(o).replace('<svg ', '<svg x="-36" y="-36" width="72" height="72" ') : ''; g.classList.toggle('plein', !!o); g.classList.remove('faux');
  }
  function mCarte(m, O) {
    var T = $('tableau'), choisi = null, place = {};
    T.hidden = false; T.setAttribute('data-k', 'carte'); T.innerHTML = D.tab.carte(); T.firstChild.classList.add('active');
    O.className = 'serre';
    m.palette.forEach(function (o) {
      var b = bouton(o, m);
      b.addEventListener('click', function () {
        if (resolu || tropTot()) return; son.clic(); choisi = o; $('bulle').hidden = true;
        Array.prototype.forEach.call(O.querySelectorAll('.image'), function (x) { x.classList.toggle('choisi', x === b); x.setAttribute('aria-pressed', x === b ? 'true' : 'false'); });
      });
      O.appendChild(b);
    });
    Array.prototype.forEach.call(T.querySelectorAll('.zone'), function (g) {
      var z = g.getAttribute('data-z');
      function touche() {
        if (resolu || tropTot()) return;
        if (place[z] && (!choisi || place[z] === choisi)) { delete place[z]; poserPicto(z, null); son.clic(); return; }
        if (!choisi) { bulle('Choisis d’abord un pictogramme en bas, puis touche une région de l’île.'); return; }
        place[z] = choisi; poserPicto(z, choisi); son.pop();
      }
      g.addEventListener('click', touche);
      g.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); touche(); } });
    });
    var ok = el('button', 'opt valider', '<span class="mot">Présenter</span><span class="pic">✓</span>'); ok.type = 'button'; ok.id = 'valider';
    ok.addEventListener('click', function () {
      if (resolu || tropTot()) return;
      var z, manque = [], faux = [], trop = [];
      for (z in m.bulletin) { if (!place[z]) manque.push(z); else if (place[z] !== m.bulletin[z]) faux.push(z); }
      for (z in place) if (!m.bulletin[z]) trop.push(z);
      if (!manque.length && !faux.length && !trop.length) { reussir(); return; }
      faux.concat(trop).forEach(function (x) { T.querySelector('.zone[data-z="' + x + '"]').classList.add('faux'); });
      rater(faux.length ? ((m.indices && m.indices[faux[0]]) || 'Regarde la région entourée de rouge : ce n’est pas ce que dit le bulletin. Sur la carte, le nord est en haut, le sud en bas, l’est à droite et l’ouest à gauche.')
        : trop.length ? 'Le bulletin ne parle pas de la région entourée de rouge. Touche-la pour enlever son pictogramme.'
        : 'Il manque encore ' + (manque.length > 1 ? manque.length + ' régions' : 'une région') + '. Relis bien le bulletin : nord en haut, sud en bas, est à droite, ouest à gauche.');
    });
    O.appendChild(ok);
  }

  /* ───────── l'éclair, puis le tonnerre : on compte ───────── */
  function compter(sec) {
    comptes.forEach(clearTimeout); comptes = []; var n = $('secondes'), b = $('boum'); if (!n) return;
    n.textContent = '0'; b.textContent = typo('L’éclair !'); b.className = 'vu'; eclair(false);
    for (var i = 1; i <= sec; i++) (function (k) { comptes.push(setTimeout(function () { if (!$('secondes') || n !== $('secondes')) return; n.textContent = k; b.className = ''; b.textContent = k < sec ? '…' : typo('Boum ! Le tonnerre'); if (k < sec) son.tic(); else { b.className = 'vu boum'; son.tonnerre(); } }, k * 1000)); })(i);
  }

  /* ───────── le cycle de l'eau, à faire tourner soi-même ───────── */
  var ce = 0, cn = 0, cPause = false;
  var VAP = [[120, 170, 300], [220, 265, 285], [320, 360, 305]], TRAJET = [[560, 190, 1], [760, 150, 1.12], [938, 128, 1.3]];
  var ETIQ = [[40, 470, 'Évaporation'], [262, 338, 'Condensation'], [0, 0, ''], [700, 268, 'Précipitations'], [640, 668, 'Ruissellement']];
  function mCycle(m, O) {
    extra.innerHTML = D.cycle(); ce = 0; O.className = 'seul frise';
    O.innerHTML = '<ol id="frise">' + M.CYCLE.map(function (e, k) { return '<li data-k="' + k + '"><span>' + (k + 1) + '</span><b>?</b></li>'; }).join('') + '</ol>';
    cycleEtape();
  }
  function cycleEtape() {
    var e = M.CYCLE[ce]; cn = 0; cPause = false; paysage.setAttribute('data-cycle', ce); consigne(e.q);
    Array.prototype.forEach.call(document.querySelectorAll('#frise li'), function (li, k) { li.className = k < ce ? 'fait' : k === ce ? 'ici' : ''; if (k < ce) li.querySelector('b').textContent = M.CYCLE[k].nom; });
    $('options').hidden = false; $('savoir').hidden = true; mesurer();
  }
  function cycleFin() {
    var e = M.CYCLE[ce]; cPause = true; son.juste();
    plusTard(function () {
      if (ETIQ[ce][2]) $('cEtiq').insertAdjacentHTML('beforeend', '<text class="etiq" x="' + ETIQ[ce][0] + '" y="' + ETIQ[ce][1] + '">' + ETIQ[ce][2] + '</text>');
      montrerSavoir('<b>' + e.nom + '.</b> ' + e.savoir, function () { if (ce < M.CYCLE.length - 1) { ce++; cycleEtape(); } else suivante(); });
    }, calme ? 200 : 1100);
  }
  function cycleTouche(c, cible) {
    if (cPause || tropTot() || !manche || manche.type !== 'cycle' || document.body.getAttribute('data-ecran') !== 'jeu') return;
    var e = M.CYCLE[ce], g, k, N = $('cNuage');
    if (c !== e.cible) { rater(e.aide); return; }
    $('bulle').hidden = true;
    if (ce === 0) {
      k = cn++; $('cVapeurs').insertAdjacentHTML('beforeend', D.vapeur(VAP[k][0])); g = $('cVapeurs').lastChild; son.bulle();
      void g.getBoundingClientRect(); g.style.transform = 'translate(' + VAP[k][1] + 'px,' + VAP[k][2] + 'px)';
      if (cn === e.n) cycleFin();
    } else if (ce === 1) {
      g = cible.closest('.vapeur'); if (!g || g.classList.contains('froid')) return;
      g.classList.add('froid'); son.pop(); cn++;
      if (cn === e.n) { cPause = true; plusTard(function () {
        Array.prototype.forEach.call(document.querySelectorAll('.vapeur'), function (v) { v.style.transform = 'translate(360px,250px)'; v.classList.add('fond'); });
        N.style.transform = 'translate(360px,250px) scale(.9)'; N.style.opacity = 1; N.classList.add('la'); cycleFin();
      }, 500); }
    } else if (ce === 2) {
      k = cn++; son.vent(); N.style.transform = 'translate(' + TRAJET[k][0] + 'px,' + TRAJET[k][1] + 'px) scale(' + TRAJET[k][2] + ')'; N.setAttribute('data-gris', cn);
      if (cn === e.n) cycleFin();
    } else if (ce === 3) {
      N.classList.add('pleut'); paysage.classList.add('crue'); son.pluie(); cycleFin();
    } else {
      g = cible.closest('.bouee'); k = +g.getAttribute('data-k');
      if (g.classList.contains('prise')) return;
      if (k !== cn) { rater(e.aide); return; }
      g.classList.add('prise'); son.pop(); cn++;
      var G = $('cGoutte'); G.style.opacity = 1; G.style.transform = 'translate(' + (D.BOUEES[k][0] - 938) + 'px,' + (D.BOUEES[k][1] - 468) + 'px)';
      if (cn === e.n) { cPause = true; plusTard(function () { G.style.transform = 'translate(' + (360 - 938) + 'px,' + (668 - 468) + 'px)'; son.pluie(); cycleFin(); }, 700); }
    }
  }
  paysage.addEventListener('click', function (ev) { var t = ev.target.closest ? ev.target.closest('[data-c]') : null; if (t) cycleTouche(t.getAttribute('data-c'), ev.target); });

  /* ───────── fin de mission ───────── */
  function finMission() {
    var faits = memo[age].faits, n = age === '4' || erreurs === 0 ? 3 : erreurs <= 2 ? 2 : 1, dernier = iM === M[age].length - 1, etape = iM < 4 ? 0 : 1, adresse = '', complet = true, i;
    if (faits.indexOf(iM) < 0) faits.push(iM);
    memo[age].etoiles[iM] = Math.max(memo[age].etoiles[iM] || 0, n); garder();
    for (i = etape * 4; i < etape * 4 + 4; i++) if (faits.indexOf(i) < 0) complet = false;
    // Un paquet de cartes par étape (quatre missions) réussie, une seule fois : paquet.js retient la raison.
    if (complet && (iM === 3 || iM === 7)) { try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(age, 'meteo-' + age + '-etape-' + (etape + 1)) || ''; } catch (e) { adresse = ''; } }
    $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
    $('bravo').setAttribute('data-n', n);
    $('bravoTitre').textContent = typo(dernier ? 'Tu es chef de la station !' : 'Mission réussie !');
    var t = dernier ? (age === '4' ? 'Soleil, pluie, neige, vent, orage et saisons : tu connais tout le ciel.' : 'Instruments, nuages, cycle de l’eau, saisons et bulletin : tu sais lire le ciel.')
      : '« ' + mission.titre + ' »' + (n === 3 && age !== '4' ? ', sans aucune erreur !' : ' : bien joué !');
    $('bravoTexte').textContent = typo(t); $('suivant').hidden = dernier;
    tableau(null); extra.innerHTML = ''; paysage.removeAttribute('data-cycle'); paysage.classList.remove('crue');
    poser({ t: 'pluie', arc: 1, s: 'printemps' }, true); ecran('bravo'); patience(600); M.enCours = null;
    if (dernier) son.fanfare(); else son.bravo();
    ciel.confettis(window.innerWidth * 0.3, window.innerHeight * 0.5, 50); ciel.confettis(window.innerWidth * 0.7, window.innerHeight * 0.5, 50);
    if (age === '4') dire((dernier ? 'Bravo ! Tu es chef de la station !' : 'Bravo ! Mission réussie !') + (adresse ? ' Tu gagnes un paquet de cartes !' : ''));
    (dernier ? $('versCarte') : $('suivant')).focus({ preventScroll: true });
  }

  /* ───────── boutons ───────── */
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', memo.son ? 'false' : 'true'); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (!memo.son) taire(); else son.clic(); });
  $('redire').addEventListener('click', function () { son.reveil(); dire(!$('bulle').hidden ? $('bulleTexte').textContent : !$('savoir').hidden ? $('savoirTexte').textContent : $('texte').textContent); });
  $('maison').addEventListener('click', function () { son.clic(); versCarte(); });
  $('changer').addEventListener('click', function () { if (tropTot()) return; son.clic(); versAccueil(); });
  $('refaire').addEventListener('click', function () { if (tropTot()) return; son.clic(); lancer(iM); });
  $('versCarte').addEventListener('click', function () { if (tropTot()) return; son.clic(); versCarte(); });
  $('suivant').addEventListener('click', function () { if (tropTot()) return; son.clic(); if (iM + 1 < M[age].length) lancer(iM + 1); else versCarte(); });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { if (tropTot()) return; age = b.getAttribute('data-age'); document.body.setAttribute('data-age', age); son.reveil(); son.clic(); versCarte(); });
  });
  document.querySelector('[data-v="4"]').innerHTML = '<svg viewBox="-120 -340 280 350" class="p-parapluie p-bottes p-cire" aria-hidden="true">' + D.lou() + '</svg>';
  document.querySelector('[data-v="7"]').innerHTML = D.ic('thermo') + D.ic('girouette') + D.ic('pluvio');
  window.addEventListener('pagehide', taire);
  document.addEventListener('gesturestart', function (e) { e.preventDefault(); });      // pas de zoom au pincement (anciens Safari)
  document.addEventListener('visibilitychange', function () {
    if (document.hidden) { taire(); clearTimeout(orageT); son.pause(); } else { son.reprise(); appliquer(true); ciel.marche(); }
  });
  // retour arrière du navigateur : la page ressort du cache telle qu'elle était, on relance ce qui tournait
  window.addEventListener('pageshow', function (e) { if (e.persisted) { appliquer(true); ciel.marche(); mesurer(); } });
  if (window.speechSynthesis) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) {} }
  majSon(); versAccueil();
})();
