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
  var memo = { son: true, 4: { faits: [], etoiles: {} }, 7: { faits: [], etoiles: {} }, 9: { faits: [], etoiles: {} } };
  function relire(lu) {
    if (!lu || typeof lu !== 'object') return;
    if (lu.son === false) memo.son = false;
    ['4', '7', '9'].forEach(function (a) {
      var p = lu[a], nb = M[a].length, n;
      if (!p || typeof p !== 'object') return;
      if (Array.isArray(p.faits)) p.faits.forEach(function (i) { if (typeof i === 'number' && i % 1 === 0 && i >= 0 && i < nb && memo[a].faits.indexOf(i) < 0) memo[a].faits.push(i); });
      if (p.etoiles && typeof p.etoiles === 'object') memo[a].faits.forEach(function (i) { n = p.etoiles[i]; if (typeof n === 'number' && n >= 1) memo[a].etoiles[i] = Math.min(3, Math.floor(n)); });
    });
  }
  try { relire(JSON.parse(localStorage.getItem('meteo-progres') || 'null')); } catch (e) {}
  function garder() { try { localStorage.setItem('meteo-progres', JSON.stringify(memo)); } catch (e) {} }

  var serie = '4', iS = 0, iM = 0, iK = 0, mission = null, manches = [], manche = null, erreurs = 0, resolu = false, apres = null, minuteries = [], comptes = [];
  function plusTard(fn, ms) { var t = setTimeout(fn, ms); minuteries.push(t); return t; }
  function oublier() { minuteries.forEach(clearTimeout); minuteries = []; comptes.forEach(clearTimeout); comptes = []; }
  // Un enfant tape souvent deux fois : pendant un court instant après l'arrivée d'un nouvel écran, ses boutons n'écoutent pas encore,
  // pour que le second toucher ne réponde pas à la question suivante ou ne saute pas ce qu'il y a à lire.
  var sourd = 0;
  function patience(ms) { sourd = Date.now() + ms; }
  function tropTot() { return Date.now() < sourd; }

  /* ───────── les six étapes (annees.js) ; le niveau qui suit l'enfant (joueurs.js) choisit la première ───────── */
  // marche : 0 (l'étoile) à 5. Jusqu'à 1, tout se touche et tout est dit ; à 2, l'enfant lit les phrases courtes et la voix aide encore.
  var ETAPES = M.ETAPES, JR = window.Joueurs, marche = 0;
  function petit() { return marche < 2; }
  function ecoute() { return marche < 3; }
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function fait(x) { return memo[x[0]].faits.indexOf(x[1]) >= 0; }
  function finie(e) { return ETAPES[e].l.every(fait); }
  function choisirMarche(porte) {
    var c = joueur() ? JR.difficulte() : porte === '4' ? 5 : 7.5, e = c < 6 ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5;
    while (e < 5 && finie(e)) e++; return e;
  }
  function nomEtape(e) { return e ? 'Étape ' + e : 'Étape étoile, pour la maternelle'; }
  function majEtapes() {
    $('marches').innerHTML = ETAPES.map(function (x, e) { return '<button type="button" class="marche' + (finie(e) ? ' faite' : '') + (e === marche ? ' ici' : '') + '" data-e="' + e + '" aria-pressed="' + (e === marche) + '" aria-label="' + nomEtape(e) + '">' + (e || '★') + '</button>'; }).join('');
  }

  /* ───────── le hasard : d'une partie à l'autre, ni les mêmes mesures ni les réponses à la même place ───────── */
  function melanger(t) { t = t.slice(); for (var i = t.length - 1, j, x; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  var deja = {};     // la variante jouée la dernière fois, manche par manche : on en change
  function tirer(mi) {
    var liste = mi.manches.slice(), iv = -1;
    (mi.permute || []).forEach(function (g) { var m = melanger(g.map(function (i) { return mi.manches[i]; })); g.forEach(function (i, k) { liste[i] = m[k]; }); });
    return liste.map(function (base, k) {
      var m = {}, c, v, cle = serie + '/' + mi.id + '/' + mi.manches.indexOf(base), n = base.var ? base.var.length : 0;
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
  // La voix : seulement si l'appareil sait parler la langue du jeu. (Une voix étrangère lisant du français, c'est pire que le silence.)
  // Tant que la liste des voix n'est pas arrivée (elle arrive souvent après coup), on laisse le navigateur choisir d'après la langue.
  var LG = window.Langues && Langues.active ? Langues.langue : 'fr', PAYS = LG === 'en' ? /^en[-_]GB/i : /^fr[-_]FR/i, voix = null, parle = !!(window.speechSynthesis && window.SpeechSynthesisUtterance);
  function choisirVoix() {
    try {
      var toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === LG; });
      voix = v.filter(function (x) { return PAYS.test(x.lang) && x.localService; })[0] || v.filter(function (x) { return PAYS.test(x.lang); })[0] || v[0] || null;
      parle = !!voix || !toutes.length;
    } catch (e) { parle = false; }
    var r = $('redire'); if (r) r.hidden = !parle || !aRedire();
  }
  var ditCarte = '';                                  // à 4 ans, la carte et le bravo se réécoutent aussi
  function aRedire() { var e = document.body.getAttribute('data-ecran'); return e === 'jeu' || ecoute() && (e === 'carte' || e === 'bravo'); }
  function dire(texte) {
    if (!memo.son || !parle || !texte) return;
    try {
      speechSynthesis.cancel();
      var t = texte.replace(/[\u00a0\u202f]/g, ' ');      // les signes et les unités en toutes lettres ; dans une autre langue, son fichier de textes s'en charge (prononcer)
      if (LG === 'fr') t = t.replace(/−\s?/g, 'moins ').replace(/÷/g, 'divisé par').replace(/ ?\((°C|mm|hPa)\)/g, '').replace(/°C/g, 'degrés').replace(/(\d) mm(?![\wÀ-ÿ])/g, '$1 millimètres').replace(/(\d) km\/h/g, '$1 kilomètres à l’heure').replace(/km\/h/g, 'kilomètres à l’heure').replace(/(\d) km(?![\wÀ-ÿ])/g, '$1 kilomètres').replace(/hPa/g, 'hectopascals');
      var u = new SpeechSynthesisUtterance(t);
      u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ if (voix) u.voice = voix; u.rate = 0.92; speechSynthesis.speak(u);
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
    $('redire').hidden = !parle || !aRedire();
    if (nom !== 'jeu') { $('tableau').hidden = true; $('bulle').hidden = true; ranger(); compteActif = false; }
    mesurer();
  }
  // Ce qu'une manche a pu ajouter au paysage : le cycle de l'eau, l'arc à colorier, la cible d'un glisser.
  function ranger() {
    extra.innerHTML = ''; paysage.removeAttribute('data-cycle'); paysage.removeAttribute('data-peins'); paysage.removeAttribute('data-vise'); paysage.classList.remove('crue');
    Array.prototype.forEach.call(paysage.querySelectorAll('.arc .bande'), function (b) { b.setAttribute('class', 'bande'); });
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
    var ol = $('missions'), liste = ETAPES[marche].l, prochain = 0; while (prochain < liste.length && fait(liste[prochain])) prochain++;
    majEtapes();
    ol.innerHTML = '';
    liste.forEach(function (x, i) {
      var mi = M[x[0]][x[1]], ok = fait(x), li = el('li'), b = el('button', ok ? 'fait' : i === prochain ? 'ici' : ''), n = memo[x[0]].etoiles[x[1]] || 0;
      b.type = 'button'; b.setAttribute('data-m', i);
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + mi.titre + (ok ? ' (réussie)' : ''));
      b.innerHTML = '<span class="no">' + (i + 1) + '</span>' + D.ic(mi.icone) + '<b>' + mi.titre + '</b><span class="et" aria-hidden="true">' + (ok ? '★★★'.slice(0, n || 1) + '<i>' + '★★★'.slice(n || 1) + '</i>' : '') + '</span>';
      b.addEventListener('click', function () { if (tropTot()) return; son.clic(); lancer(i); });
      li.appendChild(b); ol.appendChild(li);
    });
    ecran('carte'); patience(350);
    var ici = ol.querySelector('.ici') || ol.querySelector('button'); if (ici) ici.focus({ preventScroll: true });
    if (ecoute()) dire(ditCarte = ol.querySelector('.ici') ? 'Touche la mission qui brille !' : 'Choisis une mission !');
  }
  function lancer(i) { var x = ETAPES[marche].l[i]; iM = i; serie = String(x[0]); iS = x[1]; mission = M[serie][iS]; manches = tirer(mission); iK = 0; erreurs = 0; ecran('jeu'); jouer(); }

  /* ───────── une manche ───────── */
  function consigne(texte) { $('texte').textContent = typo(texte); if (ecoute()) dire(texte); }
  function bulle(texte) {
    var b = $('bulle'); $('bulleTexte').textContent = typo(texte); b.hidden = false; b.classList.remove('pop'); void b.offsetWidth; b.classList.add('pop');
    if (ecoute()) dire(texte);
  }
  function rater(texte, bouton) {
    erreurs++; son.doux(); if (bouton) { bouton.classList.add('non'); bouton.disabled = true; }
    bulle(texte);
  }
  function montrerSavoir(texte, suite) {
    $('bulle').hidden = true; $('options').hidden = true; $('savoir').hidden = false; $('savoirTexte').innerHTML = typo(texte); apres = suite;
    patience(600); mesurer(); $('continuer').focus({ preventScroll: true });
  }
  var SUITE = ' Touche la flèche pour continuer.';
  function reussir() {
    if (resolu) return; resolu = true; oublier(); son.juste(); if (manche.ap) changer(manche.ap);
    louSaute(); ciel.confettis(window.innerWidth / 2, window.innerHeight * 0.55, 26);
    montrerSavoir(manche.savoir || 'Bravo !', suivante); if (ecoute()) dire((manche.savoir || 'Bravo !') + SUITE);
  }
  function suivante() { iK++; if (iK < manches.length) jouer(); else finMission(); }
  appui($('continuer'), function () { if (tropTot()) return; son.clic(); var s = apres; apres = null; if (s) s(); });

  function bouton(o, m) {
    var dessin = !m.texte && D.ic(o), b = el('button', 'opt ' + (dessin ? 'image' : 'texte'));
    b.type = 'button'; b.setAttribute('data-o', o);
    if (dessin) { b.innerHTML = dessin + '<span class="nom">' + (M.OPT[o] || o) + '</span>'; b.setAttribute('aria-label', M.OPT[o] || o); }
    else b.textContent = typo(m.texte ? M.OPT[o] : o);
    return b;
  }
  function tableau(t) {
    var T = $('tableau'); compteActif = false;
    T.classList.remove('antenne');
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
    ranger();
    document.body.setAttribute('data-type', m.type);
    poser(m.sc); tableau(m.tab);
    $('pas').innerHTML = manches.map(function (x, k) { return '<li class="' + (k < iK ? 'fait' : k === iK ? 'ici' : '') + '"></li>'; }).join('');
    consigne(m.q);
    ({ choix: mChoix, multi: mMulti, regle: mRegle, peins: mPeins, ordre: mOrdre, orbite: mOrbite, carte: mCarte, cycle: mCycle, info: mInfo, linge: G.linge, calendrier: G.calendrier, tours: G.tours, ombre: G.ombre, souffle: G.souffle, ballon: G.ballon, radar: G.radar })[m.type](m, O);
    mesurer();
  }

  // Faire glisser un bouton du pupitre vers le paysage ou le schéma (un habit vers Lou, un pictogramme vers l'île), au doigt ou à la souris.
  // Le simple toucher marche toujours : le glisser est un geste en plus, jamais une obligation.
  function glissable(b, sous, deposer) {
    var d = null, bouge = false, vise = null;
    function viser(c) { if (c === vise) return; if (vise && vise !== lou) vise.classList.remove('survol'); vise = c; if (c && c !== lou) c.classList.add('survol'); if (c === lou) paysage.setAttribute('data-vise', '1'); else paysage.removeAttribute('data-vise'); }
    b.classList.add('glisse');
    b.addEventListener('pointerdown', function (e) {
      if (d || resolu || b.disabled || (e.button && e.button !== 0)) return;
      d = { x: e.clientX, y: e.clientY, id: e.pointerId }; bouge = false; try { b.setPointerCapture(e.pointerId); } catch (z) {}
    });
    b.addEventListener('pointermove', function (e) {
      if (!d || e.pointerId !== d.id) return; var dx = e.clientX - d.x, dy = e.clientY - d.y;
      if (!bouge && dx * dx + dy * dy > 196) { bouge = true; b.classList.add('porte'); }
      if (bouge) { b.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.86)'; viser(sous(e.clientX, e.clientY)); }
    });
    function fin(e) {
      if (!d || e.pointerId !== d.id) return; d = null; if (!bouge) return;
      b.classList.remove('porte'); b.style.transform = ''; b.glisse = Date.now(); viser(null);     // le « click » qui suit un glisser ne compte pas
      var c = e.type === 'pointerup' && !resolu ? sous(e.clientX, e.clientY) : null; if (c) deposer(c);
    }
    b.addEventListener('pointerup', fin); b.addEventListener('pointercancel', fin);
  }
  // Un bouton qui répond dès que le doigt se relève, sans attendre le « click ». Après un glisser lâché en plein élan, le navigateur
  // avale en effet le clic du toucher suivant (il croit qu'on arrête un défilement) : « À l'antenne ! » restait alors sans réponse.
  // Le « click » reste écouté pour la souris, le clavier et les lecteurs d'écran ; celui qui double un toucher déjà compté est ignoré.
  function appui(b, fn) {
    var d = null, agi = 0;
    b.addEventListener('pointerdown', function (e) { d = e.pointerType === 'mouse' ? null : { x: e.clientX, y: e.clientY, id: e.pointerId }; });
    b.addEventListener('pointercancel', function () { d = null; });
    b.addEventListener('pointerup', function (e) {
      var a = d, r; d = null; if (!a || a.id !== e.pointerId) return;
      r = b.getBoundingClientRect(); if (Math.abs(e.clientX - a.x) > 14 || Math.abs(e.clientY - a.y) > 14 || e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom) return;
      agi = Date.now(); fn();
    });
    b.addEventListener('click', function () { if (Date.now() - agi > 700 && !vientDeGlisser(b)) fn(); });
  }
  function vientDeGlisser(b) { return b.glisse && Date.now() - b.glisse < 500; }
  function surLou(x, y) { var r = lou.getBoundingClientRect(); return x > r.left - 34 && x < r.right + 34 && y > r.top - 34 && y < r.bottom + 20 ? lou : null; }
  function surZone(x, y) {
    var t = document.elementsFromPoint ? document.elementsFromPoint(x, y) : [], i, z;
    for (i = 0; i < t.length; i++) { z = t[i].closest && t[i].closest('#tableau .zone'); if (z) return z; }
    return null;
  }

  // Les jeux où l'on agit sont dans gestes.js ; voici ce que le moteur leur prête.
  var G = window.GestesMeteo({ el: el, appui: appui, son: son, bulle: bulle, rater: function (t) { rater(t); }, reussir: reussir, plusTard: plusTard, changer: changer, tropTot: tropTot, ecoute: ecoute, dire: dire, consigne: consigne,
    fini: function () { return resolu; }, cache: function () { $('bulle').hidden = true; },
    aideTemps: function (o) { return M.AIDE_TEMPS[o]; },
    tableau: function (html, cle) { var T = $('tableau'); T.hidden = false; T.setAttribute('data-k', cle); T.innerHTML = html; return T; } });

  // Une seule bonne réponse. À 4 ans, une mauvaise carte du temps montre quand même ce qu'elle fait, deux secondes.
  function mChoix(m, O) {
    O.className = m.options.length > 4 ? 'serre' : '';
    m.options.forEach(function (o) {
      var b = bouton(o, m);
      appui(b, function () {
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
      function essayer() {
        if (resolu || b.disabled || tropTot()) return;
        if (m.bons.indexOf(o) < 0) { rater((m.aides && m.aides[o]) || m.aide || 'Essaie encore.', b); return; }
        b.classList.add('oui'); b.disabled = true; reste--; $('bulle').hidden = true;
        if (m.genre === 'habit') { scene.h.push(o); appliquer(); son.pop(); louSaute(); } else changer({ t: o });
        if (!reste) plusTard(reussir, m.genre === 'habit' ? 500 : 900);
      }
      appui(b, essayer);
      if (m.genre === 'habit') glissable(b, surLou, essayer);
      O.appendChild(b);
    });
  }
  // Régler un thermomètre : en le faisant glisser, avec les boutons ou au clavier.
  //   cible          : une température exacte, puis « Valider » (7 ans)
  //   sous / dessus  : il suffit d'y arriver (le grand froid et la chaleur à 4 ans ; le bocal de glace, d'eau et de vapeur à 7 ans).
  //                    Le liquide suit alors le mouvement du doigt, d'où qu'il parte : un simple toucher ne le fait pas sauter, sinon taper partout gagne.
  function mRegle(m, O) {
    var bocal = m.tab.k === 'bocal', petit = !!m.tab.petit, libre = m.cible == null, v = m.tab.v, T = $('tableau'), sv = T.firstChild;
    var MIN = -20, MAX = bocal ? 120 : 40, CRAN = bocal ? 5 : 1, haut = bocal ? 432 : 480, climat = '', attente = 0, tient = null, ecart = 0, depart = 0, bouge = false;
    function bon(z) { return libre ? (m.sous == null || z <= m.sous) && (m.dessus == null || z >= m.dessus) : z === m.cible; }
    function peindre() {
      if (bocal) D.tab.reglerBocal(T, v); else D.tab.reglerThermo(T, v, petit);
      sv.setAttribute('aria-valuenow', v); sv.setAttribute('aria-valuetext', (v < 0 ? 'moins ' + (-v) : v) + ' degrés');
      if (bocal) return;
      if (!petit) { if (!!scene.gel !== (v <= 0)) changer({ gel: v <= 0 ? 1 : 0 }); return; }
      var c = v <= 0 ? 'froid' : v >= 22 ? 'chaud' : 'doux';        // à 4 ans, tout le paysage suit le thermomètre
      if (c !== climat) { climat = c; changer({ gel: c === 'froid' ? 1 : 0, t: c === 'froid' ? 'neige' : c === 'chaud' ? 'soleil' : 'nuages', s: c === 'froid' ? 'hiver' : c === 'chaud' ? 'ete' : 'printemps' }); }
    }
    function regler(z) {
      if (resolu) return; z = Math.max(MIN, Math.min(MAX, Math.round(z / CRAN) * CRAN)); if (z === v) return;
      var avant = v; v = z; son.tic(); peindre(); if (!libre) return;
      clearTimeout(attente);
      if (bon(v)) { $('bulle').hidden = true; attente = plusTard(function () { if (bon(v)) reussir(); }, 800); }
      else if (m.sous != null && m.dessus != null && v > m.sous && avant <= m.sous) rater(m.aide);
    }
    climat = petit ? (v <= 0 ? 'froid' : v >= 22 ? 'chaud' : 'doux') : '';
    sv.classList.add('reglable'); sv.setAttribute('role', 'slider'); sv.setAttribute('tabindex', '0'); sv.removeAttribute('aria-hidden');
    sv.setAttribute('aria-label', 'Le thermomètre : fais-le glisser vers le haut ou vers le bas'); sv.setAttribute('aria-orientation', 'vertical'); sv.setAttribute('aria-valuemin', MIN); sv.setAttribute('aria-valuemax', MAX);
    function lire(e) { var r = sv.getBoundingClientRect(), y = (e.clientY - r.top) / r.height * haut; return bocal ? D.tab.lireBocal(y) : D.tab.lireThermo(y); }
    sv.addEventListener('pointerdown', function (e) {
      if (resolu || tropTot() || tient !== null || (e.button && e.button !== 0)) return;
      tient = e.pointerId; try { sv.setPointerCapture(e.pointerId); } catch (z) {} son.reveil();
      ecart = libre ? v - lire(e) : 0; depart = e.clientY; bouge = false; if (!libre) regler(lire(e));
    });
    sv.addEventListener('pointermove', function (e) { if (tient !== e.pointerId) return; if (Math.abs(e.clientY - depart) > 6) bouge = true; if (bouge || !libre) regler(lire(e) + ecart); });
    function lache(e) { if (tient === e.pointerId) tient = null; }
    sv.addEventListener('pointerup', function (e) { if (tient === e.pointerId && libre && !bouge && !resolu) bulle('Garde ton doigt posé, et fais-le glisser vers le haut ou vers le bas.'); lache(e); });
    sv.addEventListener('pointercancel', lache);
    sv.addEventListener('keydown', function (e) { var d = { ArrowUp: 1, ArrowRight: 1, ArrowDown: -1, ArrowLeft: -1, PageUp: 5, PageDown: -5 }[e.key]; if (d) { e.preventDefault(); regler(v + d * CRAN); } });
    O.className = 'regle';
    (petit ? [[-5, 'froid', 'Plus froid'], [5, 'soleil', 'Plus chaud']] : bocal ? [[-20, '−20'], [-5, '−5'], [5, '+5'], [20, '+20']] : [[-5, '−5'], [-1, '−1'], [1, '+1'], [5, '+5']]).forEach(function (p) {
      var b = el('button', 'opt ' + (petit ? 'image' : 'pas') + (p[0] < 0 ? ' froid' : ' chaud'), petit ? D.ic(p[1]) + '<span class="nom">' + p[2].toLowerCase() + '</span>' : p[1]); b.type = 'button'; b.setAttribute('data-pas', p[0]);
      b.setAttribute('aria-label', petit ? p[2] : (p[0] < 0 ? 'Baisser de ' : 'Monter de ') + Math.abs(p[0]) + (Math.abs(p[0]) > 1 ? ' degrés' : ' degré'));
      appui(b, function () { if (resolu || tropTot()) return; regler(v + p[0]); });
      O.appendChild(b);
    });
    if (libre) return;
    var ok = el('button', 'opt valider', '<span class="mot">Valider</span><span class="pic">✓</span>'); ok.type = 'button'; ok.id = 'valider';
    appui(ok, function () {
      if (resolu || tropTot()) return;
      if (v === m.cible) reussir(); else rater(m.aide + (v > m.cible ? ' Pour l’instant, le liquide est trop haut.' : ' Pour l’instant, le liquide est trop bas.'));
    });
    O.appendChild(ok);
  }
  // Colorier l'arc-en-ciel, de la bande du haut à celle du bas : la bande à peindre montre sa couleur, on touche le même pot.
  function mPeins(m, O) {
    var bandes = paysage.querySelectorAll('.arc .bande'), k = 0;
    function viser() { Array.prototype.forEach.call(bandes, function (b, i) { b.setAttribute('class', 'bande' + (i < k ? '' : i === k ? ' vise' : ' vide')); }); }
    paysage.setAttribute('data-peins', '1'); O.className = 'serre pots';
    melanger(M.ARC).forEach(function (c) {
      var b = el('button', 'opt pot', '<span class="tache" style="background:' + c[2] + '"></span><span class="nom">' + c[0] + '</span>'); b.type = 'button'; b.setAttribute('data-o', c[0]); b.setAttribute('aria-label', c[0]);
      appui(b, function () {
        if (resolu || b.disabled || tropTot()) return;
        if (c !== M.ARC[k]) { erreurs++; son.doux(); b.classList.remove('hesite'); void b.offsetWidth; b.classList.add('hesite'); bulle('Ça, c’est ' + c[1] + '. La bande à colorier est d’une autre couleur : regarde-la bien, puis cherche la même.'); return; }
        b.disabled = true; b.classList.add('oui'); k++; son.pop(); $('bulle').hidden = true; viser();
        if (k === M.ARC.length) plusTard(reussir, 500); else if (ecoute()) dire(c[0] + ' !');
      });
      O.appendChild(b);
    });
    viser();
  }
  // Toucher les étiquettes dans le bon ordre.
  function mOrdre(m, O) {
    var k = 0; O.className = 'ordre';
    m.options.forEach(function (o) {
      var b = bouton(o, m);
      appui(b, function () {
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
    appui(b, function () { if (tropTot()) return; son.clic(); suivante(); }); O.className = 'seul'; O.appendChild(b); patience(600);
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
    function mettre(z, o) { place[z] = o; poserPicto(z, o); son.pop(); $('bulle').hidden = true; }
    m.palette.forEach(function (o) {
      var b = bouton(o, m);
      appui(b, function () {
        if (resolu || tropTot() || vientDeGlisser(b)) return; son.clic(); choisi = o; $('bulle').hidden = true;
        Array.prototype.forEach.call(O.querySelectorAll('.image'), function (x) { x.classList.toggle('choisi', x === b); x.setAttribute('aria-pressed', x === b ? 'true' : 'false'); });
      });
      glissable(b, surZone, function (g) { mettre(g.getAttribute('data-z'), o); });
      O.appendChild(b);
    });
    Array.prototype.forEach.call(T.querySelectorAll('.zone'), function (g) {
      var z = g.getAttribute('data-z');
      function touche() {
        if (resolu || tropTot()) return;
        if (place[z] && (!choisi || place[z] === choisi)) { delete place[z]; poserPicto(z, null); son.clic(); return; }
        if (!choisi) { bulle('Choisis d’abord un pictogramme en bas, puis touche une région de l’île. Tu peux aussi le faire glisser jusqu’à l’île.'); return; }
        mettre(z, choisi);
      }
      appui(g, touche);
      g.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); touche(); } });
    });
    var ok = el('button', 'opt valider', m.libre ? D.ic('micro') + '<span class="mot">À l’antenne !</span>' : '<span class="mot">Présenter</span><span class="pic">✓</span>'); ok.type = 'button'; ok.id = 'valider';
    appui(ok, function () {
      if (resolu || tropTot()) return;
      var z, manque = [], faux = [], trop = [];
      if (m.libre) {            // son propre bulletin : il suffit que les quatre côtés de l'île aient leur temps, puis Lou le présente
        ['nord', 'ouest', 'est', 'sud'].forEach(function (c) { if (!place[c]) manque.push(M.LA[c]); });
        if (manque.length) { rater('Ton bulletin n’est pas complet. Il manque encore le temps ' + manque.join(manque.length > 2 ? ', ' : ' et ').replace(/, ([^,]*)$/, ' et $1') + '.'); return; }
        m.savoir = 'Bonjour ! Voici la météo de demain. ' + ['nord', 'ouest', 'est', 'sud', 'centre'].filter(function (c) { return place[c]; }).map(function (c) { return M.LA[c].charAt(0).toUpperCase() + M.LA[c].slice(1) + ', ' + M.DU[place[c]] + '.'; }).join(' ') + ' Bonne journée !';
        scene.h = ['micro']; appliquer(true); T.classList.add('antenne'); reussir(); if (!ecoute()) dire(m.savoir); return;
      }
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
  var ce = 0, cn = 0, cPause = false, CY = [];      // CY : les étapes à suivre (les cinq du cycle à 7 ans, trois gestes à 4 ans)
  var VAP = [[120, 170, 300], [220, 265, 285], [320, 360, 305]], TRAJET = [[560, 190, 1], [760, 150, 1.12], [938, 128, 1.3]];
  function mCycle(m, O) {
    CY = M[m.etapes || 'CYCLE']; extra.innerHTML = D.cycle(); ce = 0; O.className = 'seul frise';
    O.innerHTML = '<ol id="frise">' + CY.map(function (e, k) { return '<li data-k="' + k + '"><span>' + (k + 1) + '</span>' + (e.nom ? '<b>?</b>' : D.ic(e.ic)) + '</li>'; }).join('') + '</ol>';
    if (!CY[CY.length - 1].nom) $('cBouees').style.display = 'none';
    cycleEtape();
  }
  function cycleEtape() {
    var e = CY[ce]; cn = 0; cPause = false; paysage.setAttribute('data-cycle', ce); consigne(e.q);
    Array.prototype.forEach.call(document.querySelectorAll('#frise li'), function (li, k) { li.className = k < ce ? 'fait' : k === ce ? 'ici' : ''; if (k < ce && CY[k].nom) li.querySelector('b').textContent = CY[k].nom; });
    $('options').hidden = false; $('savoir').hidden = true; mesurer();
  }
  function cycleFin() {
    var e = CY[ce]; cPause = true; son.juste();
    plusTard(function () {
      // la flèche reste quand le nuage s'en va : « Condensation » nomme ce qui se passe là, au-dessus de la mer, pas le nuage parti vers la montagne
      if (e.geste === 'refroidit') $('cEtiq').insertAdjacentHTML('beforeend', '<g class="monte"><path d="M150 500 Q170 400 262 366"/><path d="M262 366 l-24 -4 M262 366 l-14 20"/></g>');
      if (e.etiq) $('cEtiq').insertAdjacentHTML('beforeend', '<text class="etiq" x="' + e.etiq[0] + '" y="' + e.etiq[1] + '">' + e.nom + '</text>');
      Array.prototype.forEach.call(document.querySelectorAll('#frise li'), function (li, k) { if (k === ce) li.className = 'fait'; });
      montrerSavoir((e.nom ? '<b>' + e.nom + '.</b> ' : '') + e.savoir, function () { if (ce < CY.length - 1) { ce++; cycleEtape(); } else suivante(); });
      if (ecoute()) dire(e.savoir + SUITE);
    }, calme ? 200 : 1100);
  }
  function condenser() {
    var N = $('cNuage');
    Array.prototype.forEach.call(document.querySelectorAll('.vapeur'), function (v) { v.style.transform = 'translate(360px,250px)'; v.classList.add('fond'); });
    N.style.transform = 'translate(360px,250px) scale(.9)'; N.style.opacity = 1; N.classList.add('la'); cycleFin();
  }
  function cycleTouche(c, cible) {
    if (cPause || tropTot() || !manche || manche.type !== 'cycle' || document.body.getAttribute('data-ecran') !== 'jeu') return;
    var e = CY[ce], g, k, N = $('cNuage'), G = $('cGoutte');
    if (c !== e.cible) { rater(e.aide); return; }
    $('bulle').hidden = true;
    if (e.geste === 'chauffe') {
      k = cn++; $('cVapeurs').insertAdjacentHTML('beforeend', D.vapeur(VAP[k][0])); g = $('cVapeurs').lastChild; son.bulle();
      void g.getBoundingClientRect(); g.style.transform = 'translate(' + VAP[k][1] + 'px,' + VAP[k][2] + 'px)';
      if (cn === e.n) { if (e.auto) { cPause = true; plusTard(function () { Array.prototype.forEach.call(document.querySelectorAll('.vapeur'), function (v) { v.classList.add('froid'); }); plusTard(condenser, 700); }, calme ? 300 : 2300); } else cycleFin(); }
    } else if (e.geste === 'refroidit') {
      g = cible.closest('.vapeur'); if (!g || g.classList.contains('froid')) return;
      g.classList.add('froid'); son.pop(); cn++;
      if (cn === e.n) { cPause = true; plusTard(condenser, 500); }
    } else if (e.geste === 'pousse') {
      k = cn++; son.vent(); N.style.transform = 'translate(' + TRAJET[k][0] + 'px,' + TRAJET[k][1] + 'px) scale(' + TRAJET[k][2] + ')'; N.setAttribute('data-gris', cn);
      if (cn === e.n) cycleFin();
    } else if (e.geste === 'pleut') {
      N.classList.add('pleut'); paysage.classList.add('crue'); son.pluie();
      cycleFin();
    } else {
      g = cible.closest('.bouee'); k = +g.getAttribute('data-k');
      if (g.classList.contains('prise')) return;
      if (k !== cn) { rater(e.aide); return; }
      g.classList.add('prise'); son.pop(); cn++;
      G.style.opacity = 1; G.style.transform = 'translate(' + (D.BOUEES[k][0] - 938) + 'px,' + (D.BOUEES[k][1] - 468) + 'px)';
      if (cn === e.n) { cPause = true; plusTard(function () { G.style.transform = 'translate(' + (360 - 938) + 'px,' + (668 - 468) + 'px)'; son.pluie(); cycleFin(); }, 700); }
    }
  }
  paysage.addEventListener('click', function (ev) { var t = ev.target.closest ? ev.target.closest('[data-c]') : null; if (t) cycleTouche(t.getAttribute('data-c'), ev.target); });

  /* ───────── fin de mission ───────── */
  var suite = '';                                       // ce que fait « Suivant » après la fête : la mission d'après, ou l'étape d'après
  function finMission() {
    var faits = memo[serie].faits, n = petit() || erreurs === 0 ? 3 : erreurs <= 2 ? 2 : 1, dernier = iM === ETAPES[marche].l.length - 1, adresse = '', fin;
    if (faits.indexOf(iS) < 0) { if (joueur()) JR.resultat(erreurs <= 2); faits.push(iS); }
    memo[serie].etoiles[iS] = Math.max(memo[serie].etoiles[iS] || 0, n); garder();
    fin = finie(marche); suite = !dernier ? 'mission' : fin && marche < 5 ? 'etape' : '';
    // Un paquet de cartes par étape finie, une seule fois : paquet.js retient la raison.
    if (fin) { try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(petit() ? '4' : '7', 'meteo-etape-' + marche) || ''; } catch (e) { adresse = ''; } }
    fin = fin && (dernier || !!adresse);
    $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
    $('bravo').setAttribute('data-n', n);
    $('bravoTitre').textContent = typo(fin ? 'L’étape est finie !' : 'Mission réussie !');
    $('bravoTexte').textContent = typo(fin ? ETAPES[marche].fin : '« ' + mission.titre + ' »' + (n === 3 && !petit() ? ', sans aucune erreur !' : ' : bien joué !'));
    $('suivant').hidden = !suite; $('suivant').setAttribute('aria-label', suite === 'etape' ? 'Étape suivante' : 'Mission suivante');
    tableau(null); ranger();
    poser({ t: 'pluie', arc: 1, s: 'printemps' }, true); ecran('bravo'); patience(600); M.enCours = null;
    if (fin) son.fanfare(); else son.bravo();
    ciel.confettis(window.innerWidth * 0.3, window.innerHeight * 0.5, 50); ciel.confettis(window.innerWidth * 0.7, window.innerHeight * 0.5, 50);
    if (ecoute()) dire(ditCarte = (fin ? 'L’étape est finie ! ' + ETAPES[marche].fin : 'Bravo ! Mission réussie !') + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + (suite ? SUITE : ''));
    (suite ? $('suivant') : $('versCarte')).focus({ preventScroll: true });
  }

  /* ───────── boutons ───────── */
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', memo.son ? 'false' : 'true'); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (!memo.son) taire(); else son.clic(); });
  $('redire').addEventListener('click', function () { son.reveil(); dire(document.body.getAttribute('data-ecran') !== 'jeu' ? ditCarte : !$('bulle').hidden ? $('bulleTexte').textContent : !$('savoir').hidden ? $('savoirTexte').textContent : $('texte').textContent); });
  $('maison').addEventListener('click', function () { son.clic(); versCarte(); });
  $('changer').addEventListener('click', function () { if (tropTot()) return; son.clic(); versAccueil(); });
  $('refaire').addEventListener('click', function () { if (tropTot()) return; son.clic(); lancer(iM); });
  $('versCarte').addEventListener('click', function () { if (tropTot()) return; son.clic(); versCarte(); });
  $('suivant').addEventListener('click', function () { if (tropTot()) return; son.clic(); if (suite === 'mission') lancer(iM + 1); else if (suite === 'etape') entrer(marche + 1); else versCarte(); });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { if (tropTot()) return; son.reveil(); son.clic(); entrer(choisirMarche(b.getAttribute('data-age'))); });
  });
  function entrer(e) { marche = e; document.body.setAttribute('data-age', petit() ? '4' : '7'); document.body.setAttribute('data-marche', e); versCarte(); }
  $('marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (!b || tropTot()) return; son.reveil(); son.clic(); entrer(+b.getAttribute('data-e')); });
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
