// J'apprends à dessiner : le déroulement (accueil, leçons, feuille libre, galerie), le doigt sur la feuille, les sons, la mémoire.
(function () {
  'use strict';
  var T = window.Trait, P = window.Peinture, LE = window.Lecons, D = window.Dessins, ENCRE = P.ENCRE;
  function $(s) { return document.getElementById(s); }
  function typo(s) { return String(s).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function html(s) { return typo(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');

  /* ───────────── mémoire : tout reste sur l'appareil ───────────── */
  var CLE = 'atelier-du-peintre-1', CLED = 'atelier-du-peintre-dessins-', CLEF = 'atelier-du-peintre-feuille', MAXI = 40;
  var mem = { son: true, faits: { 4: {}, 7: {}, 9: {} } }, tiroir = { 4: null, 7: null, 9: null };
  function lire(cle) { try { return JSON.parse(localStorage.getItem(cle) || 'null'); } catch (e) { return null; } }
  function ecrire(cle, v) { try { localStorage.setItem(cle, JSON.stringify(v)); return true; } catch (e) { return false; } }
  (function () {                         // une sauvegarde abîmée ne garde que ce qui est lisible
    var l = lire(CLE); if (!l || typeof l !== 'object') return; mem.son = l.son !== false;
    [4, 7, 9].forEach(function (a) { var f = l.faits && l.faits[a]; if (f && typeof f === 'object') LE[a].forEach(function (x) { if (f[x.id]) mem.faits[a][x.id] = 1; }); });
  })();
  function noter() { ecrire(CLE, mem); }
  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function faites(a) { return LE[a].filter(function (l) { return !l.voir && !l.trois && mem.faits[a][l.id]; }).length; }
  function finie(a) { return faites(a) === LE[a].filter(function (l) { return !l.voir && !l.trois; }).length; }      // les leçons de voir.js et de trois.js, venues après, ne ferment rien
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && faites(9)) ? 9 : p; }
  // un dessin rangé : { i, l: leçon ou 'libre', d: date, c: couleurs, p: [[étape, rang, [traits]]] } ou { …, f: papier, s: [[outil, couleur, taille, trait]] }
  function deplie(r, age) {
    try {
      if (!r || typeof r !== 'object' || !r.i) return null;
      if (r.l === 'libre') { var s = r.s.map(deplieTrait); return s.length && s.every(Boolean) ? { rang: r, libre: true, papier: r.f === 'ardoise' ? 'ardoise' : 'blanc', traits: s } : null; }
      var L = LE.trouve(age, r.l); if (!L || !Array.isArray(r.p) || !r.p.length) return null;
      var liste = r.p.map(function (q) { var s = q[2].map(function (x) { return T.sort(x); }); if (!L.etapes[q[0]] || s.some(function (x) { return !x; })) throw 0; return { e: q[0], j: q[1], s: s }; }), choix = {};
      Object.keys(L.teintes || {}).forEach(function (k) { var v = r.c && r.c[k]; choix[k] = L.teintes[k][v] ? +v : 0; });
      return { rang: r, lecon: L, J: P.refaire(L, liste), choix: choix };
    } catch (e) { return null; }
  }
  function deplieTrait(q) { if (q[0] === 'vide') return { o: 'vide', p: [] }; var p = T.sort(q[3], true); return p && Object.prototype.hasOwnProperty.call(T.OUTILS, q[0]) && /^#[0-9a-f]{6}$/.test(q[1]) && [0, 1, 2].indexOf(q[2]) >= 0 ? { o: q[0], c: q[1], t: q[2], p: p } : null; }
  function dessins(age) {                // relu à chaque fois : un autre onglet a pu en ajouter ; ce qui n'a pas pu être rangé reste visible ici
    var l = lire(CLED + age), r = Array.isArray(l) ? l.filter(function (x) { return deplie(x, age); }) : [];
    (tiroir[age] || []).forEach(function (x) { if (!r.some(function (y) { return y.i === x.i; })) r.push(x); }); return r;
  }
  function accroche(age, r) {            // rend '' si tout va bien, sinon le mot à dire
    var l = dessins(age), i = -1; l.forEach(function (x, k) { if (x.i === r.i) i = k; });
    if (i < 0 && l.length >= MAXI) return 'La galerie est pleine : décroche un dessin pour faire de la place, ou enregistre celui-ci en image.';
    if (i < 0) l.push(r); else l[i] = r;
    if (ecrire(CLED + age, l)) { tiroir[age] = null; return ''; }
    tiroir[age] = (tiroir[age] || []).filter(function (x) { return x.i !== r.i; }).concat([r]); return 'Il n’y a plus de place pour garder ce dessin sur l’appareil. Enregistre-le en image !';
  }
  function decroche(age, id) { tiroir[age] = (tiroir[age] || []).filter(function (x) { return x.i !== id; }); ecrire(CLED + age, dessins(age).filter(function (x) { return x.i !== id; })); }
  function numero() { return Date.now().toString(36) + Math.floor(Math.random() * 1296).toString(36); }

  /* ───────────── sons et voix ───────────── */
  var ac = null, frotte = null;
  function audio() { if (!mem.son) return null; try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; } return ac; }
  function note(f, quand, duree, vol, forme) {
    if (!audio()) return; try { var o = ac.createOscillator(), g = ac.createGain(), t = ac.currentTime + quand; o.type = forme || 'triangle'; o.frequency.setValueAtTime(f, t); g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.14, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); o.connect(g); g.connect(ac.destination); o.start(t); o.stop(t + duree + 0.05); } catch (e) { /* sans son */ }
  }
  var son = {
    clic: function () { note(520, 0, 0.08, 0.09); }, trait: function (n) { note([523, 587, 659, 698, 784, 880][n % 6], 0, 0.16, 0.12); },
    bon: function () { note(523, 0, 0.16); note(659, 0.09, 0.16); note(784, 0.18, 0.28); }, aide: function () { note(330, 0, 0.18, 0.1, 'sine'); note(294, 0.14, 0.24, 0.1, 'sine'); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047].forEach(function (f, i) { note(f, i * 0.13, 0.3); }); }
  };
  // le frottement du crayon sur le papier : un souffle doux, seulement pendant que le doigt glisse
  function frottement(v) {
    if (v < 0) { if (frotte) { try { frotte.g.gain.setTargetAtTime(0, ac.currentTime, 0.03); frotte.s.stop(ac.currentTime + 0.2); } catch (e) { /* déjà arrêté */ } frotte = null; } return; }
    if (!mem.son || !ac) return;
    try {
      if (!frotte) { var n = Math.floor(ac.sampleRate * 0.5), b = ac.createBuffer(1, n, ac.sampleRate), d = b.getChannelData(0), i, s = ac.createBufferSource(), f = ac.createBiquadFilter(), g = ac.createGain(); for (i = 0; i < n; i++) d[i] = Math.random() * 2 - 1; s.buffer = b; s.loop = true; f.type = 'bandpass'; f.frequency.value = 2600; f.Q.value = 0.7; g.gain.value = 0; s.connect(f); f.connect(g); g.connect(ac.destination); s.start(); frotte = { s: s, g: g }; }
      frotte.g.gain.setTargetAtTime(Math.min(0.045, v * 0.03), ac.currentTime, 0.04);
    } catch (e) { frotte = null; }
  }
  var voix = null;
  function choisirVoix() { try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; } }
  if (window.speechSynthesis) { choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* vieux navigateur */ } }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(s) { if (!mem.son || !window.speechSynthesis || !s) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(s); u.lang = 'fr-FR'; u.rate = 0.92; if (voix) u.voice = voix; speechSynthesis.speak(u); } catch (e) { /* le texte reste à l'écran */ } }

  /* ───────────── écrans ───────────── */
  var age = 4, ecran = 'accueil', mode = '', aDire = '', motMin = 0;
  function montrer(nom) {
    ecran = nom; document.body.dataset.ecran = nom; ['accueil', 'carte', 'atelier', 'galerie'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('maison').hidden = nom === 'accueil'; $('maison').setAttribute('aria-label', nom === 'carte' ? 'Revenir à l’entrée' : 'Revenir aux leçons'); $('redire').hidden = nom === 'accueil' || nom === 'galerie';
    if (nom !== 'atelier') { mode = ''; toutArreter(); finFete(); } window.scrollTo(0, 0);
  }
  function mot(s, ms) { clearTimeout(motMin); $('mot').className = mode === 'libre' ? 'haut' : ''; $('mot').textContent = typo(s); $('mot').hidden = false; motMin = setTimeout(function () { $('mot').hidden = true; }, ms || 3800); if (age === 4) dire(s); }
  function parole(consigne, aide, genre, voixAussi) {
    if (consigne !== null) $('consigne').textContent = typo(consigne);
    var a = $('aide'); a.hidden = !aide; a.textContent = typo(aide || ''); a.className = genre || '';
    aDire = [genre === 'bon' || (genre === 'info' && consigne !== null) ? aide : '', genre === 'astuce' || (genre === 'info' && consigne === null) ? aide : consigne === null ? $('consigne').textContent : consigne].filter(Boolean).join(' ');
    if (voixAussi !== false && age === 4) dire(aDire);
  }
  function vignette(c, J, o) { var d = Math.min(2, window.devicePixelRatio || 1); c.width = Math.round(250 * d); c.height = Math.round(200 * d); var x = c.getContext('2d'); x.scale(c.width / 1000, c.height / 800); P.peindre(x, J, o); }
  function vignetteLibre(c, m) { c.width = 500; c.height = 400; var x = c.getContext('2d'); fondLibre(x, 0.5, m.papier); var o = encreLibre(0.5, m.traits); x.setTransform(1, 0, 0, 1, 0, 0); x.drawImage(o, 0, 0); }
  function fondLibre(x, k, papier) { x.setTransform(k, 0, 0, k, 0, 0); x.fillStyle = papier === 'ardoise' ? '#2f3f4a' : '#fffdf7'; x.fillRect(0, 0, 1000, 800); }
  function encreLibre(k, traits) { var o = document.createElement('canvas'); o.width = Math.round(1000 * k); o.height = Math.round(800 * k); var y = o.getContext('2d'); y.setTransform(k, 0, 0, k, 0, 0); traits.forEach(function (s) { T.traitEntier(y, s); }); return o; }

  // un même sujet en trois façons (trois.js) : les douze dessins sont toujours là, quelle que soit la série ; après, on revient à la sienne
  var SUJETS = { fleur: 'Une fleur', oiseau: 'Un oiseau', chien: 'Un chien', dragon: 'Un dragon' }, retour = 0;
  function serie(a) { age = a; document.body.dataset.age = a === 9 ? 7 : a; document.body.dataset.serie = a; }
  function facons(sujet) { return [4, 7, 9].map(function (a) { return LE[a].filter(function (l) { return l.trois === sujet; })[0]; }); }
  function ouvrirFacon(l) { retour = retour || age; serie(l.age); ouvrirLecon(l); }
  function poserTrois() {
    $('trois').textContent = '';
    Object.keys(SUJETS).forEach(function (q) {
      var li = document.createElement('li'), h = document.createElement('h3'), d = document.createElement('div'); h.textContent = SUJETS[q]; d.className = 'facons'; li.appendChild(h); li.appendChild(d);
      facons(q).forEach(function (l, i) {
        var fait = !!mem.faits[l.age][l.id], b = document.createElement('button'), c = document.createElement('canvas'), r = fait && dessins(l.age).filter(function (x) { return x.l === l.id; }).pop(), m = r && deplie(r, l.age);
        b.type = 'button'; b.className = 'lecon facon' + (fait ? ' faite' : ''); b.dataset.id = l.id; b.setAttribute('aria-label', SUJETS[q] + ', ' + ['facile', 'moyen', 'difficile'][i] + ' : ' + l.titre + (fait ? ', réussi' : ''));
        vignette(c, m ? m.J : P.modele(l), { fini: true, choix: m && m.choix }); b.innerHTML = (fait ? D.ICO.etoile : '') + '<span class="points" aria-hidden="true">' + '●'.repeat(i + 1) + '<i>' + '●'.repeat(2 - i) + '</i></span>'; b.insertBefore(c, b.lastChild);
        b.onclick = function () { son.clic(); ouvrirFacon(l); }; d.appendChild(b);
      });
      $('trois').appendChild(li);
    });
  }

  function carte(a) {
    a = retour || a; retour = 0; serie(a); montrer('carte'); poserTrois();
    $('plusFacile').hidden = a === 4; $('plusDifficile').hidden = a === 9;
    var liste = LE[a].filter(function (l) { return !l.trois; }), faits = liste.filter(function (l) { return mem.faits[a][l.id]; }).length, miens = {}, proch = -1;
    dessins(a).forEach(function (r) { if (r.l !== 'libre') miens[r.l] = r; });
    $('compte').innerHTML = D.ICO.etoile + '<span>' + faits + ' / ' + liste.length + '</span>'; $('compte').setAttribute('aria-label', faits + ' leçons réussies sur ' + liste.length);
    aDire = faits === liste.length ? 'Toutes les leçons sont réussies ! Refais celle que tu veux, ou invente sur la feuille libre.' : a === 4 ? 'Choisis un dessin !' : a === 9 ? 'Construis d’abord, dessine ensuite : les secrets des grands dessinateurs.' : 'Chaque leçon t’apprend un secret de dessinateur.'; $('carteTexte').textContent = typo(aDire);
    var rangs = { lecons: 0, objets: 0 }; $('lecons').textContent = $('objets').textContent = '';      // tout est ouvert : on entre où l'on veut
    liste.forEach(function (l, i) { if (proch < 0 && !l.voir && !mem.faits[a][l.id]) proch = i; }); liste.forEach(function (l, i) { if (proch < 0 && !mem.faits[a][l.id]) proch = i; });
    liste.forEach(function (l, i) {
      var fait = !!mem.faits[a][l.id], ol = $(l.voir ? 'objets' : 'lecons'), rang = ++rangs[ol.id], li = document.createElement('li'), b = document.createElement('button'), c = document.createElement('canvas');
      b.type = 'button'; b.className = 'lecon' + (fait ? ' faite' : '') + (i === proch ? ' prochaine' : ''); b.dataset.id = l.id; b.setAttribute('aria-label', (l.voir ? 'Objet ' : 'Leçon ') + rang + ' : ' + l.titre + (fait ? ', réussi' + (l.voir ? '' : 'e') : ''));
      var m = miens[l.id] && deplie(miens[l.id], a); if (l.voir && !m) { c = new Image(); c.alt = ''; c.width = 1000; c.height = 800; c.src = l.objet().src; } else vignette(c, m ? m.J : P.modele(l), { fini: true, choix: m && m.choix });
      b.innerHTML = '<i class="num">' + rang + '</i>' + (fait ? D.ICO.etoile : '') + '<span>' + html(l.titre) + '</span>'; b.insertBefore(c, b.lastChild); b.onclick = function () { son.clic(); ouvrirLecon(l); }; li.appendChild(b); ol.appendChild(li);
    });
    if (a === 4) dire(aDire);
  }

  /* ───────────── la feuille : trois calques, une seule échelle ───────────── */
  var toile = $('toile'), guide = $('guide'), vif = $('vif'), cT = toile.getContext('2d'), cG = guide.getContext('2d'), cV = vif.getContext('2d'), k = 1, dpr = 1, rect = null;
  function regle(c) { c.setTransform(k * dpr, 0, 0, k * dpr, 0, 0); }
  function net(c) { c.setTransform(1, 0, 0, 1, 0, 0); c.clearRect(0, 0, c.canvas.width, c.canvas.height); regle(c); }
  function tailler() {
    if (ecran !== 'atelier') return; var r = $('cadre').getBoundingClientRect(), bord = parseFloat(getComputedStyle($('feuille')).borderLeftWidth) * 2 || 8, l = Math.max(120, r.width - bord - 4), h = Math.max(96, r.height - bord - 12), n = Math.min(l / 1000, h / 800), d = Math.min(2, window.devicePixelRatio || 1), w = Math.round(1000 * n * d), v = Math.round(800 * n * d);
    if (Math.abs(n - k) > 0.0005 || d !== dpr || toile.width !== w) {
      k = n; dpr = d; $('feuille').style.width = 1000 * k + bord + 'px'; $('feuille').style.height = 800 * k + bord + 'px';
      [toile, guide, vif].forEach(function (c) { c.width = w; c.height = v; }); reperes = []; toutRedessiner();
    }
    rect = vif.getBoundingClientRect();
  }
  function toutRedessiner() {
    if (mode === 'lecon') { scene(); guides(); net(cV); if (course) course.p.forEach(function (_, i) { encreLecon(course, i); }); }
    else if (mode === 'libre') { fondLibre(cT, k * dpr, F.papier); net(cG); rejoueLibre(); if (course && course.s) course.s.p.forEach(function (_, i) { T.bout(cV, course.s, i); }); }
    else if (mode === 'fin' || mode === 'vue') { net(cG); net(cV); imageVue(); }
  }
  if (window.ResizeObserver) new ResizeObserver(function () { tailler(); }).observe($('cadre'));
  window.addEventListener('resize', tailler); window.addEventListener('orientationchange', function () { setTimeout(tailler, 120); });
  function atelier(m) { arreterVie(); clearTimeout(palir); vif.className = ''; mode = m; $('atelier').dataset.mode = m; if (ecran !== 'atelier') montrer('atelier'); $('atelier').dataset.mode = mode = m; }

  /* ───────────── le doigt, le stylet, la souris ───────────── */
  var course = null, dernierStylet = -1e9;
  function lieu(ev) { return [(ev.clientX - rect.left) / k, (ev.clientY - rect.top) / k]; }
  vif.addEventListener('pointerdown', function (ev) {
    if ((mode !== 'lecon' && mode !== 'libre') || (ev.pointerType === 'mouse' && ev.button !== 0)) { if (mode === 'fin' || mode === 'vue') lancerVie(); return; }
    ev.preventDefault(); if (ev.pointerType === 'pen') dernierStylet = ev.timeStamp;
    // la paume : un contact très large, ou un doigt posé pendant ou juste après le stylet, ne dessine pas
    if (ev.pointerType === 'touch' && (ev.timeStamp - dernierStylet < 1500 || Math.max(ev.width || 0, ev.height || 0) > 70)) return;
    if (course) {                        // un deuxième contact est ignoré, sauf si le premier est une main posée qui ne bouge pas, ou si le stylet arrive
      if (!((ev.pointerType === 'pen' && course.type !== 'pen') || (course.long * k < 8 && ev.timeStamp - course.t0 > 160))) return; course = null; if (mode === 'lecon') net(cV);
    }
    rect = vif.getBoundingClientRect(); var p = lieu(ev); audio(); taire(); stopDemo(); clearTimeout(attente); if (mode === 'lecon') { clearTimeout(palir); if (vif.className) { vif.className = ''; net(cV); } }
    try { vif.setPointerCapture(ev.pointerId); } catch (e) { /* pointeur déjà parti */ }
    course = { id: ev.pointerId, type: ev.pointerType, p: [p], long: 0, t: ev.timeStamp, t0: ev.timeStamp, e: 1 };
    if (mode === 'libre') { course.e = F.o === 'pinceau' ? 0.55 : epaisseur(ev, 0.3); course.s = { o: F.o, c: F.c, t: F.t, p: [[p[0], p[1], course.e]] }; } else if (S.phase === 'dessin') course.def = allure(p);
  });
  function epaisseur(ev, v) {            // le pinceau s'affine quand la main va vite ; le stylet, lui, dit sa pression
    if (ev.pointerType === 'pen' && ev.pressure > 0 && ev.pressure !== 0.5) return F.o === 'pinceau' ? 0.35 + 1.15 * ev.pressure : 0.7 + 0.5 * ev.pressure;
    return F.o === 'pinceau' ? Math.max(0.32, 1.3 - 0.42 * v) : F.o === 'crayon' ? Math.max(0.8, 1.08 - 0.09 * v) : 1;
  }
  function avance(ev) {
    var c = course, p = lieu(ev), a = c.p[c.p.length - 1], d = T.dist(p, a); if (d * k < 0.9) return 0;
    var v = d / Math.max(1, ev.timeStamp - c.t); c.t = ev.timeStamp; c.long += d; c.p.push(p);
    if (c.s) { c.e += (epaisseur(ev, v) - c.e) * 0.22; c.s.p.push([p[0], p[1], c.e]); if (c.s.p.length === 2) T.bout(cV, c.s, 0); T.bout(cV, c.s, c.s.p.length - 1); } else encreLecon(c, c.p.length - 1);
    return d;
  }
  vif.addEventListener('pointermove', function (ev) {
    if (!course || ev.pointerId !== course.id) return; ev.preventDefault();
    if (ev.pointerType === 'touch' && Math.max(ev.width || 0, ev.height || 0) > 80 && course.long * k < 14) { course = null; frottement(-1); toutRedessiner(); return; }
    var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : [], d = 0, t0 = course.t, i; if (!l.length) l = [ev]; for (i = 0; i < l.length; i++) d += avance(l[i]);
    if (d) frottement(d / Math.max(4, ev.timeStamp - t0));
  });
  function leve(ev) {
    if (!course || ev.pointerId !== course.id) return; var c = course; course = null; frottement(-1); if (c.type === 'pen') dernierStylet = ev.timeStamp;
    var perdu = ev.type !== 'pointerup';   // le système a repris la main (rotation, geste du bord) : rien n'est compté comme une erreur
    if (mode === 'libre') { if (!perdu || c.long > 40) finLibre(c, perdu); } else if (mode === 'lecon') { if (perdu && c.long < 40) net(cV); else regarde(c.p, c, perdu); }
  }
  ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { vif.addEventListener(n, leve); });
  ['touchmove', 'gesturestart'].forEach(function (n) { $('atelier').addEventListener(n, function (e) { if (e.target === vif || n === 'gesturestart') e.preventDefault(); }, { passive: false }); });
  document.addEventListener('contextmenu', function (e) { if (ecran === 'atelier') e.preventDefault(); });

  /* ───────────── une leçon ───────────── */
  var S = null, attente = 0, palir = 0, demo = 0, demoMin = 0;
  function ouvrirLecon(l) { var im = l.voir && l.objet(); if (im && !im.complete) im.onload = function () { if (S && S.lecon === l && mode === 'lecon') scene(); }; V = null; S = { lecon: l, J: P.carnet(l), e: -1, choix: {}, phase: 'dessin', id: numero(), ratees: 0 }; atelier('lecon'); bas(''); etape(0, l.intro, 'info'); tailler(); toutRedessiner(); }
  function cibles() { return P.ciblesDe(S.lecon, S.e, S.J); }
  function et() { return S.lecon.etapes[S.e]; }
  function etape(e, avant, genre) {
    S.e = e; S.essais = 0; S.taps = 0; S.force = false; S.montre = false; S.garde = {}; S.cib = et().q === 'touche' || et().q === 'ombre' ? [] : cibles(); S.fait = {}; S.ombre = [];
    S.J.pieces.forEach(function (p) { if (p.e === e) S.fait[p.j] = true; });
    parole(et().dit, avant, genre || 'bon'); panneauLecon(); scene(); guides(); patiente(true);
  }
  function patiente(debut) {             // à 4 ans, le geste est montré d'emblée ; ensuite, si la main hésite, une fois
    clearTimeout(attente); if (debut && age === 4 && et().q !== 'motif' && et().guide !== 'rien') { attente = setTimeout(function () { montreGeste(true); attente = setTimeout(montreGeste, 14000); }, 550); return; }
    attente = setTimeout(montreGeste, debut ? 15000 : 12000);
  }
  function tol() { return T.tolerance(age, k, S.essais); }
  function restantes() { return S.cib.map(function (c, j) { return { c: c, j: j }; }).filter(function (x) { return !S.fait[x.j]; }); }
  function allure(p) {                   // l'encre du trait en cours : celle de la partie la plus proche
    if (et().q === 'ombre') return et().def(S.J); if (et().q === 'touche') return null;
    var m = 1e9, r = null; restantes().forEach(function (x) { var d = x.c.pt ? T.dist(p, x.c.pt) : T.plusPres(p, x.c.p).d; if (d < m) { m = d; r = x.c; } }); return r || {};
  }
  function encreLecon(c, i) {
    if (!c.def || !i) return; var p = c.p, a = p[i - 1], q = p[i], b = p[i - 2] || a, d = c.def; cV.save();
    if (d.hach) { cV.beginPath(); P.trace(cV, d.clip(S.J)); cV.clip(); }
    cV.strokeStyle = d.cons ? '#8fa9d6' : P.teinte(S.J, d.encre === 'non' ? '#e8b93c' : d.encre, S.choix) || ENCRE; if (d.hach) cV.strokeStyle = '#a77f98'; cV.lineWidth = d.pt ? 12 : d.cons ? 6 : d.ep || (age === 4 ? 13 : 9); cV.lineCap = cV.lineJoin = 'round';
    cV.beginPath(); if (i > 1) cV.moveTo((b[0] + a[0]) / 2, (b[1] + a[1]) / 2); else cV.moveTo(a[0], a[1]); cV.quadraticCurveTo(a[0], a[1], (a[0] + q[0]) / 2, (a[1] + q[1]) / 2); cV.stroke(); cV.restore();
  }
  function scene() {                     // le décor, les pièces déjà faites, et les morceaux gardés de la pièce en cours
    regle(cT); P.peindre(cT, S.J, { choix: S.choix }); if (S.phase !== 'dessin') return;
    Object.keys(S.garde).forEach(function (j) { var d = S.cib[j]; cT.strokeStyle = d.cons ? '#8fa9d6' : P.teinte(S.J, d.encre === 'non' ? '#e8b93c' : d.encre, S.choix) || ENCRE; cT.lineWidth = d.ep || (age === 4 ? 13 : 9); cT.lineCap = cT.lineJoin = 'round'; S.garde[j].forEach(function (s) { cT.beginPath(); P.trace(cT, s); cT.stroke(); }); });
    if (S.ombre.length) { var h = et().def(S.J); cT.save(); cT.beginPath(); P.trace(cT, h.clip(S.J)); cT.clip(); cT.globalAlpha = 0.34; cT.strokeStyle = h.encre; cT.lineWidth = h.ep; cT.lineCap = cT.lineJoin = 'round'; cT.beginPath(); S.ombre.forEach(function (s) { P.trace(cT, s); }); cT.stroke(); cT.restore(); }
  }
  function disque(c, x, y, r, f, b) { c.beginPath(); c.arc(x, y, r, 0, 6.3); c.fillStyle = f; c.fill(); if (b) { c.lineWidth = 4 / Math.sqrt(k); c.strokeStyle = b; c.stroke(); } }
  function pointsRepere(p) { var q = T.simplifie(p, 26), r = [], pas = Math.max(90, T.longueur(p) / 9); T.reech(q, pas).forEach(function (a) { var b = p[T.plusPres(a, p).i]; if (!r.some(function (z) { return T.dist(z, b) < 55; })) r.push(b); }); return r; }
  function guides() {
    net(cG); if (!S || S.phase !== 'dessin') return; var e = et(), u = Math.max(1, 0.55 / k), petit = 0;
    if (e.avant) { cG.save(); e.avant(cG, S.J); cG.restore(); }
    if (e.q === 'ombre') { e.sombre(S.J).forEach(function (q) { disque(cG, q[0], q[1], 3 * u, 'rgba(43,33,64,.45)'); }); return; }
    if (e.q === 'motif' && !S.fait[0]) { cG.lineWidth = 9 * u; cG.strokeStyle = '#fff'; cG.beginPath(); cG.arc(e.x, e.y, 66, 0, 6.3); cG.stroke(); cG.lineWidth = 6 * u; cG.strokeStyle = '#f2603c'; cG.setLineDash([14, 10]); cG.stroke(); cG.setLineDash([]); }
    restantes().forEach(function (x, n) {
      var c = x.c, g = S.force ? 'chemin' : e.guide || 'chemin'; if (g === 'rien') return;
      if (c.pt) { cG.setLineDash([7 * u, 6 * u]); cG.lineWidth = 8 * u; cG.strokeStyle = 'rgba(255,255,255,.85)'; cG.beginPath(); cG.arc(c.pt[0], c.pt[1], Math.max(c.r + 9, 20 * u), 0, 6.3); cG.stroke(); cG.lineWidth = 4 * u; cG.strokeStyle = '#2f7fd6'; cG.stroke(); cG.setLineDash([]); return; }
      cG.lineCap = cG.lineJoin = 'round';
      if (g === 'reperes') { pointsRepere(c.p).forEach(function (q) { disque(cG, q[0], q[1], 9 * u, '#fff', '#2f7fd6'); }); return; }
      cG.beginPath(); P.trace(cG, c.p); cG.strokeStyle = 'rgba(255,255,255,.62)'; cG.lineWidth = (age === 4 ? 30 : 15) * u; cG.stroke(); cG.strokeStyle = '#2f7fd6'; cG.lineWidth = (age === 4 ? 8 : 5) * u; cG.setLineDash(age === 4 ? [1, 19 * u] : [1, 13 * u]); cG.stroke(); cG.setLineDash([]);
      if (!petit++ || T.longueur(c.p) > 90) depart(c.p, u);
    });
  }
  function depart(p, u) {                // le point vert et sa flèche : une proposition, on peut commencer ailleurs
    var a = p[0], b = p[Math.min(p.length - 1, 5)], t = Math.atan2(b[1] - a[1], b[0] - a[0]), r = (age === 4 ? 17 : 12) * u; disque(cG, a[0], a[1], r, '#2fa866', '#fff');
    if (T.longueur(p) < 90) return; cG.save(); cG.translate(a[0] + Math.cos(t) * r * 2.3, a[1] + Math.sin(t) * r * 2.3); cG.rotate(t); cG.beginPath(); cG.moveTo(-r * 0.6, -r * 0.8); cG.lineTo(r * 0.7, 0); cG.lineTo(-r * 0.6, r * 0.8); cG.closePath(); cG.fillStyle = '#2fa866'; cG.strokeStyle = '#fff'; cG.lineWidth = 4 * u; cG.lineJoin = 'round'; cG.stroke(); cG.fill(); cG.restore();
  }

  /* montrer le geste : un crayon orange parcourt le modèle. En mouvement réduit, le chemin entier apparaît d'un coup. */
  function stopDemo() { cancelAnimationFrame(demo); clearTimeout(demoMin); demo = demoMin = 0; if (S && S.demo) { S.demo = false; if (mode === 'lecon') guides(); } }
  function crayonAu(q, a) { cG.save(); cG.translate(q[0], q[1]); cG.scale(Math.max(1, 0.62 / k), Math.max(1, 0.62 / k)); cG.rotate(0.6 + (a || 0)); [['#2b2140', 5], [null, 0]].forEach(function (z) { [[[0, 0], [-15, -34], [15, -34], '#ffe9cf'], [[-15, -34], [15, -34], [15, -120], [-15, -120], '#ffc52e'], [[-15, -120], [15, -120], [15, -140], [-15, -140], '#f2603c']].forEach(function (f) { cG.beginPath(); f.slice(0, -1).forEach(function (p, i) { cG[i ? 'lineTo' : 'moveTo'](p[0], p[1]); }); cG.closePath(); if (z[0]) { cG.strokeStyle = z[0]; cG.lineWidth = 9; cG.lineJoin = 'round'; cG.stroke(); } else { cG.fillStyle = f[f.length - 1]; cG.fill(); } }); }); cG.restore(); }
  function montreGeste(debut) {
    stopDemo(); if (mode !== 'lecon' || S.phase !== 'dessin' || course || document.hidden) return;
    var e = et(), dessine, duree;
    if (e.q === 'touche') { dessine = function (a) { e.montre(cG, S.J, a); }; duree = 900; if (debut === true) return; }
    else if (e.q === 'ombre') { var h = e.hachures(S.J), z = []; h.forEach(function (s, i) { if (i < 6) z = z.concat(i % 2 ? s.slice().reverse() : s); }); z = T.G(z); duree = 1900; dessine = function (a) { trainee(z, a); }; }
    else {
      var r = restantes()[0]; if (!r) return; if (e.q === 'motif') { duree = 2600; dessine = function (a) { relit(e, a, r.c.p); }; }
      else if (r.c.pt) { duree = 700; dessine = function (a) { if (a > 0.6) disque(cG, r.c.pt[0], r.c.pt[1], r.c.r, '#f2603c'); crayonAu([r.c.pt[0] + 40 * (1 - Math.min(1, a / 0.6)), r.c.pt[1] - 60 * (1 - Math.min(1, a / 0.6))]); }; }
      else { duree = Math.min(2600, 650 + T.longueur(r.c.p) * 1.25); dessine = function (a) { trainee(r.c.p, a); }; }
    }
    if (e.q !== 'touche' && debut !== true && !S.force) S.force = e.q !== 'motif';
    S.demo = true; var t0 = 0; function fin(ms) { demoMin = setTimeout(stopDemo, ms); }
    if (CALME.matches) { guides(); dessine(1); return fin(2600); }
    demo = requestAnimationFrame(function pas(t) { if (!t0) t0 = t; var a = Math.min(1, (t - t0) / duree); guides(); dessine(a); if (a < 1) demo = requestAnimationFrame(pas); else fin(e.q === 'touche' ? 3200 : 700); });
  }
  function trainee(p, a) { var n = Math.max(2, Math.round(p.length * a)), q = p.slice(0, n), u = Math.max(1, 0.55 / k); cG.beginPath(); P.trace(cG, q); cG.lineCap = cG.lineJoin = 'round'; cG.strokeStyle = '#f2603c'; cG.lineWidth = 12 * u; cG.stroke(); crayonAu(q[n - 1]); }
  function relit(e, a, p) { var n = e.rang + 1, i = Math.min(n, Math.floor(a * (n + 0.99))), j; for (j = 0; j < Math.min(i + 1, e.rang); j++) { cG.beginPath(); cG.arc(e.x - (e.rang - j) * 133, e.y, 64, 0, 6.3); cG.lineWidth = 12; cG.strokeStyle = j === i ? '#f2603c' : 'rgba(242,96,60,.4)'; cG.stroke(); } if (a > 0.85 || S.essais > 1) { cG.beginPath(); P.trace(cG, p); cG.strokeStyle = 'rgba(242,96,60,.75)'; cG.lineWidth = 12; cG.lineCap = 'round'; cG.stroke(); } }

  var DITS = {
    4: { place: 'Jolie forme ! Pose-la sur les pointillés.', petit: 'C’est ça ! Fais-le plus grand.', grand: 'C’est ça ! Fais-le plus petit.', presque: 'Presque ! Suis bien le chemin.', forme: 'Regarde le crayon, puis essaie.', gribouille: 'Quel beau gribouillage ! Garde-le pour la feuille libre. Ici, regarde le geste.', suite: 'Continue, il en manque un bout !', rien: 'Pose ton doigt sur le point vert, et glisse.', deja: 'Celui-là est déjà fait ! Fais le suivant.' },
    7: { place: 'La forme est bonne, mais pas à sa place. Regarde les repères.', petit: 'Bonne forme, mais trop petite.', grand: 'Bonne forme, mais trop grande.', presque: 'Presque ! Reste plus près du chemin.', forme: 'Regarde le geste, puis recommence.', gribouille: 'Beau gribouillage, à garder pour la feuille libre ! Ici, un seul passage suffit.', suite: 'Très bien, continue : il en manque un bout.', rien: 'Pose le doigt ou le stylet sur le point vert, puis glisse.', deja: 'Cette partie est déjà dessinée. Passe à la suivante.' }
  };
  DITS[9] = DITS[7];
  /* regarder le tracé et répondre */
  function regarde(p, c, perdu) {
    if (S.phase !== 'dessin') { net(cV); return; } var e = et();
    if (e.q === 'touche') { net(cV); if (!perdu) touche(p[p.length - 1]); return; }
    if (e.q === 'ombre') return ombre(p, perdu); if (e.q === 'motif') return regardeMotif(p, perdu);
    var R = restantes(), b = T.boite(p), t = tol(), petit = c.long < 26 && Math.max(b.l, b.h) < 26, mieux = null, i, r, x;
    for (i = 0; i < R.length; i++) {
      x = R[i];
      if (x.c.pt) { var d = T.dist([b.cx, b.cy], x.c.pt); r = { ok: d < Math.max(t * 1.1, x.c.r * 2.4) && Math.max(b.l, b.h) < Math.max(110, 60 / k), raison: petit || Math.max(b.l, b.h) < 110 ? 'place' : 'forme', just: d < 120 ? 0.6 : 0.1, part: 1 - d / 1500 }; r.note = (r.ok ? 10 : 0) + r.part; }
      else { if (petit) continue; r = T.juge(p, S.garde[x.j] || [], x.c.p, t, age); if (perdu && !r.ok && !r.garde) { continue; } r.note = (r.ok ? 10 : r.garde ? 5 : 0) + r.just + r.part - (r.raison === 'rien' ? 3 : 0); }
      r.j = x.j; if (!mieux || r.note > mieux.note) mieux = r;
    }
    if (mieux && mieux.ok) { S.essais = 0; S.taps = 0; return pose(mieux.j, p); }
    if (mieux && mieux.garde) { (S.garde[mieux.j] = S.garde[mieux.j] || []).push(propre(p, S.cib[mieux.j], true)); net(cV); scene(); son.trait(1); parole(null, DITS[age].suite, 'info', !S.suite); S.suite = true; patiente(); panneauLecon(); return; }
    if (perdu) { net(cV); return; }
    if (petit && !(mieux && R[0].c.pt)) { net(cV); if (++S.taps >= 2) { parole(null, DITS[age].rien, 'astuce'); montreGeste(); } else patiente(); return; }
    if (S.J.pieces.some(function (q) { return q.e === S.e && !q.def.pt && T.juge(p, [], q.s.reduce(function (a, z) { return a.concat(z); }, []), t, 4).ok; })) { efface(); parole(null, DITS[age].deja, 'info'); return; }
    var m = mieux ? mieux.raison : 'forme'; erreur((m === 'forme' || m === 'presque' || m === 'place') && e.aide || DITS[age][m] || DITS[age].forme, mieux ? mieux.j : R[0].j);
  }
  function efface() { vif.className = 'part'; clearTimeout(palir); palir = setTimeout(function () { net(cV); vif.className = ''; }, 280); }
  function erreur(texte, j) {
    S.essais++; S.ratees++; son.aide(); efface();
    if (S.essais >= 5 && j !== undefined) { // personne ne reste coincé : Fusain trace ce morceau avec l'enfant
      S.essais = 0; delete S.garde[j]; var c = S.cib[j]; parole(null, 'Celui-là, Fusain le trace avec toi. On continue !', 'bon'); valide(j, [c.pt ? [c.pt] : c.p.slice()], true); return;
    }
    S.force = et().q !== 'motif'; guides(); parole(null, texte, 'astuce'); clearTimeout(attente); attente = setTimeout(function () { montreGeste(); attente = setTimeout(montreGeste, 14000); }, 420);
  }
  function propre(p, c, morceau) {       // le tremblement s'adoucit, l'allure de l'enfant reste
    var q = T.reech(p, 6), f = !morceau && c.p && c.p.ferme; if (f && (q = T.boucle(q)).length > 12 && T.dist(q[0], q[q.length - 1]) < 2) { var h = q.length >> 1; q = q.slice(h, -1).concat(q.slice(0, h + 1)); } return T.simplifie(T.lisseCoins(q, age === 4 ? 12 : 7), 0.6);
  }
  function pose(j, p) {
    var c = S.cib[j], s; if (c.pt) { var b = T.boite(p); s = [[[b.cx + (c.pt[0] - b.cx) * 0.4, b.cy + (c.pt[1] - b.cy) * 0.4]]]; }
    else { s = (S.garde[j] || []).concat([propre(p, c, !!S.garde[j])]); var B = T.boite(s.reduce(function (a, z) { return a.concat(z); }, [])), M = T.boite(c.p), dx = (M.cx - B.cx) * 0.5, dy = (M.cy - B.cy) * 0.5; s = s.map(function (z) { return z.map(function (q) { return [q[0] + dx, q[1] + dy]; }); }); delete S.garde[j]; }   // à mi-chemin de sa place : les morceaux se rejoignent mieux
    valide(j, s);
  }
  function valide(j, s, aide) {
    P.ajoute(S.J, S.e, j, s); S.fait[j] = true; S.suite = false; net(cV); vif.className = '';
    var n = et().q === 'ombre' || et().q === 'touche' ? 0 : restantes().length; son.trait(S.J.pieces.length);
    if (n) { if (!aide) parole(null, '', '', false); scene(); guides(); panneauLecon(); patiente(); return; }
    var fait = et().fait || (aide ? 'Fusain l’a tracé avec toi.' : ''); son.bon();
    if (S.e + 1 < S.lecon.etapes.length) etape(S.e + 1, fait, 'bon'); else couleurs(fait);
  }
  function touche(q) {
    var v = et().juge(q[0], q[1], S.J); if (v === true) return valide(0, [[q]]); S.essais++; S.ratees++; son.aide(); parole(null, v, 'astuce'); guides(); disque(cG, q[0], q[1], 14, '#f2603c', '#fff'); clearTimeout(attente); attente = setTimeout(montreGeste, 500);
  }
  function ombre(p, perdu) {
    var e = et(), h = e.def(S.J), b = T.boite(h.clip(S.J)), q = T.reech(p, 8), dans = q.filter(function (z) { return T.dedans(z, h.clip(S.J)); }), clair = e.clair(S.J);
    if (q.length < 3 || perdu && !dans.length) { net(cV); return patiente(); }
    var mal = dans.filter(function (z) { return T.plusPres(z, clair).d < 14; }).length / Math.max(1, dans.length);
    if (dans.length < 3 || mal > 0.4) { S.essais++; son.aide(); efface(); parole(null, dans.length < 3 ? e.aide : (e.trop || '') + ' ' + e.aide, 'astuce'); if (S.essais >= 5) return valide(0, e.hachures(S.J)); clearTimeout(attente); attente = setTimeout(montreGeste, 450); return; }
    S.ombre.push(T.simplifie(T.lisse(q, 1), 1)); var tout = S.ombre.reduce(function (a, s) { return a.concat(T.reech(s, 8)); }, []), z = e.sombre(S.J), n = z.filter(function (g) { return T.plusPres(g, tout).d < h.ep / 2 + 8; }).length / z.length;
    net(cV); if (n >= 0.72) { var s = S.ombre; S.ombre = []; return valide(0, s); }
    scene(); son.trait(2); parole(null, e.suite[n < 0.4 ? 0 : 1], 'info'); patiente(); panneauLecon();
  }
  function regardeMotif(p, perdu) {
    var e = et(), b = T.boite(p), cl = T.classe(p), noms = { rond: 'rond', trait: 'trait', vague: 'vague' }; if (perdu) { net(cV); return; }
    if (cl === 'point') { net(cV); if (++S.taps >= 2) parole(null, 'Dessine dans la case qui brille.', 'astuce'); return patiente(); }
    if (Math.hypot(b.cx - e.x, b.cy - e.y) > 105) return erreur('Dessine dans la case qui brille.', 0);
    if (cl === e.classe) { var dx = (e.x - b.cx) * 0.6, dy = (e.y - b.cy) * 0.6; return valide(0, [propre(p, S.cib[0]).map(function (q) { return [q[0] + dx, q[1] + dy]; })]); }
    var lu = S.lecon.suites[e.ligne].slice(0, e.rang).join(', '); erreur(noms[cl] ? 'C’est un joli ' + (cl === 'vague' ? 'trait en vague' : cl) + ' ! Mais relis la ligne : ' + lu + '…' : 'Relis la ligne : ' + lu + '… Et après ?', 0);
  }
  function annuler() {
    if (!S || S.phase === 'fin') return; stopDemo(); son.clic(); net(cV); var g = Object.keys(S.garde);
    if (S.phase === 'couleur') S.phase = 'dessin'; else if (S.ombre.length) { S.ombre.pop(); scene(); return panneauLecon(); } else if (g.length) { var j = g[g.length - 1]; S.garde[j].pop(); if (!S.garde[j].length) delete S.garde[j]; scene(); return panneauLecon(); }
    var d = S.J.pieces.pop(); if (!d) return; delete S.J.val[d.e]; atelier('lecon'); etape(d.e);
  }

  /* ───────────── les panneaux ───────────── */
  function bas(h) { $('bas').innerHTML = h; $('bas').scrollTop = 0; setTimeout(tailler, 0); }
  function bouton(id, icone, texte, cls) { return '<button type="button" class="gros ' + (cls || '') + '" id="' + id + '" aria-label="' + html(texte) + '">' + (icone ? D.ICO[icone] : '') + '<span>' + html(texte) + '</span></button>'; }
  function clic(id, f) { var b = $(id); if (b) b.onclick = f; }
  function panneauLecon() {
    if (!$('points')) {
      bas('<ol id="points"></ol><div class="rang">' + bouton('annule', 'annuler', 'Annuler', 'clair') + bouton('montre', 'montre', 'Montre-moi', 'clair') + '</div><div id="modele"><canvas></canvas>le modèle</div>');
      var m = $('modele'); m.hidden = !!S.lecon.voir; vignette(m.firstChild, P.modele(S.lecon), { fini: true }); clic('annule', annuler); clic('montre', function () { son.clic(); clearTimeout(attente); montreGeste(); parole(null, et().aide || (et().q === 'touche' ? 'Regarde bien, puis touche.' : 'Regarde le crayon, puis à toi.'), 'astuce'); });
    }
    $('points').innerHTML = S.lecon.etapes.map(function (_, i) { return '<li class="' + (i < S.e ? 'fait' : i === S.e ? 'ici' : '') + '"></li>'; }).join(''); $('points').setAttribute('aria-label', 'Étape ' + (S.e + 1) + ' sur ' + S.lecon.etapes.length);
    $('annule').disabled = !S.J.pieces.length && !Object.keys(S.garde).length && !S.ombre.length; $('annule').style.opacity = $('annule').disabled ? 0.45 : 1;
  }
  function nomCouleur(h) { var r = parseInt(h.slice(1, 3), 16) / 255, g = parseInt(h.slice(3, 5), 16) / 255, b = parseInt(h.slice(5, 7), 16) / 255, M = Math.max(r, g, b), m = Math.min(r, g, b), d = M - m, t; if (d < 0.13) return M > 0.85 ? 'blanc' : M < 0.3 ? 'noir' : 'gris'; t = (M === r ? ((g - b) / d + 6) % 6 : M === g ? (b - r) / d + 2 : (r - g) / d + 4) * 60; if (M < 0.72 && t < 45) return 'brun'; return t < 14 || t > 345 ? 'rouge' : t < 38 ? 'orange' : t < 66 ? 'jaune' : t < 165 ? 'vert' : t < 250 ? 'bleu' : t < 300 ? 'violet' : 'rose'; }
  function couleurs(fait) {
    clearTimeout(attente); stopDemo(); var L = S.lecon, cles = Object.keys(L.teintes || {}); S.phase = 'couleur'; net(cG); scene(); if (!cles.length) return finir();
    parole(age === 4 ? 'Choisis tes couleurs ! Puis touche le grand bouton.' : 'Choisis tes couleurs, puis donne vie à ton dessin !', fait, 'bon');
    bas(cles.map(function (c) { return '<div class="pots" data-c="' + c + '">' + L.teintes[c].map(function (h, i) { return '<button type="button" class="pot" data-i="' + i + '" style="background:' + h + '" aria-label="' + nomCouleur(h) + '" aria-pressed="' + (i === (S.choix[c] || 0)) + '"></button>'; }).join('') + '</div>'; }).join('') + '<div class="rang">' + bouton('vie', 'rejouer', 'Donne-lui vie !', 'vif') + bouton('annule', 'annuler', 'Annuler', 'clair petit') + '</div>');
    Array.prototype.forEach.call(document.querySelectorAll('.pot'), function (b) { b.onclick = function () { var g = b.parentNode; S.choix[g.dataset.c] = +b.dataset.i; Array.prototype.forEach.call(g.children, function (x) { x.setAttribute('aria-pressed', x === b); }); note(440 + 60 * b.dataset.i, 0, 0.14, 0.12); scene(); }; });
    clic('vie', finir); clic('annule', annuler);
  }
  function finir() {
    S.phase = 'fin'; var L = S.lecon, premier = !mem.faits[age][L.id], adresse = '';
    if (premier) { try { if (joueur()) JR.resultat(S.ratees <= 4); } catch (e) { /* sans joueur */ } }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    mem.faits[age][L.id] = 1; noter();
    var r = { i: S.id, l: L.id, d: Date.now(), c: S.choix, p: S.J.pieces.map(function (p) { return [p.e, p.j, p.s.map(function (s) { return T.range(s); })]; }) }, plein = accroche(age, r);
    try { if (premier && window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'dessin-' + age + '-' + L.id) || ''; } catch (e) { adresse = ''; }
    V = { lecon: L, J: S.J, choix: S.choix, titre: L.titre }; atelier('fin'); net(cV); net(cG);
    var file = L.trois ? facons(L.trois) : LE[age].filter(function (l) { return !l.trois; }), suiv = file[file.indexOf(L) + 1];
    parole(L.anime, '', '', false); aDire = L.anime + ' ' + L.savoir; if (age === 4) dire(aDire);
    bas('<div class="savoir"><b>À retenir</b>' + html(L.savoir) + '</div><div class="rang">' + (suiv ? bouton('suivante', '', L.trois ? 'Le même, en plus fourni' : 'Leçon suivante', 'vif') : bouton('versCarte', '', 'Toutes les leçons', 'vif')) + (adresse ? '<a class="gros" id="paquet" href="' + adresse.replace(/"/g, '&quot;') + '">Ouvrir mon paquet de cartes</a>' : '') + bouton('anime', 'rejouer', 'Animer', 'clair petit') + bouton('enregistre', 'enregistrer', 'Enregistrer', 'clair petit') + bouton('galer', 'garder', 'Ma galerie', 'clair petit') + '</div>');
    clic('suivante', function () { son.clic(); (suiv.trois ? ouvrirFacon : ouvrirLecon)(suiv); }); clic('versCarte', function () { son.clic(); carte(age); }); clic('anime', lancerVie); clic('enregistre', enregistrer); clic('galer', function () { son.clic(); galerie(); });
    son.fanfare(); confettis(); if (plein) mot(plein, 7000); tailler(); if (CALME.matches) imageVue(); else lancerVie();
  }

  /* ───────────── le dessin prend vie ───────────── */
  var V = null, vie = 0;
  function imageVue() {                  // l'image du moment, sans rien relancer
    if (!V) return; if (V.libre) { fondLibre(cT, k * dpr, V.papier); if (!vie || V.fini) { cT.setTransform(1, 0, 0, 1, 0, 0); var o = encreLibre(k * dpr, V.traits); cT.drawImage(o, 0, 0, toile.width, toile.height); } else { V.o = null; } return; }
    regle(cT); P.peindre(cT, V.J, { choix: V.choix, fini: true, t: V.t });
  }
  function arreterVie() { cancelAnimationFrame(vie); vie = 0; }
  function lancerVie() {                 // l'animation dure vingt secondes, puis se repose ; un toucher la relance
    if (!V || (mode !== 'fin' && mode !== 'vue')) return; arreterVie(); var avant = 0; V.t = 0; V.fini = false; V.i = 0; V.n = 0; V.o = null; V.bal = undefined; if (V.libre) imageVue();
    vie = requestAnimationFrame(function pas(t) {
      if (avant) V.t += Math.min(0.05, (t - avant) / 1000); avant = t;
      if (V.libre) { if (V.bal === undefined ? revoit() && (V.bal = V.t, true) : danse(V.t - V.bal)) { if (V.t - V.bal > 12) { vie = 0; V.fini = true; imageVue(); return; } } } else { regle(cT); P.peindre(cT, V.J, { choix: V.choix, fini: true, t: V.t }); if (V.t > 20) { vie = 0; return; } }
      vie = requestAnimationFrame(pas);
    });
  }
  function revoit() {                    // la feuille libre se redessine toute seule, trait après trait, en six secondes au plus
    if (!V.o || V.o.width !== toile.width) { V.o = document.createElement('canvas'); V.o.width = toile.width; V.o.height = toile.height; V.i = V.n = 0; V.total = V.traits.reduce(function (a, s) { return a + s.p.length + 3; }, 0); }
    var y = V.o.getContext('2d'); regle(y); var reste = Math.max(1, Math.ceil(V.total / 360));
    while (reste-- > 0 && V.i < V.traits.length) { var s = V.traits[V.i]; if (s.o === 'vide') { T.traitEntier(y, s); V.i++; V.n = 0; continue; } if (V.n < s.p.length) T.bout(y, s, V.n); else if (V.n === s.p.length) T.fin(y, s); if (++V.n > s.p.length + 2) { V.n = 0; V.i++; } }
    fondLibre(cT, k * dpr, V.papier); cT.setTransform(1, 0, 0, 1, 0, 0); cT.drawImage(V.o, 0, 0); return V.i >= V.traits.length;
  }
  function danse(t) {                    // la feuille libre prend vie : l'encre ondule et respire, le papier ne bouge pas
    var o = V.o, f = Math.min(1, t / 1.2, (12.3 - t) / 1.2), pas = Math.max(2, Math.round(4 * k * dpr)), y, u = k * dpr; if (!o || o.width !== toile.width) { revoit(); V.i = 1e9; V.o = encreLibre(k * dpr, V.traits); if (V.o.width !== toile.width) V.o = o = (function (c) { c.width = toile.width; c.height = toile.height; c.getContext('2d').drawImage(V.o, 0, 0, c.width, c.height); return c; })(document.createElement('canvas')); o = V.o; }
    f = Math.max(0, f); fondLibre(cT, k * dpr, V.papier); cT.setTransform(1, 0, 0, 1, 0, 0); var saut = -Math.abs(Math.sin(t * 2.6)) * 26 * u * f;
    for (y = 0; y < o.height; y += pas) cT.drawImage(o, 0, y, o.width, Math.min(pas, o.height - y), Math.sin(t * 3 - y / u * 0.009) * 16 * u * f, y + saut, o.width, Math.min(pas, o.height - y) + 1); return true;
  }
  function enregistrer() {               // une image PNG, fabriquée ici même : rien ne quitte l'appareil
    son.clic(); var c = document.createElement('canvas'), x = c.getContext('2d'), m = 40, m2 = V || F, i; c.width = 1680; c.height = 1360; x.fillStyle = '#ffffff'; x.fillRect(0, 0, c.width, c.height);
    if (mode === 'libre' || V.libre) { i = document.createElement('canvas'); i.width = 1600; i.height = 1280; var libre = mode === 'libre' ? { papier: F.papier, traits: F.traits.slice(0, F.n) } : V; fondLibre(i.getContext('2d'), 1.6, libre.papier); x.drawImage(i, m, m); x.drawImage(encreLibre(1.6, libre.traits), m, m); }
    else { x.save(); x.translate(m, m); x.scale(1.6, 1.6); P.peindre(x, m2.J, { choix: m2.choix, fini: true }); x.restore(); }
    var nom = (mode === 'libre' || V.libre ? 'mon-dessin' : V.lecon.id) + '.png';
    try { c.toBlob(function (b) { if (!b) return mot('L’image n’a pas pu être enregistrée.'); var u = URL.createObjectURL(b), a = document.createElement('a'); a.href = u; a.download = nom; document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(u); }, 60000); mot('L’image est enregistrée dans les téléchargements.'); }, 'image/png'); } catch (e) { mot('L’image n’a pas pu être enregistrée.'); }
  }

  /* ───────────── la feuille libre ───────────── */
  var COULEURS = ['#2b2140', '#e2473c', '#ff8f3d', '#ffc83d', '#5aae4c', '#1f8f8a', '#3f8fdc', '#7d5bd0', '#ef7fa8', '#8a5a3c', '#f3c9a5', '#ffffff'], NOMS = ['noir', 'rouge', 'orange', 'jaune', 'vert', 'vert canard', 'bleu', 'violet', 'rose', 'brun', 'beige', 'blanc'];
  var F = { traits: [], n: 0, o: 'pinceau', c: '#3f8fdc', t: 1, papier: 'blanc', id: null, lu: false }, reperes = [], brouillon = 0;
  function rejoueLibre() {               // on repart de la dernière copie gardée, au lieu de tout redessiner
    var r = null; reperes = reperes.filter(function (x) { return x.n <= F.n; }); r = reperes[reperes.length - 1]; net(cV); if (r) { cV.setTransform(1, 0, 0, 1, 0, 0); cV.drawImage(r.c, 0, 0); regle(cV); }
    for (var i = r ? r.n : 0; i < F.n; i++) T.traitEntier(cV, F.traits[i]);
  }
  function copie() { var d = reperes[reperes.length - 1]; if (F.n - (d ? d.n : 0) < 20) return; var c = document.createElement('canvas'); c.width = vif.width; c.height = vif.height; c.getContext('2d').drawImage(vif, 0, 0); reperes.push({ n: F.n, c: c }); if (reperes.length > 3) reperes.shift(); }
  function ajouteLibre(s) { F.traits.length = F.n; F.traits.push(s); F.n++; copie(); gardeBrouillon(); boutonsLibre(); }
  function finLibre(c, perdu) {
    var s = c.s, n = s.p.length; if (n === 1) { s.p[0][2] = 1; T.bout(cV, s, 0); }
    else {
      var a = s.p[Math.max(0, n - 4)], b = s.p[n - 1], d = T.dist(a, b);
      if (s.o === 'pinceau' && !perdu && d > 26) for (var i = 1; i <= 3; i++) { s.p.push([b[0] + (b[0] - a[0]) / d * i * 7, b[1] + (b[1] - a[1]) / d * i * 7, b[2] * (1 - i * 0.29)]); T.bout(cV, s, s.p.length - 1); }   // le geste vif finit en pointe
      T.fin(cV, s);
    }
    ajouteLibre(s);
  }
  function utiles() { var t = F.traits.slice(0, F.n), i; for (i = t.length - 1; i >= 0; i--) if (t[i].o === 'vide') return t.slice(i + 1); return t; }
  function plie(t, eps) { return t.map(function (s) { return [s.o, s.c, s.t, T.range(T.simplifie(s.p, eps), true)]; }); }
  function plieLibre() { var t = utiles(), eps = 0.7, r = plie(t, eps); while (JSON.stringify(r).length > 150000 && eps < 8) { eps *= 2; r = plie(t, eps); } return r; }
  function gardeBrouillon() { clearTimeout(brouillon); brouillon = setTimeout(sauveBrouillon, 900); }
  function sauveBrouillon() { clearTimeout(brouillon); brouillon = 0; if (F.lu) ecrire(CLEF, { f: F.papier, s: plieLibre(), i: F.id, a: age }); }
  function libre() {
    if (!F.lu) { F.lu = true; var b = lire(CLEF); try { var s = b.s.map(deplieTrait); if (s.every(Boolean)) { F.traits = s; F.n = s.length; F.papier = b.f === 'ardoise' ? 'ardoise' : 'blanc'; F.id = b.a === age && typeof b.i === 'string' ? b.i : null; F.age = b.a; } } catch (e) { /* pas de brouillon */ } }
    if (F.age !== age) { F.id = null; F.age = age; }
    V = null; S = null; atelier('libre'); parole('La feuille libre : dessine tout ce que tu veux !', '', ''); panneauLibre(); tailler(); reperes = []; toutRedessiner();
  }
  /* une idée : une forme déjà posée sur la feuille, à transformer. C'est un vrai trait de la feuille : il s'annule et se garde comme les autres. */
  var IDEES = [
    ['Un rond ! Que peut-il devenir ? Un visage, une roue, une planète… ou autre chose.', [T.E(500, 400, 170, 170)]], ['Un triangle ! Un toit, une oreille, une voile ? À toi d’inventer.', [T.G([[500, 220], [690, 560], [310, 560]], true)]],
    ['Deux ronds côte à côte. Des yeux ? Un vélo ? Des lunettes ?', [T.E(360, 420, 100, 100), T.E(640, 420, 100, 100)]], ['Une spirale. Un escargot, une sucette, un tourbillon… ?', [T.spirale(500, 400, 170, 3)]],
    ['Une vague. La mer, un serpent, des cheveux… ?', [T.V(200, 800, 420, 60, 3)]], ['Un pont. Un parapluie, un igloo, une tortue… ?', [T.C([[290, 500], [340, 350], [500, 280], [660, 350], [710, 500]])]],
    ['Un carré. Une maison, un robot, un cadeau… ?', [T.G([[350, 260], [650, 260], [650, 560], [350, 560]], true)]], ['Des zigzags. Des montagnes, une couronne, un dos de dragon… ?', [T.G([[220, 500], [320, 330], [420, 500], [520, 330], [620, 500], [720, 330], [800, 500]])]]
  ], rangIdee = Math.floor(Math.random() * IDEES.length);
  function idee() {
    if (course) return; var u = utiles(), n = 0; while (n < u.length && u[u.length - 1 - n].idee) n++;
    if (n && n === u.length) F.n -= n; else if (u.length) { ajouteLibre({ o: 'vide', p: [], id: F.id }); F.id = null; }      // l'idée d'avant, restée seule, laisse la place ; un vrai dessin attend sous la flèche Annuler
    var q = IDEES[rangIdee++ % IDEES.length], c = F.papier === 'ardoise' ? '#ffffff' : '#2b2140'; q[1].forEach(function (p) { ajouteLibre({ o: 'pinceau', c: c, t: 0, idee: true, p: T.reech(p, 14).map(function (z) { return [z[0], z[1], 0.75]; }) }); });
    reperes = []; rejoueLibre(); boutonsLibre(); son.clic(); mot(q[0], 6500);
  }
  function panneauLibre() {
    var noms = { crayon: 'Crayon', pinceau: 'Pinceau', craie: 'Craie', gomme: 'Gomme' }; function o(id, ico, nom, x) { return '<button type="button" class="outil" id="' + id + '" aria-label="' + nom + '" title="' + nom + '"' + (x || '') + '>' + D.ICO[ico] + '</button>'; }
    bas('<div class="rang serre">' + Object.keys(noms).map(function (n) { return o('o-' + n, n, noms[n]); }).join('') + o('papier', 'papier', 'Changer de papier') + '</div><div class="rang serre">' + COULEURS.map(function (h, i) { return '<button type="button" class="teinte" data-h="' + h + '" style="background:' + h + '" aria-label="' + NOMS[i] + '"></button>'; }).join('') + '</div><div class="rang serre">' + [10, 18, 28].map(function (d, i) { return '<button type="button" class="outil taille" data-t="' + i + '" aria-label="Trait ' + ['fin', 'moyen', 'gros'][i] + '"><i style="width:' + d + 'px;height:' + d + 'px"></i></button>'; }).join('') + o('defait', 'annuler', 'Annuler') + o('refait', 'refaire', 'Refaire') + '</div><div class="rang serre">' + bouton('idee', 'idee', 'Une idée', 'clair petit') + bouton('vie', 'rejouer', 'Donne-lui vie !', 'clair petit') + o('neuve', 'neuve', 'Nouvelle feuille') + bouton('garde', 'garder', 'Garder', 'vif petit') + o('enregistre', 'enregistrer', 'Enregistrer en image') + '</div>');
    Object.keys(noms).forEach(function (n) { clic('o-' + n, function () { F.o = n; son.clic(); boutonsLibre(); }); });
    Array.prototype.forEach.call(document.querySelectorAll('.teinte'), function (b) { b.onclick = function () { F.c = b.dataset.h; if (F.o === 'gomme') F.o = 'pinceau'; son.clic(); boutonsLibre(); }; });
    Array.prototype.forEach.call(document.querySelectorAll('.taille'), function (b) { b.onclick = function () { F.t = +b.dataset.t; son.clic(); boutonsLibre(); }; });
    clic('papier', function () { F.papier = F.papier === 'blanc' ? 'ardoise' : 'blanc'; if (F.papier === 'ardoise' && F.c === '#2b2140') { F.c = '#ffffff'; F.o = 'craie'; } else if (F.papier === 'blanc' && F.c === '#ffffff') F.c = '#2b2140'; son.clic(); fondLibre(cT, k * dpr, F.papier); gardeBrouillon(); boutonsLibre(); });
    clic('defait', function () { if (!F.n || course) return; F.n--; if (F.traits[F.n].o === 'vide') F.id = F.traits[F.n].id || null; son.clic(); rejoueLibre(); gardeBrouillon(); boutonsLibre(); });
    clic('refait', function () { if (F.n >= F.traits.length || course) return; F.n++; if (F.traits[F.n - 1].o === 'vide') F.id = null; son.clic(); rejoueLibre(); gardeBrouillon(); boutonsLibre(); });
    clic('neuve', function () { if (!utiles().length || course) return; ajouteLibre({ o: 'vide', p: [], id: F.id }); F.id = null; net(cV); mot('Nouvelle feuille ! Pour retrouver l’ancienne, touche la flèche Annuler.'); });
    clic('idee', idee); clic('vie', function () { var t = plieLibre(); if (!t.length) return mot('Dessine un trait ou deux, et il prendra vie !'); F.id = F.id || numero(); var r = { i: F.id, l: 'libre', d: Date.now(), f: F.papier, s: t }, e = accroche(age, r); sauveBrouillon(); son.bon(); voir(r, age); if (e) mot(e, 7000); });
    clic('garde', function () { var t = plieLibre(); if (!t.length) return mot('La feuille est encore vide. Dessine ce que tu veux !'); F.id = F.id || numero(); var e = accroche(age, { i: F.id, l: 'libre', d: Date.now(), f: F.papier, s: t }); if (!e) son.bon(); sauveBrouillon(); mot(e || 'Ton dessin est accroché dans ta galerie !', e ? 7000 : 0); });
    clic('enregistre', enregistrer); boutonsLibre();
  }
  function boutonsLibre() {
    if (!$('defait')) return; ['crayon', 'pinceau', 'craie', 'gomme'].forEach(function (n) { $('o-' + n).setAttribute('aria-pressed', F.o === n); });
    Array.prototype.forEach.call(document.querySelectorAll('.teinte'), function (b) { b.setAttribute('aria-pressed', b.dataset.h === F.c && F.o !== 'gomme'); }); Array.prototype.forEach.call(document.querySelectorAll('.taille'), function (b) { b.setAttribute('aria-pressed', +b.dataset.t === F.t); });
    $('defait').disabled = !F.n; $('refait').disabled = F.n >= F.traits.length;
  }

  /* ───────────── la galerie ───────────── */
  function galerie() {
    montrer('galerie'); var l = [4, 7, 9].reduce(function (r, a) { return r.concat(dessins(a).map(function (x) { return { r: x, a: a }; })); }, []).sort(function (x, y) { return (+y.r.d || 0) - (+x.r.d || 0); }), ul = $('tableaux'); ul.textContent = '';
    $('galerieTexte').textContent = typo(l.length ? 'Touche un tableau pour le voir bouger.' : 'Le mur est encore vide. Termine une leçon, ou garde un dessin de la feuille libre !'); if (age === 4) dire($('galerieTexte').textContent);
    l.forEach(function (z) { var r = z.r, m = deplie(r, z.a), li = document.createElement('li'), b = document.createElement('button'), c = document.createElement('canvas'), s = document.createElement('span'); b.type = 'button'; b.className = 'tableau'; s.textContent = m.libre ? 'Feuille libre' : typo(m.lecon.titre); if (m.libre) vignetteLibre(c, m); else vignette(c, m.J, { fini: true, choix: m.choix }); b.appendChild(c); b.appendChild(s); b.onclick = function () { son.clic(); voir(r, z.a); }; li.appendChild(b); ul.appendChild(li); });
  }
  function voir(r, serie) {        // serie : la série où le dessin est rangé ; l'enfant a pu monter depuis
    V = deplie(r, serie); if (!V) return galerie(); S = null; atelier('vue'); net(cV); net(cG); parole(V.libre ? 'Regarde : ton dessin se refait, puis il prend vie !' : V.lecon.anime, '', '', false);
    bas((V.libre ? '' : '<div class="savoir"><b>Tu te souviens ?</b>' + html(V.lecon.savoir) + '</div>') + '<div class="rang">' + (V.libre && F.id === r.i ? bouton('continue', 'pinceau', 'Continuer', 'vif') : '') + bouton('anime', 'rejouer', V.libre ? 'Revoir' : 'Animer', 'petit') + bouton('enregistre', 'enregistrer', 'Enregistrer', 'clair petit') + bouton('galer', 'garder', 'Ma galerie', 'clair petit') + bouton('ote', 'decrocher', 'Décrocher', 'clair petit') + '</div>');
    clic('continue', function () { son.clic(); libre(); }); clic('anime', lancerVie); clic('enregistre', enregistrer); clic('galer', function () { son.clic(); galerie(); });
    clic('ote', function () { var b = $('ote'); if (b.dataset.sur) { decroche(serie, r.i); if (F.id === r.i) F.id = null; galerie(); mot('Le dessin est décroché.'); return; } b.dataset.sur = 1; b.classList.add('danger'); b.lastChild.textContent = typo('Le jeter pour toujours ?'); b.setAttribute('aria-label', 'Le jeter pour toujours ? Touche encore pour confirmer.'); son.aide(); if (age === 4) dire('Le jeter pour toujours ? Touche encore pour confirmer.'); setTimeout(function () { if (b.isConnected) { delete b.dataset.sur; b.classList.remove('danger'); b.lastChild.textContent = 'Décrocher'; b.setAttribute('aria-label', 'Décrocher'); } }, 5000); });
    tailler(); if (CALME.matches) { V.fini = true; imageVue(); } else lancerVie();
  }

  /* ───────────── la fête, brève ───────────── */
  var fete = 0;
  function finFete() { cancelAnimationFrame(fete); var c = $('fete'); c.getContext('2d').clearRect(0, 0, c.width, c.height); }
  function confettis() {
    if (CALME.matches) return; var c = $('fete'), x = c.getContext('2d'), L = c.width = innerWidth, H = c.height = innerHeight, t0 = 0, g = [], i; for (i = 0; i < 90; i++) g.push([L * (0.2 + 0.6 * Math.random()), H * 0.35, (Math.random() - 0.5) * 700, -300 - 420 * Math.random(), 6 + 9 * Math.random(), ['#f2603c', '#ffc52e', '#2f9fd6', '#5fbf73', '#a26be0'][i % 5], Math.random() * 6]);
    cancelAnimationFrame(fete); fete = requestAnimationFrame(function pas(t) { if (!t0) t0 = t; var s = (t - t0) / 1000; x.clearRect(0, 0, L, H); if (s > 2.3) return; g.forEach(function (q) { x.save(); x.globalAlpha = Math.min(1, 2.3 - s); x.translate(q[0] + q[2] * s, q[1] + q[3] * s + 480 * s * s); x.rotate(q[6] + 5 * s); x.fillStyle = q[5]; x.fillRect(-q[4] / 2, -q[4] / 3, q[4], q[4] * 0.66); x.restore(); }); fete = requestAnimationFrame(pas); });
  }

  /* ───────────── commandes ───────────── */
  function toutArreter() { arreterVie(); stopDemo(); clearTimeout(attente); clearTimeout(palir); taire(); frottement(-1); course = null; if (brouillon) sauveBrouillon(); }
  function boutonSon() { $('son').setAttribute('aria-pressed', !mem.son); $('son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').onclick = function () { mem.son = !mem.son; noter(); boutonSon(); if (mem.son) son.clic(); else { taire(); frottement(-1); } };
  $('redire').onclick = function () { if (!mem.son) return mot('Le son est coupé : touche le haut-parleur.'); dire(aDire); };
  $('maison').onclick = function () { son.clic(); if (ecran === 'carte') { document.body.dataset.age = ''; montrer('accueil'); } else carte(age); };
  $('versLibre').innerHTML = D.ICO.pinceau + '<span>Feuille libre</span>'; $('versGalerie').innerHTML = D.ICO.garder + '<span>Ma galerie</span>';
  $('versPapier').innerHTML = '<svg viewBox="0 0 24 24" width="30" height="30" stroke="currentColor" stroke-width="2.4" stroke-linejoin="round" aria-hidden="true"><path d="M4 8h4l1.5-2.5h5L16 8h4v11H4z" fill="none"/><circle cx="12" cy="13" r="3.2" fill="none"/></svg><span>Sur du papier</span>';
  $('versLibre').onclick = function () { son.clic(); libre(); }; $('versGalerie').onclick = function () { son.clic(); galerie(); };
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.onclick = function () { son.clic(); carte(serieDe(+b.dataset.age)); }; });
  $('plusFacile').onclick = function () { son.clic(); carte(age === 9 ? 7 : 4); }; $('plusDifficile').onclick = function () { son.clic(); carte(age === 4 ? 7 : 9); };
  document.addEventListener('visibilitychange', function () { if (document.hidden) { taire(); stopDemo(); clearTimeout(attente); frottement(-1); if (brouillon) sauveBrouillon(); if (ac && ac.state === 'running') ac.suspend(); } else if (mode === 'lecon' && S && S.phase === 'dessin') patiente(); });
  window.addEventListener('pagehide', function () { if (brouillon) sauveBrouillon(); });
  document.addEventListener('keydown', function (e) { if ((e.ctrlKey || e.metaKey) && !e.shiftKey && e.key.toLowerCase() === 'z' && ecran === 'atelier') { e.preventDefault(); var b = $('defait') || $('annule'); if (b && !b.disabled) b.click(); } });
  $('taches').innerHTML = D.taches(); $('chevalet').innerHTML = D.chevalet(); $('herosFusain').innerHTML = $('fusain').innerHTML = D.fusain(); boutonSon();
  // pour les vérifications automatiques (outils/jouer.js)
  window.__atelier = { S: function () { return S; }, F: F, V: function () { return V; }, k: function () { return k; }, mode: function () { return mode; }, restantes: function () { return restantes(); }, course: function () { return course; }, vie: function () { return vie; }, demo: function () { return demo; }, dessins: dessins };
})();
