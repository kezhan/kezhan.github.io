// L'internet malin : le jeu. Les missions sont dans donnees.js, les dessins dans dessins.js.
// Ici : la mémoire, les sons, la voix, les écrans, le doigt (glisser ou toucher), et un petit moteur par sorte de manche :
// T.tri, T.choix, T.poser, T.reseau, T.fenetre, T.maison, T.gestes, T.ordre, T.mots, T.passe, T.enquete, T.photo, T.page, T.texte, T.robot.
// Chaque moteur a debut(d) (dessine), place(w, h) (range tout dans la scène, à chaque changement de taille), clic(bouton) et solution() (pour les essais).
// Rien ne sort du navigateur ; l'enfant n'écrit jamais rien.
(function () {
  'use strict';
  var M = window.Internet, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var TOUT = /[?&]tout\b/.test(location.search);                       // ?tout : toutes les missions ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];    // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);                   // ?presse : attentes raccourcies (pour les essais)
  var CLE = 'internet-malin-v1';

  /* ═════════ la mémoire (dans ce navigateur seulement) ═════════ */
  var memo = { fait: { 4: [], 7: [], 9: [] }, or: { 4: [], 7: [], 9: [] }, muet: false };
  function connus(t, a) { return (Array.isArray(t) ? t : []).filter(function (id, i, l) { return l.indexOf(id) === i && M.MISSIONS[a].some(function (m) { return m.id === id; }); }); }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      [4, 7, 9].forEach(function (a) {
        memo.fait[a] = connus(lu.fait && lu.fait[a], a);
        memo.or[a] = connus(lu.or && lu.or[a], a).filter(function (id) { return memo.fait[a].indexOf(id) >= 0; });
      });
      memo.muet = lu.muet === true;
    }
  } catch (e) { /* mémoire abîmée ou interdite : on commence une nouvelle partie */ }
  /* ═════════ le niveau suit l'enfant (joueurs.js) ; NIVEAUX : le cran où chaque mission devient facile ═════════ */
  var JR = window.Joueurs, NIVEAUX = { 4: [3, 3.3, 3.6, 3.9, 4.2, 4.5, 4.8, 5.2, 5.6], 7: [6, 6.2, 6.4, 6.6, 6.8, 7, 7.2, 7.5, 7.8, 8.1, 8.4, 8.6], 9: [8.8, 9, 9.3, 9.6, 9.9, 10.2, 10.6, 11, 11.4, 11.8, 12.4] }, avances = {}, loin = 0;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= M.MISSIONS[a].length; }
  function serieDe(porte) { return porte === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length > 0) ? 9 : porte; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return borne((avances[porte] || 0) - (a === 9 ? M.MISSIONS[7].length : 0), 0, M.MISSIONS[a].length - 1);
  }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* le jeu marche sans mémoire */ } }

  /* ═════════ les sons (Web Audio) et la voix ═════════ */
  var ctx = null;
  function audio() {
    if (memo.muet) return;
    try { if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) ctx = new A(); } if (ctx && ctx.state === 'suspended') ctx.resume(); } catch (e) { ctx = null; }
  }
  function note(f, quand, dur, type, vol, vers) {
    if (memo.muet || !ctx || document.hidden) return;
    var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.12, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + 0.05);
  }
  function tinte(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.6, 'sine', vol * 0.35); }
  var sons = {
    tic: function () { note(1250, 0, 0.04, 'triangle', 0.06); },
    prend: function () { note(520, 0, 0.07, 'sine', 0.09, 700); },
    pose: function () { note(300, 0, 0.12, 'sine', 0.16, 560); note(840, 0.07, 0.1, 'sine', 0.06); },
    vol: function () { note(640, 0, 0.13, 'sine', 0.08, 960); note(880, 0.1, 0.13, 'sine', 0.06, 1240); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.08); note(330, 0.14, 0.24, 'sine', 0.08); },
    oui: function () { tinte(784, 0, 0.45, 0.09); tinte(1046.5, 0.1, 0.45, 0.09); tinte(1318.5, 0.2, 0.8, 0.09); },
    cloche: function () { tinte(1568, 0, 1, 0.12); tinte(1318.5, 0.28, 1.1, 0.12); },
    fenetre: function () { note(500, 0, 0.09, 'triangle', 0.08); note(760, 0.1, 0.13, 'triangle', 0.08); },
    crac: function () { note(190, 0, 0.28, 'sawtooth', 0.06, 60); note(1400, 0, 0.05, 'square', 0.03); },
    houhou: function () { note(430, 0, 0.24, 'sine', 0.14, 380); note(430, 0.36, 0.5, 'sine', 0.15, 350); },
    robot: function () { [440, 660, 550, 770].forEach(function (f, i) { note(f, i * 0.09, 0.07, 'square', 0.03); }); },
    bravo: function () { var x = 0.05; [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1318.5, 3]].forEach(function (k) { tinte(k[0], x, k[1] * 0.3, 0.09); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; }); }
  };
  var voix = null, synth = null;
  try { synth = window.speechSynthesis && window.SpeechSynthesisUtterance ? window.speechSynthesis : null; } catch (e) { synth = null; }
  function choisirVoix() { try { var v = synth.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; } }
  function taire() { try { if (synth) synth.cancel(); } catch (e) { /* rien */ } }
  function dire(txt, force) {
    if (txt) jeu.parle = txt;
    if (memo.muet || !synth || !txt || (age !== 4 && !force)) return;          // à 7 ans on lit ; la voix ne vient que si on touche la chouette
    try {
      synth.cancel(); var net = String(txt).replace(/[«»\u2060]/g, '').replace(/\bHa ha\b/g, 'Ha, ha'), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, net) : net);      // Langues.dit : une autre langue retrouve la phrase écrite, guillemets compris
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1; if (voix) u.voice = voix; synth.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ═════════ petits outils ═════════ */
  var minuteries = [], tour = 0;                                        // tour change dès qu'on quitte la manche : plus rien d'ancien ne s'exécute
  function plusTard(f, ms) { var t = tour; minuteries.push(setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 160) : ms)); }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function attr(s) { return String(s).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function anime(elt, cls) { if (!elt || !elt.classList) return; elt.classList.remove(cls); void elt.getBoundingClientRect(); elt.classList.add(cls); }
  function im(nom, plus) { return '<span class="im' + (plus || '') + '">' + D.un(nom) + '</span>'; }
  function photo(nom) { return '<span class="im"><span class="photo" style="display:block"><img alt="" src="' + D.photo(nom) + '"></span></span>'; }
  function dessin(nom) { return '<span class="im"><span class="papier" style="display:block">' + D.un(nom) + '</span></span>'; }
  function eclats(elt, k) {
    if (CALME.matches || !elt) return;
    var r = elt.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, c = ['#ff6f61', '#ffcf4a', '#6cc47a', '#4f9fe8', '#ff9ebb'];
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, q = 50 + Math.random() * 110; e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = c[i % 5];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * q) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * q - 40) + 'px'); document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 820, e);
    }
  }
  // poser une boîte dans la scène
  function cadre(elt, x, y, w, h) { if (!elt) return; var s = elt.style; s.left = Math.round(x) + 'px'; s.top = Math.round(y) + 'px'; s.width = Math.floor(w) + 'px'; s.height = Math.floor(h) + 'px'; }
  // la meilleure grille pour n cases dans w sur h. o : rmin, rmax (largeur / hauteur), wmax, hmax, cols, jeu
  function grille(n, w, h, o) {
    var mieux = null, g = o.jeu === undefined ? 12 : o.jeu;
    for (var c = 1; c <= n; c++) {
      if (o.cols && c !== o.cols) continue;
      var l = Math.ceil(n / c), a = (w - g * (c - 1)) / c, b = (h - g * (l - 1)) / l; if (a <= 0 || b <= 0) continue;
      a = Math.min(a, b * (o.rmax || 99), o.wmax || 9999); b = Math.min(b, a / (o.rmin || 0.01), o.hmax || 9999);
      var note0 = a * b * (n % c && c < n ? 0.74 : 1); if (!mieux || note0 > mieux.note) mieux = { note: note0, cols: c, lignes: l, w: Math.floor(a), h: Math.floor(b) };
    }
    return mieux;
  }
  // ranger les enfants d'une zone en grille, puis ajuster les textes
  function ranger(zone, x, y, w, h, o) {
    if (!zone || !zone.children.length) return;
    var k = Array.prototype.slice.call(zone.children), g = grille(k.length, w - 6, h - 6, o), j = o.jeu === undefined ? 12 : o.jeu;
    cadre(zone, x, y, w, h); zone.style.gap = j + 'px'; zone.style.padding = '0 ' + Math.max(0, Math.floor((w - (g.w * g.cols + j * (g.cols - 1)) - 2) / 2)) + 'px';
    k.forEach(function (e) { e.style.width = g.w + 'px'; e.style.height = g.h + 'px'; e.style.setProperty('--l', Math.round(Math.min(g.h * 0.8, g.w * 0.3)) + 'px'); });
    memeTaille(k, o.f || 24, o.fmin || 12);
    return g;
  }
  // la même taille d'écriture pour toutes les boîtes d'un groupe : la plus grande qui tient partout
  function deborde(e) { if (e.scrollHeight > e.clientHeight + 1 || e.scrollWidth > e.clientWidth + 1) return true; return $$('.mot, b, small, .fente', e).some(function (m) { return m.scrollWidth > m.clientWidth + 1 && m.clientWidth > 0; }); }
  function memeTaille(l, max, min) {
    l = l.filter(function (e) { return e.textContent.trim() && e.clientWidth; }); if (!l.length) return;
    var grand = Math.min(innerWidth, innerHeight) >= 700, f = Math.round(max * borne(Math.min(innerWidth, innerHeight * 1.45) / 1000, grand ? 1.15 : 0.8, 1.25)), k;      // une tablette debout écrit aussi gros que couchée
    for (; f > min; f--) { l.forEach(function (e) { e.style.setProperty('--f', f + 'px'); }); for (k = 0; k < l.length; k++) if (deborde(l[k])) break; if (k === l.length) return; }
    l.forEach(function (e) { e.style.setProperty('--f', min + 'px'); });
  }

  /* ═════════ les écrans ═════════ */
  var age = 4, missions = M.MISSIONS[4];
  var jeu = { m: null, k: -1, i: 0, d: null, T: null, S: null, erreurs: 0, suite: 0, gagnee: false, bloque: false, vus: {}, rnd: Math.random, parle: '', quand: 0 };
  var scene = $('#scene'), texte = $('#texte'), btnSuite = $('#suite');
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; taire(); lacher(true); jeu.T = null; jeu.d = null; jeu.bloque = false; $$('.dodo').forEach(function (e) { e.remove(); }); }
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#retour').hidden = nom === 'jeu' || nom === 'fete'; $('#maison').hidden = nom === 'accueil'; $('#redire').hidden = nom !== 'jeu' && !(age === 4 && (nom === 'carte' || nom === 'fete')); $('#ou').hidden = nom !== 'jeu'; $('#parents').hidden = nom !== 'carte';
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function grade() { var q = memo.fait[age].length / missions.length; return M.TITRES[q >= 1 ? 3 : q >= 0.6 ? 2 : q >= 0.3 ? 1 : 0]; }

  function accueil() {
    toutArreter();
    [4, 7].forEach(function (a) { $('#age' + a + ' em').textContent = memo.fait[a].length ? memo.fait[a].length + ' / ' + M.MISSIONS[a].length + ' tournées' : 'Nouvelle partie'; });
    montrer('accueil'); lettres();
  }
  // les lettres circulent dans les câbles de la ville : quelques voyages, puis tout se repose
  function lettres() {
    var v = $('#ville svg'); if (!v) return; $$('.voyage', v).forEach(function (e) { e.remove(); });
    if (CALME.matches || !v.animate) return;
    $$('.fil', v).forEach(function (f, i) {
      if (i % 2 === 1 && i !== 5) return;
      var L = f.getTotalLength(), pts = [], k, q; for (k = 0; k <= 16; k++) { q = f.getPointAtLength(L * k / 16); pts.push({ transform: 'translate(' + q.x.toFixed(1) + 'px,' + (q.y - 4).toFixed(1) + 'px)', opacity: k === 0 || k === 16 ? 0 : 1 }); }
      var g = document.createElementNS('http://www.w3.org/2000/svg', 'g'); g.setAttribute('class', 'voyage'); g.innerHTML = D.lettre; $('g', v).appendChild(g);
      g.animate(pts, { duration: 2600, delay: i * 420, iterations: 5, fill: 'both' });
    });
  }
  function choisirAge(a) { age = a; missions = M.MISSIONS[a]; document.body.dataset.age = a; document.body.dataset.serie = a; carte(null, true); dire(memo.fait[a].length ? 'Quelle maison veux-tu visiter ?' : 'Hou-hou ! Je suis la chouette facteur. Touche la maison qui brille.'); }
  function carte(nouveau, muet) {
    toutArreter(); loin = dAvance(age); $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(TOUT || finie(7) || memo.fait[9].length > 0 || cran() >= 8.8); var prochain = -1; missions.forEach(function (m, i) { if (prochain < 0 && !estFait(m)) prochain = i; });
    $('#missions').innerHTML = missions.map(function (m, i) {
      var fait = estFait(m), or = memo.or[age].indexOf(m.id) >= 0, etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
      return '<button type="button" class="mission ' + etat + (nouveau === m.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') + ' aria-label="' + (i + 1) + '. ' + attr(m.nom) + (fait ? ' (réussie)' : etat === 'ferme' ? ' (pas encore ouverte)' : '') + '">' +
        '<span class="im">' + D.svg(D.logis(i, m.teinte, etat, m.ico)) + '<span class="num">' + (i + 1) + '</span>' + (fait ? '<span class="timbre">' + timbre(or) + '</span>' : '') + (i === prochain ? '<span class="ici">' + D.tete('joie') + '</span>' : '') + '</span><span class="nom">' + m.nom + '</span></button>';
    }).join('');
    $('#grade').textContent = grade(); $('#compte').textContent = memo.fait[age].length + ' / ' + missions.length + ' timbres';
    montrer('carte'); placerCarte();
    var b = $('#missions .prochain') || $('#missions .mission'); if (b) b.focus({ preventScroll: true });
    if (age === 4 && !muet) dire(prochain < 0 ? 'Quelle maison veux-tu visiter ?' : 'Touche la maison qui brille.');
  }
  function timbre(or) { var s = '', i, a; for (i = 0; i < 20; i++) { a = i * Math.PI / 10; s += '<circle cx="' + (50 + 42 * Math.cos(a)).toFixed(1) + '" cy="' + (50 + 42 * Math.sin(a)).toFixed(1) + '" r="7" fill="#fff" stroke="none"/>'; } return D.svg('<circle cx="50" cy="50" r="46" fill="#fff"/>' + s + '<circle cx="50" cy="50" r="36" fill="' + (or ? '#ffcf4a' : '#6cc47a') + '"/>' + (or ? D.etoile(50, 52, 24, '#fff') : '<path d="M33 51l12 12 23-25" fill="none" stroke="#fff" stroke-width="9"/>')); }
  function placerCarte() {
    var p = $('#plan'), W = p.clientWidth, H = p.clientHeight, l = $$('.mission'), n = l.length; if (!W || !H) return;
    var g = grille(n, W, H, { rmin: 0.8, rmax: 1.25, jeu: Math.max(8, Math.min(W, H) * 0.02), hmax: 235 }), jx = (W - g.w * g.cols) / (g.cols + 1), jy = (H - g.h * g.lignes) / (g.lignes + 1), pts = [];
    l.forEach(function (e, i) {
      var r = Math.floor(i / g.cols), c = i % g.cols; if (r % 2) c = g.cols - 1 - c;              // en serpent : le câble ne se croise pas
      var x = jx + c * (g.w + jx), y = jy + r * (g.h + jy);
      cadre(e, x, y, g.w, g.h); pts.push([x + g.w / 2, y + g.h * 0.42]);
    });
    $('#missions').style.setProperty('--f', borne(g.w / 9.5, 13, 21) + 'px');
    var d = 'M' + pts[0].join(' '), fait = memo.fait[age].length, i, bouts = [];
    for (i = 1; i < pts.length; i++) { var a = pts[i - 1], b = pts[i], horiz = Math.abs(a[1] - b[1]) < 4, mx = (a[0] + b[0]) / 2, my = Math.max(a[1], b[1]) + (horiz ? g.h * 0.2 : 0); bouts.push(horiz ? 'M' + a.join(' ') + 'Q' + mx + ' ' + my + ' ' + b.join(' ') : 'M' + a.join(' ') + 'L' + b.join(' ')); }
    $('#fils').setAttribute('viewBox', '0 0 ' + W + ' ' + H);
    $('#fils').innerHTML = '<g fill="none" stroke-linecap="round"><path d="' + bouts.join('') + '" stroke="#2a2350" stroke-width="9"/>' + bouts.map(function (b, i) { return '<path d="' + b + '" stroke="' + (estFait(missions[i]) ? '#ffcf4a' : '#8a7fc4') + '" stroke-width="4"/>'; }).join('') + '</g>';
  }

  function majPts() { $('#pts').innerHTML = jeu.m.manches.map(function (x, i) { return '<i class="' + (i < jeu.i ? 'ok' : i === jeu.i ? 'ici' : '') + '"></i>'; }).join(''); }
  function humeur(h) { $('#tete').innerHTML = D.tete(h); }
  // ce que dit la chouette : '' (la consigne), 'aide' (une erreur, et pourquoi), 'info' (une remarque), 'su' (ce qu'on a appris)
  function poser(t, cls, muet) { t = M.typo(t || ''); texte.textContent = t; texte.className = cls || ''; if (muet) jeu.parle = t; else dire(t); placer(); }
  function lancer(k) {
    toutArreter(); jeu.m = missions[k]; jeu.k = k; jeu.i = 0; jeu.erreurs = 0; jeu.vus = {};
    jeu.rnd = GRAINE ? M.alea(+GRAINE * 1000 + age * 100 + k) : Math.random;
    $('#titre').textContent = jeu.m.nom; montrer('jeu'); manche();
  }
  function manche() {
    toutArreter();
    var d = M.concret(jeu.m.manches[jeu.i], jeu.rnd, jeu.vus); jeu.d = d; jeu.gagnee = false; jeu.suite = 0; jeu.S = {}; jeu.T = T[d.t]; jeu.quand = Date.now();
    btnSuite.hidden = true; scene.innerHTML = ''; scene.className = 't-' + d.t + (d.genre ? ' g-' + d.genre : ''); majPts(); humeur('');
    var plus = jeu.plus = jeu.T.debut(d) || ''; poser(d.txt, '', true); placer(); dire(d.txt + (plus ? ' ' + plus : ''));
  }
  function placer() { if (jeu.T && jeu.d && document.body.dataset.ecran === 'jeu') { var w = scene.clientWidth, h = scene.clientHeight; if (w > 40 && h > 40) jeu.T.place(w, h, jeu.d); } }
  function faute(aide, elt) {
    jeu.erreurs++; jeu.suite++; sons.oups(); anime(elt, 'non'); humeur('oups'); poser(aide || 'Pas tout à fait. Essaie encore !', 'aide');
    if (jeu.suite >= 2 && jeu.T.indice) { var b = jeu.T.indice(jeu.d); $$('.indice', scene).forEach(function (e) { e.classList.remove('indice'); }); if (b) anime(b, 'indice'); }     // deux erreurs de suite : la bonne place remue
    plusTard(function () { if (!jeu.gagnee) humeur(''); }, 1500);
  }
  function juste() { jeu.suite = 0; $$('.indice', scene).forEach(function (e) { e.classList.remove('indice'); }); if (texte.className === 'aide') poser(jeu.d.txt, '', true); }
  function gagne(elt, savoir) {
    if (jeu.gagnee) return; jeu.gagnee = true; jeu.bloque = false; jeu.quand = Date.now(); sons.oui(); humeur('joie'); eclats(elt || scene, 16);
    btnSuite.hidden = false; poser(savoir || jeu.d.savoir, 'su', age === 4); if (age === 4) dire((savoir || jeu.d.savoir) + ' Touche la flèche pour continuer.'); btnSuite.focus({ preventScroll: true });
  }
  function suivante() { if (!jeu.gagnee || Date.now() - jeu.quand < (PRESSE ? 60 : 450)) return; jeu.i++; if (jeu.i >= jeu.m.manches.length) feter(); else manche(); }     // un double toucher ne saute rien

  /* ═════════ le doigt : glisser une pièce mobile, ou la toucher puis toucher sa place. Un seul doigt compte. ═════════ */
  var main = null;
  function lacher(sec) {
    if (!main) return; var m = main; main = null; m.e.classList.remove('tenu'); $$('.dessus', scene).forEach(function (e) { e.classList.remove('dessus'); });
    if (!sec) { m.e.classList.add('retour'); setTimeout(function () { m.e.classList.remove('retour'); }, 240); } m.e.style.transform = '';
  }
  function cibleSous(x, y, e) {
    var r0 = e.getBoundingClientRect(), pts = [[x, y], [r0.left + r0.width / 2, r0.top + r0.height / 2]], mieux = null, dist = 1e9;
    $$('.cible', scene).forEach(function (c) { var r = c.getBoundingClientRect(); pts.forEach(function (q, i) { var marge = i ? 0 : 18; if (q[0] > r.left - marge && q[0] < r.right + marge && q[1] > r.top - marge && q[1] < r.bottom + marge) { var d = Math.hypot(q[0] - r.left - r.width / 2, q[1] - r.top - r.height / 2) + i * 40; if (d < dist) { dist = d; mieux = c; } } }); });
    return mieux;
  }
  scene.addEventListener('pointerdown', function (ev) {
    var e = ev.target.closest && ev.target.closest('.mobile'); if (!e || main || (ev.button && ev.pointerType === 'mouse') || jeu.gagnee || jeu.bloque) return;
    audio(); main = { id: ev.pointerId, e: e, x: ev.clientX, y: ev.clientY, bouge: false, seuil: ev.pointerType === 'mouse' ? 6 : 12 }; e.classList.remove('retour');
    try { e.setPointerCapture(ev.pointerId); } catch (x) { /* rien */ }
  });
  scene.addEventListener('pointermove', function (ev) {
    if (!main || ev.pointerId !== main.id) return; var dx = ev.clientX - main.x, dy = ev.clientY - main.y;
    if (!main.bouge) { if (Math.hypot(dx, dy) < main.seuil) return; main.bouge = true; choisir(null); main.e.classList.remove('non', 'pop'); main.e.classList.add('tenu'); sons.prend(); }
    main.e.style.transform = 'translate(' + dx + 'px,' + dy + 'px) rotate(-3deg)';
    var c = cibleSous(ev.clientX, ev.clientY, main.e); $$('.dessus', scene).forEach(function (z) { if (z !== c) z.classList.remove('dessus'); }); if (c) c.classList.add('dessus');
  });
  scene.addEventListener('pointerup', function (ev) {
    if (!main || ev.pointerId !== main.id) return; var m = main;
    if (!m.bouge) { lacher(true); toucherMobile(m.e); return; }
    var c = cibleSous(ev.clientX, ev.clientY, m.e); lacher(false); if (c && jeu.T && jeu.T.depose && !jeu.bloque && !jeu.gagnee) jeu.T.depose(m.e, c, jeu.d);
  });
  ['pointercancel', 'lostpointercapture'].forEach(function (n) { scene.addEventListener(n, function (ev) { if (main && ev.pointerId === main.id) lacher(false); }); });
  function choisi() { return $('.mobile.choisi', scene); }
  function choisir(e) { $$('.choisi', scene).forEach(function (x) { x.classList.remove('choisi'); }); $$('.cible', scene).forEach(function (c) { c.classList.toggle('appel', !!e && !c.classList.contains('plein')); }); if (e) { e.classList.add('choisi'); sons.prend(); } }
  function toucherMobile(e) { if (!jeu.T || jeu.gagnee || jeu.bloque) return; if (jeu.T.touche) { jeu.T.touche(e, jeu.d); return; } choisir(choisi() === e ? null : e); if (age === 4) dire(e.getAttribute('aria-label')); }

  var T = {};
  /* ═════════ tri : une carte à la fois, vers l'une des deux boîtes ═════════ */
  T.tri = {
    debut: function (d) {
      jeu.S = { k: 0 };
      scene.innerHTML = d.bacs.map(function (b) { return '<button type="button" class="cible bac" data-b="' + b.id + '">' + im(b.img) + '<span class="mot">' + b.mot + '</span></button>'; }).join('') + '<div class="reste" aria-hidden="true"></div>';
      this.carte(d); return age === 4 ? d.items[0].mot : '';
    },
    carte: function (d) {
      var S = jeu.S, it = d.items[S.k], e = $('.carte', scene); if (e) e.remove();
      scene.insertAdjacentHTML('beforeend', '<button type="button" class="mobile carte" aria-label="' + attr(it.mot) + '">' + (it.photo ? photo(it.photo) : it.bac === 'dessin' ? dessin(it.img) : im(it.img)) + (it.photo || it.bac === 'dessin' ? '' : '<span class="mot">' + it.mot + '</span>') + '</button>');
      $('.reste', scene).innerHTML = d.items.map(function (x, i) { return '<i class="' + (i < S.k ? 'ok' : '') + '"></i>'; }).join(''); placer(); anime($('.carte', scene), 'pop');
    },
    place: function (w, h) {
      var b = $$('.bac', scene), c = $('.carte', scene), r = $('.reste', scene), g;
      if (w > h * 1.15) {                                                     // couché : une boîte de chaque côté de la carte
        var lb = Math.min(w * 0.26, h * 0.8, 290), hb = Math.min(h * 0.72, lb * 1.12), lc = Math.min(w - 2 * lb - w * 0.06, h * 1.05, 460), hc = Math.min(h - 34, lc * 0.98); g = Math.min((w - 2 * lb - lc) / 4, 60);
        var x0 = (w - 2 * lb - lc - 2 * g) / 2; cadre(b[0], x0, (h - hb) / 2, lb, hb); cadre(c, x0 + lb + g, (h - 22 - hc) / 2, lc, hc); cadre(b[1], x0 + lb + 2 * g + lc, (h - hb) / 2, lb, hb); cadre(r, 0, h - 18, w, 18);
      } else {
        var hc2 = Math.min(h * 0.56, w * 0.8), hb2 = Math.min(h - hc2 - 48, w * 0.46), l2 = Math.min((w - 14) / 2, 330), y = (h - hc2 - hb2 - 44) / 2; cadre(c, (w - Math.min(w, hc2 * 1.1)) / 2, y, Math.min(w, hc2 * 1.1), hc2); cadre(r, 0, y + hc2 + 12, w, 18);
        cadre(b[0], w / 2 - 6 - l2, y + hc2 + 40, l2, hb2); cadre(b[1], w / 2 + 6, y + hc2 + 40, l2, hb2);
      }
      memeTaille(b, 25, 13); if (c) memeTaille([c], 30, 14);
    },
    range: function (b, d) {
      var S = jeu.S, it = d.items[S.k]; if (jeu.bloque || jeu.gagnee || !it) return;
      if (b.dataset.b !== it.bac) { faute(it.aide, $('.carte', scene)); return; }
      jeu.bloque = true; S.k++; sons.pose(); anime(b, 'pop'); juste(); $('.carte', scene).style.visibility = 'hidden'; eclats(b, 6); var moi = this;
      plusTard(function () { jeu.bloque = false; if (S.k >= d.items.length) { $('.reste', scene).innerHTML = d.items.map(function () { return '<i class="ok"></i>'; }).join(''); $('.carte', scene).remove(); scene.insertAdjacentHTML('beforeend', '<span class="im carte fini">' + D.entiere('joie', { ailes: 'haut' }) + '</span>'); gagne(b); return; } moi.carte(d); if (age === 4) dire(d.items[S.k].mot); }, 420);
    },
    depose: function (e, c, d) { this.range(c, d); },
    touche: function (e, d) { if (age === 4) dire(d.items[jeu.S.k].mot); anime(e, 'pop'); sons.tic(); $$('.bac', scene).forEach(function (b) { anime(b, 'indice'); }); },
    clic: function (b, d) { if (b.classList.contains('bac')) this.range(b, d); },
    indice: function (d) { return $('.bac[data-b="' + d.items[jeu.S.k].bac + '"]', scene); },
    solution: function (d) { var it = d.items[jeu.S.k]; return it ? { sorte: 'tri', piece: '.carte', bon: '.bac[data-b="' + it.bac + '"]', faux: '.bac:not([data-b="' + it.bac + '"])' } : { sorte: 'attend' }; }
  };

  /* ═════════ choix : une question, une seule bonne réponse ═════════ */
  T.choix = {
    debut: function (d) {
      var tuiles = d.options.some(function (o) { return o.img || o.photo; }), h = '';
      if (d.presents) h = '<div class="boite vitrine file">' + d.presents.map(function (k) { return '<span><span class="colis" style="display:block">' + colis() + '</span><b>' + k + '</b></span>'; }).join('') + '</div>';
      else if (d.img) h = '<div class="boite vitrine">' + im(d.img) + '</div>';
      scene.innerHTML = h + '<div class="zone ' + (tuiles ? 'tuiles' : d.chiffres ? 'chiffres' : 'lignes') + '">' + d.options.map(function (o, k) { return '<button type="button" class="option" data-k="' + k + '" aria-label="' + attr(o.nom || o.mot) + '">' + (o.photo ? photo(o.photo) : o.img ? (d.txt.indexOf('vivre') > 0 ? dessin(o.img) : im(o.img)) : '') + (o.mot ? '<span class="mot">' + o.mot + '</span>' : '') + '</button>'; }).join('') + '</div>';
      return age === 4 && tuiles && d.options[0].mot ? d.options.map(function (o) { return o.mot; }).join(' Ou bien : ') : '';     // à 4 ans, on ne sait pas lire les réponses
    },
    place: function (w, h, d) {
      var v = $('.vitrine', scene), z = $('.zone', scene), n = d.options.length, tuiles = z.classList.contains('tuiles'), couche = w > h * 1.1;
      var o = tuiles ? { rmin: 0.8, rmax: 1.25, wmax: 340, f: 27 } : d.chiffres ? { rmin: 0.9, rmax: 1.5, wmax: 190, f: 30 } : { cols: 1, rmin: 2.6, hmax: 120, wmax: 640, f: 26 };
      if (!v) { ranger(z, 0, 0, w, h, o); return; }
      if (d.presents) { var hv = h * 0.6; cadre(v, 0, 0, w, hv); var g = grille(d.presents.length, w - 12, hv - 8, { rmin: 0.95, rmax: 1.05, jeu: 10, hmax: 150 }); v.style.padding = '0 ' + Math.floor((w - g.w * g.cols - 10 * (g.cols - 1) - 2) / 2) + 'px'; $$('span', v).forEach(function (s) { if (s.parentNode === v) { s.style.width = g.w + 'px'; s.style.height = g.h + 'px'; $('b', s).style.fontSize = g.h * 0.36 + 'px'; } }); ranger(z, 0, hv + 8, w, h - hv - 8, o); return; }
      if (couche) { var lv = Math.min(w * 0.3, h * 0.8); cadre(v, 0, (h - lv) / 2, lv, lv); ranger(z, lv + 16, 0, w - lv - 16, h, o); }
      else { var hh = Math.min(h * 0.36, w * 0.7); cadre(v, (w - hh) / 2, 0, hh, hh); ranger(z, 0, hh + 12, w, h - hh - 12, o); }
    },
    clic: function (b, d) {
      if (!b.classList.contains('option') || jeu.gagnee) return; var o = d.options[+b.dataset.k];
      if (o.ok) { b.classList.add('ok'); $$('.option', scene).forEach(function (x) { if (x !== b) x.disabled = true; }); if (d.presents) { $('.vitrine', scene).insertAdjacentHTML('beforeend', '<span class="pop"><span class="colis" style="display:block">' + colis() + '</span><b>' + o.mot + '</b></span>'); d.presents.push(+o.mot); placer(); } gagne(b); }
      else { b.classList.add('faux'); b.disabled = true; faute(o.aide, b); }
    },
    solution: function (d) { var r = { sorte: 'choix', bon: '', faux: '' }; d.options.forEach(function (o, k) { if (o.ok) r.bon = '.option[data-k="' + k + '"]'; else if (!r.faux) r.faux = '.option[data-k="' + k + '"]'; }); return r; }
  };
  function colis() { return D.svg('<path d="M8 28L50 10l42 18v46L50 92 8 74Z" fill="#e9b06c"/><path d="M8 28l42 16 42-16-42-18Z" fill="#f2c283"/><circle cx="50" cy="59" r="25" fill="#fff"/>'); }

  /* ═════════ poser : chaque pièce a sa place ═════════ */
  function logis(teinte, signe) { return D.svg('<path d="M50 4L6 40h88Z" fill="' + teinte + '"/><rect x="14" y="40" width="72" height="56" rx="3" fill="#fff4dc"/><path d="M72 40h14v56H72Z" fill="rgba(42,35,80,.12)" stroke="none"/><rect x="24" y="78" width="52" height="8" rx="4" fill="#2a2350"/><g transform="translate(33 40) scale(.34)"><g stroke-width="5">' + signeEn(signe, teinte) + '</g></g>'); }
  function signeEn(s, t) { return D.G[s].replace(/fill="#[0-9a-f]{6}"/gi, function (m) { return /#ffffff|#2a2350/i.test(m) ? m : 'fill="' + t + '"'; }); }
  T.poser = {
    debut: function (d) {
      jeu.S = { k: 0 };
      scene.innerHTML = '<div class="zone buts">' + d.cibles.map(function (c) {
        var s = d.genre === 'maisons' ? '<span class="halo"></span><span class="im">' + logis(c.teinte, c.signe) + '</span>' : d.genre === 'besoins' ? '<span class="halo"></span><span class="pensee">' + D.un(c.img) + '</span>' : d.genre === 'cases' ? '<span class="numero">' + c.num + '</span>' : d.genre === 'duo' ? '<span class="numero">' + c.num + '</span>' + '<span class="mot pour">' + c.nomqui + '</span>' : (c.img ? im(c.img) : '') + '<span class="mot">' + c.mot + '</span>';
        return '<button type="button" class="cible" data-id="' + c.id + '" aria-label="' + attr(c.dire || c.nom || (c.num ? 'Place ' + c.num + (c.nomqui ? ' pour ' + c.nomqui : '') : c.mot)) + '" style="--teinte:' + (c.teinte || '#8a5a2c') + '">' + s + '<span class="recu"></span></button>';
      }).join('') + '</div><div class="zone pieces">' + d.items.map(function (it, k) {
        var s = d.genre === 'maisons' ? '<span class="im">' + lettre(it) + '</span>' : it.num ? '<span class="numero">' + it.num + '</span><span class="mot">' + it.mot + '</span>' : im(it.img) + (age !== 4 || d.genre === 'lieux' ? '<span class="mot">' + it.mot + '</span>' : '');
        return '<button type="button" class="mobile" data-k="' + k + '" aria-label="' + attr(it.nom || (it.num ? 'Paquet ' + it.num + (it.qui ? ' pour ' + (it.qui === 'lou' ? 'Lou' : 'Sam') : '') + ' : ' : '') + it.mot) + '" style="--teinte:' + (it.teinte || '#8a5a2c') + '">' + s + '</button>';
      }).join('') + '</div>';
      return d.genre === 'besoins' ? d.cibles.map(function (c) { return c.dire; }).join(' ') : '';
    },
    place: function (w, h, d) {
      var b = $('.buts', scene), p = $('.pieces', scene), n = d.cibles.length, l = $('.lisible', scene), part = { maisons: 0.62, besoins: 0.58, lieux: 0.56, phrases: 0.56, cases: 0.44, duo: 0.56 }[d.genre], hb = h * part - 6, hp = h - hb - 12;
      var ob = { maisons: { rmin: 0.85, rmax: 1.05 }, besoins: { rmin: 0.9, rmax: 1.15 }, lieux: { cols: 2, rmin: 0.8, rmax: 1.6 }, phrases: { rmin: 1.3, rmax: 4, f: 21 }, cases: { rmin: 0.85, rmax: 1.5, wmax: 230, f: 23 }, duo: { cols: 3, rmin: 0.9, rmax: 2.1, wmax: 280, f: 22 } }[d.genre];
      var op = { maisons: { rmin: 1.25, rmax: 1.5, hmax: 150 }, besoins: { rmin: 0.9, rmax: 1.2, hmax: 210 }, lieux: { rmin: 0.8, rmax: 1.2, hmax: 220, f: 20 }, phrases: { rmin: 0.8, rmax: 1.5, hmax: 210, f: 20 }, cases: { rmin: 0.9, rmax: 1.6, wmax: 230, f: 23 }, duo: { rmin: 0.9, rmax: 2.1, wmax: 260, f: 22 } }[d.genre];
      ranger(b, 0, 0, w, hb, ob); if (l) { cadre(l, w * 0.04, hb + 12, w * 0.92, Math.min(hp, 190)); memeTaille([l], 30, 14); } else ranger(p, 0, hb + 12, w, hp, op);
    },
    depose: function (e, c, d) {
      var it = d.items[+e.dataset.k], S = jeu.S; choisir(null); if (e.classList.contains('place')) return;
      if (c.dataset.id !== it.cible) { faute(it.aide, e); return; }
      e.classList.add('place'); S.k++; sons.pose(); juste(); var r = $('.recu', c), plein = d.items.filter(function (x) { return x.cible === it.cible; }).length <= $$('.im, .mot', r).length + 1;
      if (d.genre === 'maisons') r.innerHTML = '<span class="im">' + lettre(it) + '</span>'; else if (it.num) r.innerHTML = '<span class="mot">' + it.mot + '</span>'; else r.insertAdjacentHTML('beforeend', im(it.img));
      if (it.num && $('.pour', c)) $('.pour', c).remove(); if (plein) c.classList.add('plein'); placer(); anime(c, 'pop');
      if (S.k === d.items.length) { if (d.message) { $('.pieces', scene).remove(); scene.insertAdjacentHTML('beforeend', '<div class="boite lisible pop"><span class="mot">' + d.message.replace(' Sam\u00a0:', '<br>Sam\u00a0:').replace(' Lou\u00a0:', '<br>Lou\u00a0:') + '</span></div>'); } gagne(c); }
      else if (age === 4 && it.mot) dire(it.mot + '. Oui !');
    },
    clic: function (b, d) {
      if (!b.classList.contains('cible') || jeu.gagnee || jeu.bloque) return; var e = choisi(); if (e) { this.depose(e, b, d); return; }
      sons.tic(); if (age === 4) dire(b.getAttribute('aria-label')); else if (texte.className !== 'aide') { $$('.mobile:not(.place)', scene).forEach(function (x) { anime(x, 'indice'); }); }
    },
    indice: function (d) { var e = $('.mobile.non', scene) || $('.mobile:not(.place)', scene); return e && $('.cible[data-id="' + d.items[+e.dataset.k].cible + '"]', scene); },
    solution: function (d) { var e = $('.mobile:not(.place)', scene); if (!e) return { sorte: 'attend' }; var c = d.items[+e.dataset.k].cible; return { sorte: 'poser', piece: '.mobile[data-k="' + e.dataset.k + '"]', bon: '.cible[data-id="' + c + '"]', faux: '.cible:not([data-id="' + c + '"])' }; }
  };
  function lettre(it) { return D.svg('<rect x="3" y="4" width="114" height="78" rx="7" fill="#fff"/><path d="M3 10l57 34 57-34" fill="none" stroke="#c9cede"/><circle cx="60" cy="45" r="31" fill="#fff"/><g transform="translate(36 21) scale(.48)"><g stroke-width="4">' + signeEn(it.signe, it.teinte) + '</g></g>', '0 0 120 86'); }

  /* ═════════ réseau : la chouette vole de relais en relais, le long des câbles ═════════ */
  T.reseau = {
    debut: function (d) {
      var g = d.g, S = jeu.S = { ici: 'A', chemin: ['A'], pas: 0 };
      scene.innerHTML = '<svg class="toile" aria-hidden="true"></svg>' + Object.keys(g.places).map(function (k) {
        var n = k === 'A' ? (age === 4 ? 'boite' : 'tablette') : k === 'Z' ? (g.but === 'bateau' || g.but === 'serveur' ? g.but : 'maison') : g.cul[k] || (g.ant.indexOf(k) >= 0 ? 'antenne' : 'relais');
        var nom = k === 'A' ? 'Le départ' : k === 'Z' ? { mamie: 'La maison de mamie', papi: 'La maison de papi', bateau: 'Le bateau', serveur: 'Le serveur' }[g.but] : { phare: 'Le phare', arbre: 'L’arbre', antenne: 'Une antenne', relais: 'Un relais' }[n];
        return '<button type="button" class="noeud' + (k === 'Z' ? ' but' : '') + '" data-n="' + k + '" aria-label="' + nom + '">' + im(n) + (k === 'Z' && (g.but === 'mamie' || g.but === 'papi') ? '<span class="im hote">' + D.un(g.but) + '</span>' : '') + '</button>';
      }).join('') + '<span class="im porteur"><svg viewBox="-4 -12 108 92" aria-hidden="true">' + D.vol + '</g></svg></span>';
      this.marque(d); S.tenu = null;
    },
    marque: function (d) { var S = jeu.S, v = M.voisins(d.g, S.ici); $$('.noeud', scene).forEach(function (b) { var k = b.dataset.n; b.classList.toggle('passe', S.chemin.indexOf(k) >= 0); b.classList.toggle('libre', age !== 4 && v.indexOf(k) >= 0 && S.chemin.indexOf(k) < 0); }); },
    pos: function (k, d, w, h) { var q = d.g.places[k], x = q[0], y = d.miroir ? 1 - q[1] : q[1], t = h > w * 1.05, s = jeu.S.t, m = s / 2 + 5; return t ? [m + (w - 2 * m) * (y - 0.1) / 0.8, m + (h - 2 * m) * (x - 0.07) / 0.86] : [m + (w - 2 * m) * (x - 0.07) / 0.86, m + (h - 2 * m) * (y - 0.1) / 0.8]; },
    place: function (w, h, d) {
      var S = jeu.S, moi = this, s = S.t = borne(Math.min(w, h) * 0.2, 52, 118), g = d.g, svg = ''; w = scene.clientWidth; h = scene.clientHeight;
      function P(k) { return moi.pos(k, d, w, h); }
      function fait(f) { for (var i = 1; i < S.chemin.length; i++) if ((S.chemin[i] === f.a && S.chemin[i - 1] === f.b) || (S.chemin[i] === f.b && S.chemin[i - 1] === f.a)) return true; return false; }
      g.fils.forEach(function (f) {
        var a = P(f.a), b = P(f.b), dx = b[0] - a[0], dy = b[1] - a[1], L = Math.hypot(dx, dy) || 1, ux = dx / L, uy = dy / L, mx = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2;
        if (f.coupe) {
          var t = 15; svg += '<path d="M' + a + 'L' + [mx - ux * t, my - uy * t] + 'M' + b + 'L' + [mx + ux * t, my + uy * t] + '" stroke="#2a2350" stroke-width="11"/><path d="M' + a + 'L' + [mx - ux * t, my - uy * t] + 'M' + b + 'L' + [mx + ux * t, my + uy * t] + '" stroke="#8b91ab" stroke-width="5"/>' +
            '<g transform="translate(' + (mx - 17) + ' ' + (my - 17) + ') scale(.34)" stroke-width="7"><path d="M20 20l60 60M80 20L20 80" stroke="#2a2350" stroke-width="30"/><path d="M20 20l60 60M80 20L20 80" stroke="#ff6f61" stroke-width="16"/></g>';
        } else if (f.onde) { for (var i = 1; i <= 7; i++) { var q = i / 8, x = a[0] + dx * q, y = a[1] + dy * q; svg += '<path d="M' + [x - uy * 14 - ux * 5, y + ux * 14 - uy * 5] + 'Q' + [x + ux * 9, y + uy * 9] + ' ' + [x + uy * 14 - ux * 5, y - ux * 14 - uy * 5] + '" stroke="' + (fait(f) ? '#ffcf4a' : '#bfe6fa') + '" stroke-width="5"/>'; } }
        else svg += '<path d="M' + a + 'L' + b + '" stroke="#2a2350" stroke-width="12"/><path d="M' + a + 'L' + b + '" stroke="' + (fait(f) ? '#ffcf4a' : '#fff4dc') + '" stroke-width="6"/>';
      });
      $('.toile', scene).setAttribute('viewBox', '0 0 ' + w + ' ' + h); $('.toile', scene).innerHTML = '<g fill="none" stroke-linecap="round">' + svg + '</g>';
      $$('.noeud', scene).forEach(function (b) { var q = P(b.dataset.n), z = b.dataset.n === 'Z' || b.dataset.n === 'A' ? s : Math.max(50, s * 0.84); cadre(b, q[0] - z / 2, q[1] - z / 2, z, z); });
      this.vole(d);
    },
    vole: function (d) { var e = $('.porteur', scene), S = jeu.S, q = this.pos(S.ici, d, scene.clientWidth, scene.clientHeight), z = S.t * 0.92; e.style.left = e.style.top = 0; e.style.width = z + 'px'; e.style.height = z * 0.85 + 'px'; var x = borne(q[0] - z * 0.5, 0, scene.clientWidth - z), y = Math.max(-6, q[1] - S.t * 0.5 - z * 0.42); e.style.transform = 'translate(' + Math.round(x) + 'px,' + Math.round(y) + 'px)'; },
    vers: function (k, d, glisse) {
      var S = jeu.S, g = d.g, b = $('.noeud[data-n="' + k + '"]', scene), moi = this; if (jeu.gagnee || jeu.bloque || k === S.ici || !b) return;
      var fil = g.fils.filter(function (f) { return (f.a === S.ici && f.b === k) || (f.b === S.ici && f.a === k); })[0];
      if (!fil) { if (!glisse) { sons.tic(); poser('La chouette suit les câbles, d’un relais au suivant. Touche un relais tout près d’elle.', 'info'); } return; }
      if (fil.coupe) { faute('Ce câble est coupé : le message ne passe plus. Prends un autre chemin.', b); return; }
      var C = M.plusCourts(g, S.ici), bon = C.some(function (c) { return c[1] === k; });
      if (!bon) {
        if (S.chemin.indexOf(k) >= 0 && S.chemin[S.chemin.length - 2] === k) { if (!glisse) { sons.tic(); poser('Ce relais, tu en viens ! Avance vers le but.', 'info'); } return; }
        faute(g.cul[k] ? (g.cul[k] === 'phare' ? 'Ce câble s’arrête au phare. Cherche un autre chemin.' : 'Ce câble s’arrête à l’arbre. Cherche un autre chemin.') : d.court ? 'Par là, le message arriverait aussi, mais il ferait plus d’étapes. Compte les relais jusqu’au serveur.' : 'Plus loin, le câble est coupé. Essaie l’autre côté !', b); return;
      }
      S.ici = k; S.chemin.push(k); S.pas++; sons.vol(); juste(); this.marque(d); placer();
      if (g.panne && !S.panne && k === g.panne.la) {
        S.panne = true; jeu.bloque = true;
        plusTard(function () { g.fils.forEach(function (f) { if (f.id === g.panne.coupe) f.coupe = true; if (f.id === g.panne.repare) f.coupe = false; }); jeu.bloque = false; sons.crac(); moi.marque(d); poser(g.panne.repare ? 'Crac ! L’orage a coupé ce câble, mais un autre est réparé. Trouve la nouvelle route la plus courte.' : 'Crac ! L’orage a coupé ce câble. Trouve la nouvelle route la plus courte.', 'info'); }, 520);
        return;
      }
      if (k === 'Z') { jeu.bloque = true; plusTard(function () { gagne(b); }, 460); }
    },
    clic: function (b, d) { if (b.classList.contains('noeud') && !jeu.S.glisse) this.vers(b.dataset.n, d); },
    // le doigt peut aussi glisser le long du câble
    bas: function (ev, d) { var n = ev.target.closest && ev.target.closest('.noeud'); if (!n || jeu.S.tenu !== null && jeu.S.tenu !== undefined) return; jeu.S.tenu = ev.pointerId; jeu.S.glisse = false; jeu.S.refus = n.dataset.n; },
    suit: function (ev, d) {
      var S = jeu.S; if (S.tenu !== ev.pointerId) return; if (!ev.buttons) { S.tenu = null; S.glisse = false; return; } var r = scene.getBoundingClientRect(), x = ev.clientX - r.left, y = ev.clientY - r.top, moi = this;
      Object.keys(d.g.places).forEach(function (k) { var q = moi.pos(k, d, scene.clientWidth, scene.clientHeight); if (Math.hypot(q[0] - x, q[1] - y) < S.t * 0.42 && k !== S.refus) { S.refus = k; S.glisse = true; moi.vers(k, d, true); } });
    },
    haut: function (ev) { var S = jeu.S; if (S.tenu !== ev.pointerId) return; S.tenu = null; if (S.glisse) setTimeout(function () { S.glisse = false; }, 40); },
    indice: function (d) { return $('.noeud[data-n="' + M.plusCourts(d.g, jeu.S.ici)[0][1] + '"]', scene); },
    solution: function (d) {
      var S = jeu.S; if (S.ici === 'Z') return { sorte: 'attend' }; var C = M.plusCourts(d.g, S.ici), b = C[0][1], prec = S.chemin[S.chemin.length - 2];
      var f = d.g.fils.map(function (x) { return x.a === S.ici ? x.b : x.b === S.ici ? x.a : null; }).filter(function (k) { return k && k !== b && k !== prec; })[0];
      return { sorte: 'reseau', bon: '.noeud[data-n="' + b + '"]', faux: f ? '.noeud[data-n="' + f + '"]' : '', combien: C.length };
    }
  };

  /* ═════════ fenêtre surprise : on joue sur une tablette ; quand quelque chose s'ouvre, on sonne un grand ═════════ */
  T.fenetre = {
    debut: function (d) {
      var S = jeu.S = { prises: 0, ouverte: -1, faites: 0, places: M.melange([[0.2, 0.25], [0.52, 0.18], [0.82, 0.3], [0.3, 0.62], [0.62, 0.56], [0.82, 0.7], [0.14, 0.78], [0.48, 0.8]], jeu.rnd) };
      scene.innerHTML = '<div class="ecran"></div><button type="button" class="sonnette" aria-label="Sonner la cloche pour appeler un grand">' + im('cloche') + '</button><div class="prises" aria-hidden="true">' + new Array(d.etoiles + 1).join(im('etoile')) + '</div>'; S.grand = M.R.grands[Math.floor(jeu.rnd() * 4)]; this.semer(d);
    },
    semer: function (d) { var S = jeu.S; $('.ecran', scene).innerHTML = [0, 1].map(function (j) { var i = S.prises + j; if (i >= d.etoiles) return ''; var q = S.places[i % S.places.length]; return '<button type="button" class="astre" data-x="' + q[0] + '" data-y="' + q[1] + '" aria-label="Une étoile">' + im('etoile') + '</button>'; }).join(''); placer(); },
    place: function (w, h) {
      var e = $('.ecran', scene), s = $('.sonnette', scene), p = $('.prises', scene), f = $('.fen', scene), a = $('.secours', scene), W, H, X, Y = 0, t;
      if (w > h * 1.05) { t = borne(h * 0.42, 80, 190); H = h - 38; W = Math.min(w - t - 20, H * 1.55); X = (w - W - t - 20) / 2; cadre(s, X + W + 20, (h - t) / 2, t, t); cadre(p, X, h - 34, W, 34); }
      else { t = borne(h * 0.2, 80, 170); W = w; H = Math.min(h - t - 60, w * 1.05); X = 0; Y = Math.max(0, (h - H - t - 60) / 2); cadre(p, 0, Y + H + 8, w, 34); cadre(s, (w - t) / 2, Y + H + 50, t, t); }
      cadre(e, X, Y, W, H); var iw = e.clientWidth, ih = e.clientHeight, z = borne(Math.min(iw, ih) * 0.27, 60, 130);
      $$('.astre', e).forEach(function (b) { cadre(b, borne(+b.dataset.x * iw - z / 2, 2, iw - z - 2), borne(+b.dataset.y * ih - z / 2, 2, ih - z - 2), z, z); });
      if (f) { var fw = Math.min(iw * 0.72, ih * 0.92), fh = ih * 0.76; cadre(f, (iw - fw) / 2, (ih - fh) / 2, fw, fh); }
      if (a) { var az = Math.min(W, H) * 0.62; cadre(a, X + W / 2 - az / 2, Y + H - az, az, az); }
    },
    clic: function (b, d) {
      var S = jeu.S, moi = this; if (jeu.gagnee || jeu.bloque) return;
      if (b.classList.contains('astre')) {
        if (S.ouverte >= 0) return; S.prises++; sons.vol(); eclats(b, 7); $$('.prises .im', scene)[S.prises - 1].classList.add('ok');
        if (S.faites < d.n && S.prises >= Math.round((S.faites + 1) * d.etoiles / (d.n + 1))) {
          jeu.bloque = true; b.style.visibility = 'hidden';
          plusTard(function () { jeu.bloque = false; S.ouverte = S.faites; var f = d.fen[S.ouverte]; $('.ecran', scene).insertAdjacentHTML('beforeend', '<button type="button" class="fen" aria-label="' + attr(f.dire) + '">' + im(f.img) + '<span class="mot">' + f.mot + '</span></button>'); placer(); sons.fenetre(); poser(f.dire + ' Que fais-tu ?', 'info'); }, 420);
        } else if (S.prises >= d.etoiles) { $('.ecran', scene).innerHTML = ''; gagne(b); } else this.semer(d);
      } else if (b.classList.contains('fen')) faute(d.fen[S.ouverte].aide, b);
      else if (b.classList.contains('sonnette')) {
        anime(b, 'sonne'); sons.cloche(); if (S.ouverte < 0) { poser('Hou-hou ! Tout va bien. Attrape les étoiles !', 'info'); return; }
        jeu.bloque = true; juste(); scene.insertAdjacentHTML('beforeend', '<span class="im secours">' + D.un(S.grand.img) + '</span>'); placer(); poser('Merci de m’avoir appelé ! Je ferme cette fenêtre.', 'info');
        plusTard(function () { var f = $('.fen', scene), a = $('.secours', scene); if (f) f.remove(); if (a) a.remove(); jeu.bloque = false; S.ouverte = -1; S.faites++; if (S.prises >= d.etoiles) gagne(b); else { moi.semer(d); poser('Un grand a fermé la fenêtre. On continue !', 'info'); } }, 2400);
      }
    },
    indice: function () { return $('.sonnette', scene); },
    solution: function () { var S = jeu.S; return S.ouverte >= 0 ? { sorte: 'fenetre', bon: '.sonnette', faux: '.fen' } : { sorte: 'fenetre', bon: '.astre', faux: '' }; }
  };

  /* ═════════ maison : trouver le grand derrière les fenêtres ═════════ */
  T.maison = {
    debut: function (d) {
      scene.innerHTML = '<div class="toitmaison"><svg viewBox="0 0 100 20" preserveAspectRatio="none" aria-hidden="true"><path d="M12 1H88L100 20H0Z" fill="#5a4fa8" stroke="#2a2350" stroke-width="3" vector-effect="non-scaling-stroke" stroke-linejoin="round"/></svg></div><div class="facade"></div><div class="zone">' +
        d.qui.map(function (q, k) { return '<button type="button" class="piece option" data-k="' + k + '" aria-label="' + attr(q.mot) + '">' + im(q.img) + '</button>'; }).join('') + '</div>';
    },
    place: function (w, h, d) {
      var t = Math.min(h * 0.16, 90), f = grille(d.qui.length, Math.min(w, h * 1.7) - 50, h - t - 34, { rmin: 0.85, rmax: 1.2, jeu: 20 }), W = f.w * f.cols + 20 * (f.cols - 1) + 44, H = f.h * f.lignes + 20 * (f.lignes - 1) + 30, y = (h - t - H) / 2;
      cadre($('.toitmaison', scene), (w - W) / 2 - 8, y, W + 16, t + 2); cadre($('.facade', scene), (w - W) / 2, y + t, W, H); ranger($('.zone', scene), (w - W) / 2, y + t, W, H, { cols: f.cols, rmin: 0.85, rmax: 1.2, jeu: 20, wmax: f.w, hmax: f.h });
    },
    clic: function (b, d) {
      if (!b.classList.contains('piece') || jeu.gagnee) return; var q = d.qui[+b.dataset.k];
      if (q.ok) { b.classList.add('ok'); $$('.piece', scene).forEach(function (x) { if (x !== b) x.disabled = true; }); gagne(b, 'Tu as trouvé ' + q.mot + ' ! ' + d.savoir.replace(/^\S+ [!.] /, '')); } else { b.classList.add('faux'); b.disabled = true; faute(q.dit, b); }
    },
    solution: function (d) { var r = { sorte: 'choix' }; d.qui.forEach(function (q, k) { if (q.ok) r.bon = '.piece[data-k="' + k + '"]'; else r.faux = '.piece[data-k="' + k + '"]'; }); return r; }
  };

  /* ═════════ gestes : la pause, ou l'image qui fait peur. On fait, sans rien pouvoir rater ═════════ */
  var GESTES = {
    etire: { txt: 'Ouvre grand tes ailes ! Étire tes bras, très haut.', bouton: ['pouce', 'C’est fait !'], classe: 'etire' },
    secoue: { txt: 'Maintenant, secoue tout ton corps ! Hop, hop, hop !', bouton: ['pouce', 'C’est fait !'], classe: 'secoue' },
    loin: { txt: 'Les yeux se reposent. Regarde loin, par la fenêtre, jusqu’au hou-hou !', bouton: ['oeil', 'Je regarde loin'], classe: 'loin' },
    retourne: { txt: 'Une image fait peur ? On retourne la tablette. À toi !', classe: 'volet' },
    souffle: { txt: 'L’image est cachée. Respire doucement avec la chouette.', bouton: ['pouce', 'J’ai respiré'], classe: 'souffle' },
    sonne: { txt: 'Et maintenant, sonne la cloche pour appeler un grand.', bouton: ['cloche', ''], classe: 'appel' }
  };
  T.gestes = {
    debut: function (d) { jeu.S = { k: 0 }; this.geste(d, true); return GESTES[d.suite[0]].txt; },
    geste: function (d, premier) {
      var g = GESTES[d.suite[jeu.S.k]];
      scene.innerHTML = '<div class="geste">' + (g.classe === 'volet' ? '<button type="button" class="agir volet" aria-label="Retourner la tablette"><span class="faces" style="display:block"><span class="face">' + D.svg(D.monstre) + '</span><span class="face dos">' + im('coeur') + '</span></span></button>' :
        '<span class="acteur a-' + g.classe + '">' + (g.classe === 'appel' ? D.svg(D.qui('tim', { h: 'peur' })) : D.entiere(g.classe === 'loin' ? 'loin' : g.classe === 'souffle' ? 'dort' : 'joie')) + '</span><button type="button" class="agir btn" aria-label="' + (g.bouton[1] || 'Sonner la cloche') + '">' + im(g.bouton[0]) + (g.bouton[1] ? '<span class="mot">' + g.bouton[1] + '</span>' : '') + '</button>') + '</div>';
      if (!premier) poser(g.txt, 'info'); placer();
    },
    place: function (w, h) { var a = $('.acteur', scene), v = $('.volet', scene), g = $('.geste', scene), debout = h > w; g.style.flexDirection = debout ? 'column' : 'row'; if (a) { var z = Math.min(debout ? w * 0.8 : w * 0.45, debout ? h * 0.58 : h * 0.96, 460); a.style.width = a.style.height = z + 'px'; } if (v) { var l = Math.min(w * 0.86, h * 1.15, 640); v.style.width = l + 'px'; v.style.height = Math.min(h * 0.92, l * 0.74) + 'px'; } },
    clic: function (b, d) {
      var S = jeu.S, moi = this, nom = d.suite[S.k]; if (!b.classList.contains('agir') || jeu.bloque || jeu.gagnee) return; jeu.bloque = true;
      function apres(ms) { plusTard(function () { jeu.bloque = false; S.k++; if (S.k >= d.suite.length) gagne($('.geste', scene)); else moi.geste(d); }, ms); }
      if (nom === 'loin') {
        var e = document.createElement('div'), n = 8, k = 0; e.className = 'dodo'; e.innerHTML = '<div class="paysage">' + D.svg('<rect x="4" y="4" width="152" height="92" rx="8" fill="#2f5aa8"/><path d="M6 78q30-30 60-10t88-12v36q0 2-2 2H8q-2 0-2-2Z" fill="#3f9a5c"/><g transform="translate(108 12) scale(.3)">' + D.G.lune + '</g><path d="M80 4v92M4 50h152" stroke="#fff4dc" stroke-width="6"/><rect x="4" y="4" width="152" height="92" rx="8" fill="none" stroke="#fff4dc" stroke-width="7"/>', '0 0 160 100') + '</div><p>' + (age === 4 ? 'Regarde loin, loin, par la vraie fenêtre…' : 'Regarde au loin') + '</p><div class="temps" aria-hidden="true">' + new Array(n + 1).join('<i></i>') + '</div>'; document.body.appendChild(e); dire('Regarde loin, loin, par la vraie fenêtre.');
        var t = tour; (function tic() { plusTard(function () { if (t !== tour) return; if (k < n) { $$('.temps i', e)[k++].className = 'ok'; tic(); } else { e.remove(); sons.houhou(); jeu.bloque = false; S.k++; if (S.k >= d.suite.length) gagne(); else moi.geste(d); } }, 1000); })(); return;
      }
      if (nom === 'retourne') { b.classList.add('tourne'); sons.vol(); apres(1100); return; }
      if (nom === 'sonne') { sons.cloche(); $('.acteur', scene).innerHTML = D.un('mcalin'); anime($('.acteur', scene), 'pop'); b.style.visibility = 'hidden'; poser('J’arrive ! Tu as bien fait de m’appeler. On se fait un câlin ?', 'info'); apres(2600); return; }
      sons.oui(); eclats(b, 8); apres(650);
    },
    bas: function (ev) { if (ev.target.closest('.volet')) jeu.S.vx = ev.clientX; }, suit: function (ev, d) { var v = $('.volet:not(.tourne)', scene); if (!ev.buttons) jeu.S.vx = null; if (v && jeu.S.vx !== undefined && jeu.S.vx !== null && Math.abs(ev.clientX - jeu.S.vx) > 40) { jeu.S.vx = null; this.clic(v, d); } }, haut: function () { jeu.S.vx = null; },
    solution: function () { return { sorte: jeu.bloque ? 'attend' : 'geste', bon: '.agir' }; }
  };

  /* ═════════ ordre : toucher les étapes de la première à la dernière ═════════ */
  T.ordre = {
    debut: function (d) { jeu.S = { k: 0 }; scene.innerHTML = '<div class="zone ' + (age === 4 ? 'tuiles' : 'lignes') + '">' + d.melange.map(function (k) { var e = d.etapes[k]; return '<button type="button" class="option etape" data-k="' + k + '"><span class="numero">?</span>' + im(e.img) + '<span class="mot">' + e.mot + '</span></button>'; }).join('') + '</div>'; return age === 4 ? d.melange.map(function (k) { return d.etapes[k].mot; }).join('. ') + '.' : ''; },
    place: function (w, h) { ranger($('.zone', scene), 0, 0, w, h, age === 4 ? { rmin: 0.72, rmax: 1.1, wmax: 330, f: 26 } : { cols: w > h * 1.3 ? 2 : 1, rmin: 1.6, hmax: 170, wmax: 620, f: 25 }); },
    clic: function (b, d) {
      var S = jeu.S, k = +b.dataset.k; if (!b.classList.contains('etape') || b.classList.contains('fait') || jeu.gagnee) return;
      if (k !== S.k) { faute(d.etapes[S.k].indice, b); return; }
      b.classList.add('fait'); $('.numero', b).textContent = k + 1; S.k++; sons.pose(); anime(b, 'pop'); juste(); if (S.k === d.etapes.length) gagne(b); else if (age === 4) dire(d.etapes[k].mot);
    },
    indice: function () { return $('.etape[data-k="' + jeu.S.k + '"]', scene); },
    solution: function (d) { var k = jeu.S.k; return { sorte: 'ordre', bon: '.etape[data-k="' + k + '"]', faux: k < d.etapes.length - 1 ? '.etape[data-k="' + (d.etapes.length - 1) + '"]' : '' }; }
  };

  /* ═════════ mots : choisir les mots de la recherche ; passe : fabriquer une clé solide. La même réglette ═════════ */
  var PAGES = ['des millions', '80 000', '900', '12'];
  function reglette(cle) {
    return {
      debut: function (d) {
        jeu.S = { k: 0 }; scene.innerHTML = (cle ? '' : '<div class="boite question"><span class="mot">' + d.q + '</span></div>') + '<div class="reglette cible">' + im(cle ? 'cadenas' : 'loupe') + new Array(d.n + 1).join('<span class="fente"></span>') + '</div><div class="bilan" aria-live="off"></div><div class="zone">' +
          d.pieces.map(function (p, k) { return '<button type="button" class="mobile" data-k="' + k + '" aria-label="' + attr(p.mot) + '">' + (p.img ? im(p.img) : '') + '<span class="mot">' + p.mot + '</span></button>'; }).join('') + '</div>'; this.bilan(d);
      },
      bilan: function (d) { var k = jeu.S.k; $('.bilan', scene).innerHTML = cle ? '<span>' + ['Trop facile', 'Facile', 'Moyen', 'Difficile', 'Très solide'][k] + '</span><span class="jauge"><i style="transform:scaleX(' + Math.max(0.04, k / d.n) + ');background-color:' + ['#ff6f61', '#ff6f61', '#ff9d4d', '#ffcf4a', '#6cc47a'][k] + '"></i></span>' : '<span>Pages trouvées : <b>' + PAGES[k] + '</b></span>'; },
      place: function (w, h) {
        var q = $('.question', scene), r = $('.reglette', scene), b = $('.bilan', scene), z = $('.zone', scene), y = 0, hq = q ? Math.min(h * 0.17, 92) : 0, hr = cle ? borne(h * 0.27, 84, 190) : borne(h * 0.17, 62, 110), W = Math.min(w, cle ? 860 : 760);
        if (q) { cadre(q, (w - W) / 2, 0, W, hq); memeTaille([q], 27, 14); y = hq + 8; } cadre(r, (w - W) / 2, y, W, hr); memeTaille($$('.fente', r), cle ? 22 : 27, 11); y += hr + 4; cadre(b, 0, y, w, 38); y += 44; ranger(z, 0, y, w, h - y, cle ? { rmin: 0.9, rmax: 1.4, wmax: 210, f: 21, jeu: 10 } : { rmin: 1.6, rmax: 3.4, wmax: 270, hmax: 100, f: 26 });
      },
      touche: function (e, d) {
        var p = d.pieces[+e.dataset.k], S = jeu.S; if (e.classList.contains('place')) return;
        if (!p.ok) { faute(p.aide, e); return; }
        e.classList.add('place'); var f = $$('.fente', scene)[S.k]; f.innerHTML = (p.img ? im(p.img) : '') + '<span class="mot">' + p.mot + '</span>'; f.classList.add('ok'); S.k++; sons.pose(); juste(); this.bilan(d); placer(); anime(f, 'pop'); if (S.k === d.n) gagne($('.reglette', scene));
      },
      depose: function (e, c, d) { this.touche(e, d); },
      clic: function () {},
      indice: function (d) { return $$('.mobile:not(.place)', scene).filter(function (e) { return d.pieces[+e.dataset.k].ok; })[0]; },
      solution: function (d) { var r = { sorte: 'pieces', cible: '.reglette' }; $$('.mobile:not(.place)', scene).forEach(function (e) { var p = d.pieces[+e.dataset.k]; if (p.ok) r.bon = '.mobile[data-k="' + e.dataset.k + '"]'; else r.faux = '.mobile[data-k="' + e.dataset.k + '"]'; }); return r; }
    };
  }
  /* ═════════ lampes : chaque lampe vaut le double de sa voisine ; allumer un nombre, puis vérifier ═════════ */
  function ampoule(on) { return '<span class="im">' + D.svg('<path d="M50 8c-19 0-32 14-32 31 0 13 7 20 13 27 3 4 4 8 4 12h30c0-4 1-8 4-12 6-7 13-14 13-27C82 22 69 8 50 8Z" fill="' + (on ? '#ffdf5e' : '#d6d1e4') + '"/><path d="M36 78h28v8q0 7-7 7H43q-7 0-7-7Z" fill="#8a7fc4"/><path d="M40 44l10 9 10-9M50 53v24" fill="none"/>' + (on ? '<path d="M33 27q5-8 14-9" fill="none" stroke="#fff"/>' : '')) + '</span>'; }
  T.lampes = {
    debut: function (d) {
      jeu.S = { on: d.valeurs.map(function () { return false; }) };
      scene.innerHTML = '<div class="boite but9"><span>Il faut faire</span><b>' + d.but + '</b></div><div class="zone">' + d.valeurs.map(function (v, k) { return '<button type="button" class="option lampe9" data-k="' + k + '" aria-pressed="false" aria-label="Lampe qui vaut ' + v + '">' + ampoule(false) + '<span class="mot">' + v + '</span><small>0</small></button>'; }).join('') + '</div><button type="button" class="btn verif">Vérifier</button>';
    },
    place: function (w, h, d) { var b = $('.but9', scene), z = $('.zone', scene), hb = Math.min(92, h * 0.2), hv = 58, H = Math.min(h - hb - hv - 24, w * 0.62, 340), y = Math.max(0, (h - hb - hv - H - 24) / 2), lb = Math.min(w, 420); cadre(b, (w - lb) / 2, y, lb, hb); ranger(z, 0, y + hb + 10, w, H, { cols: d.n, rmin: 0.45, rmax: 0.95, wmax: 190, f: 34, jeu: 8 }); cadre($('.verif', scene), (w - 220) / 2, y + hb + H + 18, 220, 50); },
    somme: function (d) { return d.valeurs.filter(function (v, k) { return jeu.S.on[k]; }); },
    clic: function (b, d) {
      if (jeu.gagnee) return; var S = jeu.S, l;
      if (b.classList.contains('lampe9')) { var k = +b.dataset.k; S.on[k] = !S.on[k]; b.classList.toggle('allumee', S.on[k]); b.setAttribute('aria-pressed', S.on[k]); $('.im', b).outerHTML = ampoule(S.on[k]); $('small', b).textContent = S.on[k] ? '1' : '0'; sons.tic(); return; }
      if (!b.classList.contains('verif')) return; l = this.somme(d); var t = l.reduce(function (a, x) { return a + x; }, 0);
      if (t === d.but) { b.hidden = true; gagne(b); return; }
      faute(!l.length ? 'Tout est éteint : ça fait 0. Commence par la plus grande lampe qui ne dépasse pas ' + d.but + '.' : (l.length > 1 ? l.join(' + ') + ' = ' + t : 'Tu as allumé ' + t) + '. Il faut ' + d.but + ' : c’est ' + (t < d.but ? (d.but - t) + ' de moins' : (t - d.but) + ' de trop') + '.', b);
    },
    indice: function (d) { var s = this.solution(d); return $(s.bon, scene); },
    solution: function (d) { var r = d.but, k = d.valeurs.map(function (v) { if (r >= v) { r -= v; return true; } return false; }), i = k.findIndex(function (x, j) { return x !== jeu.S.on[j]; }); return i < 0 ? { sorte: 'lampes', bon: '.verif' } : { sorte: 'lampes', bon: '.lampe9[data-k="' + i + '"]', faux: '.verif' }; }
  };

  /* ═════════ cesar : retrouver chaque lettre en reculant dans l'alphabet ═════════ */
  T.cesar = {
    debut: function (d) {
      jeu.S = { k: 0 };
      scene.innerHTML = '<div class="boite code9">' + d.lettres.map(function (x, k) { return '<span class="case9' + (k ? '' : ' ici') + '"><b>' + x + '</b><i>?</i></span>'; }).join('') + '</div><div class="zone alphabet9">' + M.ABC.split('').map(function (x) { return '<button type="button" class="option" data-l="' + x + '"><span class="mot">' + x + '</span></button>'; }).join('') + '</div>';
    },
    place: function (w, h) { var hb = Math.min(h * 0.32, 170), z = $('.zone', scene), l = Math.min(w, 760), H = Math.min(h - hb - 10, w > h ? 330 : 520), y = Math.max(0, (h - hb - H - 10) / 2), b = $('.code9', scene); cadre(b, (w - l) / 2, y, l, hb); b.style.setProperty('--c', Math.min(hb * 0.34, l / ($$('.case9', b).length * 1.7)) + 'px'); ranger(z, 0, y + hb + 10, w, H, { rmin: 0.8, rmax: 1.5, wmax: 84, f: 30, jeu: 5 }); $$('.mot', z).forEach(function (e) { e.parentNode.style.padding = '0'; }); },
    clic: function (b, d) {
      var S = jeu.S, x = b.dataset.l; if (!x || jeu.gagnee) return; var c = $$('.case9', scene);
      if (x !== d.mot9[S.k]) { var q = d.lettres[S.k]; faute(jeu.suite ? 'Depuis ' + q + ', recule : ' + Array.apply(null, Array(d.cle9)).map(function (_, i) { return M.ABC[(M.ABC.indexOf(q) - i - 1 + 26) % 26]; }).join(', ') + '.' : 'Pars de ' + q + ' et recule de ' + d.cle9 + (d.cle9 > 1 ? ' places' : ' place') + '. Avant A, on repart à Z.', b); return; }
      c[S.k].classList.remove('ici'); c[S.k].classList.add('su9'); $('i', c[S.k]).textContent = x; S.k++; sons.pose(); juste(); if (S.k === d.mot9.length) gagne($('.code9', scene)); else c[S.k].classList.add('ici');
    },
    indice: function (d) { return $('[data-l="' + d.mot9[jeu.S.k] + '"]', scene); },
    solution: function (d) { var x = d.mot9[jeu.S.k]; return x ? { sorte: 'cesar', bon: '[data-l="' + x + '"]', faux: '[data-l="' + (x === 'Q' ? 'W' : 'Q') + '"]' } : { sorte: 'attend' }; }
  };
  T.mots = reglette(false); T.passe = reglette(true);

  /* ═════════ enquête : ouvrir trois indices, puis montrer celui qui cloche (ou aucun) ═════════ */
  var INDICES = { qui: ['Qui le dit ?', 'bulle'], quand: ['C’est de quand ?', 'calendrier'], ailleurs: ['Est-ce dit ailleurs ?', 'livre'] };
  T.enquete = {
    debut: function (d) {
      jeu.S = { ouverts: {}, n: 0 }; scene.innerHTML = '<div class="boite une">' + im(d.q.img) + '<span class="mot">' + d.q.info + '</span></div><div class="zone">' + Object.keys(INDICES).map(function (k) { return '<button type="button" class="option preuve" data-k="' + k + '"><small>' + INDICES[k][0] + '</small>' + im(INDICES[k][1]) + '</button>'; }).join('') + '</div><button type="button" class="btn rien" data-k="rien">' + im('pouce') + 'Rien ne cloche</button>';
    },
    place: function (w, h) { var hu = Math.min(h * 0.29, 170), b = 56, W = Math.min(w, 900), u = $('.une', scene), z = Math.min(h - hu - b - 26, h > w ? (w > 560 ? w * 0.42 : w * 1.05) : 330), y = Math.max(0, (h - hu - z - b - 30) / 3); cadre(u, (w - W) / 2, y, W, hu); u.style.setProperty('--l', Math.min(hu * 0.85, W * 0.24) + 'px'); memeTaille([u], 34, 15); ranger($('.zone', scene), 0, y + hu + 10, w, z, { rmin: 0.75, rmax: 4, wmax: 290, f: 25, jeu: 10 }); var r = $('.rien', scene), l = Math.min(w, 320); cadre(r, (w - l) / 2, y + hu + z + 18, l, b); },
    clic: function (b, d) {
      var S = jeu.S, k = b.dataset.k, q = d.q; if (!k || jeu.gagnee || jeu.bloque) return;
      if (b.classList.contains('preuve') && !S.ouverts[k]) { S.ouverts[k] = 1; S.n++; sons.fenetre(); b.classList.add('ouvert'); b.insertAdjacentHTML('beforeend', '<span class="mot">' + q[k] + '</span>'); placer(); anime(b, 'pop'); if (S.n === 3) { d.txt = M.typo('Touche l’indice qui cloche, ou « Rien ne cloche ».'); jeu.bloque = true; plusTard(function () { jeu.bloque = false; }, 450); poser(d.txt, 'info'); } return; }
      if (S.n < 3) { sons.tic(); poser('Ouvre d’abord les trois indices.', 'info'); $$('.preuve:not(.ouvert)', scene).forEach(function (e) { anime(e, 'indice'); }); return; }
      if (k === q.faible) { b.classList.add('ok'); gagne(b, q.dit); return; }
      if (b.classList.contains('preuve')) b.classList.add('vu');
      faute(k === 'qui' ? 'On sait qui parle, et cette personne connaît le sujet. Cet indice est solide.' : k === 'quand' ? 'C’est récent. Cet indice est solide.' : k === 'ailleurs' ? 'Quelqu’un d’autre le dit aussi. Cet indice est solide.' : 'Relis bien : un des trois indices n’est pas solide.', b);
    },
    indice: function (d) { return jeu.S.n < 3 ? null : $('[data-k="' + d.q.faible + '"]', scene); },
    solution: function (d) { var f = $('.preuve:not(.ouvert)', scene); return f ? { sorte: 'ouvre', bon: '.preuve[data-k="' + f.dataset.k + '"]' } : { sorte: 'choix', bon: '[data-k="' + d.q.faible + '"]', faux: d.q.faible === 'qui' ? '[data-k="rien"]' : '[data-k="qui"]' }; }
  };

  /* ═════════ photo, page, texte : toucher ce qui cloche. Une réponse par défaut, toutes expliquées ═════════ */
  function chercher(liste, dessine, place) {
    var o = {
      debut: function (d) { var S = jeu.S = { l: liste(d), trouves: {}, k: 0 }; S.n = S.l.filter(function (x) { return x.ok || x.pub; }).length; dessine(d); },
      place: place,
      clic: function (b, d) {
        if (b.dataset.k === undefined || jeu.gagnee || jeu.bloque) return; var S = jeu.S, k = +b.dataset.k, x = S.l[k]; if (S.trouves[k]) return;
        if (!(x.ok || x.pub)) { b.classList.add('vu'); faute(x.dit, b); return; }
        S.trouves[k] = 1; S.k++; b.classList.add('trouve'); if (d.mode === 'cacher') b.classList.add('cachee'); sons.pose(); jeu.suite = 0; humeur('joie');
        if (S.k === S.n) { if (S.n === 1) { gagne(b, x.dit); return; } jeu.bloque = true; poser(x.dit, 'info'); plusTard(function () { gagne(b); }, 3600); } else poser(x.dit + (S.n - S.k === 1 ? ' Encore une !' : ' Encore ' + (S.n - S.k) + ' !'), 'info');
      },
      indice: function () { var S = jeu.S, r = null; S.l.forEach(function (x, k) { if (!r && (x.ok || x.pub) && !S.trouves[k]) r = $('[data-k="' + k + '"]', scene); }); return r; },
      solution: function () { var S = jeu.S, r = { sorte: 'cherche', faux: '' }; if (jeu.bloque) return { sorte: 'attend' }; S.l.forEach(function (x, k) { if ((x.ok || x.pub) && !S.trouves[k]) r.bon = '[data-k="' + k + '"]'; else if (!(x.ok || x.pub)) r.faux = '[data-k="' + k + '"]'; }); return r; }
    }; return o;
  }
  T.photo = chercher(function (d) { return d.p.zones; }, function (d) {
    scene.innerHTML = '<div class="cliche" role="group" aria-label="' + attr(d.p.nom) + '">' + D.svg(D.PHOTOS[d.p.id], '0 0 160 100') + d.p.zones.map(function (z, k) { return '<button type="button" class="loupe" data-k="' + k + '" aria-label="Regarder l’endroit ' + (k + 1) + '" style="left:' + z.z[0] / 1.6 + '%;top:' + z.z[1] + '%;width:' + z.z[2] / 1.6 + '%;height:' + z.z[3] + '%"></button>'; }).join('') + '</div>';
  }, function (w, h) { var l = Math.min(w, h * 1.58, 1060), b = 2 * (parseFloat(getComputedStyle($('.cliche', scene)).borderTopWidth) || 8); cadre($('.cliche', scene), (w - l) / 2, (h - (l - b) / 1.6 - b) / 2, l, (l - b) / 1.6 + b); });
  T.page = chercher(function (d) { return d.blocs; }, function (d) {
    scene.innerHTML = '<div class="zone">' + d.blocs.map(function (b, k) { return '<button type="button" class="option article" data-k="' + k + '"><u>' + b.tag + '</u>' + im(b.img) + '<b>' + b.titre + '</b><small>' + b.txt + '</small></button>'; }).join('') + '</div>';
  }, function (w, h) { ranger($('.zone', scene), 0, 0, Math.min(w, 1100), h, { cols: w > h * 1.05 ? 3 : 2, rmin: 0.7, rmax: 2.2, f: 23, fmin: 12, jeu: w < 600 ? 8 : 12 }); var z = $('.zone', scene); z.style.left = (w - Math.min(w, 1100)) / 2 + 'px'; });
  T.texte = chercher(function (d) { return d.phrases; }, function (d) {
    scene.innerHTML = '<div class="entete">' + im(d.qui) + '<span class="mot">' + d.titre + '</span></div><div class="zone">' + d.phrases.map(function (p, k) { return '<button type="button" class="option phrase" data-k="' + k + '"><span class="mot">' + p.mot + '</span></button>'; }).join('') + '</div>';
  }, function (w, h, d) { var e = borne(h * 0.15, 44, 100), W = Math.min(w, 860), n = d.phrases.length, H = Math.min(h - e - 8, n * 112), y = (h - e - 8 - H) / 3; cadre($('.entete', scene), (w - W) / 2, y, W, e); memeTaille([$('.entete', scene)], 26, 13); ranger($('.zone', scene), (w - W) / 2, y + e + 8, W, H, { cols: 1, rmin: 1, hmax: 96, f: 27, fmin: 13, jeu: h < 340 ? 6 : 10 }); });

  /* ═════════ la machine sûre d'elle : vrai ou faux, preuve à l'appui ═════════ */
  T.robot = {
    debut: function (d) { sons.robot(); scene.innerHTML = '<span class="im machine">' + D.un('robot') + '</span><div class="boite dires"><span class="mot">' + M.typo('« ' + d.q.dit + ' »') + '</span><em>Sûr à 100 %</em></div><div class="boite preuves">' + im(d.q.img) + '<span class="mot">' + d.q.preuve + '</span></div><div class="zone"><button type="button" class="option" data-v="1">' + im('coche') + '<span class="mot">C’est vrai</span></button><button type="button" class="option" data-v="0">' + im('croix') + '<span class="mot">C’est faux</span></button></div>'; },
    place: function (w, h) {
      var m = $('.machine', scene), b = $('.dires', scene), p = $('.preuves', scene), z = $('.zone', scene);
      if (w > h * 1.1) { var g = w * 0.47, s = Math.min(h * 0.38, g * 0.36); cadre(m, 0, h * 0.02, s, s); cadre(b, s + 10, 0, g - s - 10, Math.max(s, 96)); var y = Math.max(s, 96) + 12; ranger(z, 0, y, g, h - y, { cols: 2, rmin: 0.8, rmax: 1.5, hmax: 220, f: 27 }); cadre(p, g + 14, 0, w - g - 14, h - 6); }
      else { var t = Math.min(h * 0.22, w * 0.34); cadre(m, 0, 0, t, t); cadre(b, t + 10, 0, w - t - 10, t); var hz = Math.min(h * 0.2, 170); cadre(p, 0, t + 12, w, h - t - hz - 26); ranger(z, 0, h - hz - 4, w, hz, { cols: 2, rmin: 1.2, rmax: 3, f: 27 }); }
      memeTaille([b], 28, 13); memeTaille([p], 25, 13); $('.zone', scene).className = 'zone' + (w <= h * 1.1 ? ' lignes' : '');
    },
    clic: function (b, d) {
      if (b.dataset.v === undefined || jeu.gagnee) return; var v = b.dataset.v === '1';
      if (v === d.q.vrai) { b.classList.add('ok'); $$('.option', scene).forEach(function (x) { if (x !== b) x.disabled = true; }); gagne(b, d.q.pourquoi); } else { b.classList.add('faux'); b.disabled = true; faute(d.q.vrai ? 'Cette fois, elle a raison. Relis la preuve : ' + d.q.preuve : 'Elle a l’air sûre, mais relis la preuve. ' + d.q.preuve, b); }
    },
    solution: function (d) { return { sorte: 'choix', bon: '[data-v="' + (d.q.vrai ? 1 : 0) + '"]', faux: '[data-v="' + (d.q.vrai ? 0 : 1) + '"]' }; }
  };

  /* ═════════ la fête : le timbre, ce qu'on retient, le mot aux parents ═════════ */
  function feter() {
    var m = jeu.m, k = jeu.k, sansFaute = jeu.erreurs === 0; toutArreter();
    if (!estFait(m)) { try { if (joueur()) JR.resultat(jeu.erreurs <= Math.max(1, m.manches.length - 2)); } catch (e) { /* sans joueur */ } }      // avant noter() : la sauvegarde ferait compter la réussite deux fois
    var deja = estFait(m), avant = grade(), paquet = '', suivant = -1; if (!deja) memo.fait[age].push(m.id); if (sansFaute && memo.or[age].indexOf(m.id) < 0) memo.or[age].push(m.id); noter();
    if (!deja) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') paquet = window.Paquet.donner(age === 4 ? '4' : '7', 'internet-malin-' + age + '-' + m.id) || ''; } catch (e) { paquet = ''; } }
    missions.forEach(function (x, i) { if (suivant < 0 && !estFait(x)) suivant = i; });
    var promu = grade() !== avant, tout = !deja && memo.fait[age].length === missions.length, titre = tout ? 'Toute la ville te dit merci !' : 'Tournée réussie !';
    $('#fete').innerHTML = '<div class="carton"><div class="grand">' + D.entiere('joie', { ailes: 'haut' }) + '<span class="timbre">' + timbre(sansFaute) + '</span></div><div><h2>' + M.typo(titre) + '</h2>' + (promu ? '<p class="promu">Tu deviens <b>' + grade() + '</b>' + M.typo(' !') + '</p>' : '') + '<p class="retenir">' + m.retenir + '</p>' +
      (paquet ? '<div class="cadeau"><a class="btn" href="' + attr(paquet) + '">' + im('cadeau') + 'Ouvrir mon paquet de cartes</a></div>' : '') + '</div>' +
      '<p class="mot-parents"><b>' + M.typo('Pour en parler ensemble :') + '</b> ' + m.parents.question + '</p>' +
      '<div class="boutons">' + (suivant >= 0 ? '<button type="button" class="btn" id="apres" style="background:#6cc47a">Suite</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versCarte">La ville</button></div></div>';
    montrer('fete'); sons.bravo(); eclats($('#fete .grand'), 26); dire('Bravo ! ' + titre + ' ' + m.retenir + (paquet ? ' Tu gagnes un paquet de cartes !' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton vert pour continuer.' : ''));
    var t0 = Date.now(); function prudent(f) { return function () { if (Date.now() - t0 < (PRESSE ? 40 : 450)) return; audio(); f(); }; }
    if ($('#apres')) $('#apres').addEventListener('click', prudent(function () { lancer(suivant); }));
    $('#encore').addEventListener('click', prudent(function () { lancer(k); })); $('#versCarte').addEventListener('click', prudent(function () { carte(m.id); }));
    ($('#apres') || $('#versCarte')).focus({ preventScroll: true });
  }

  /* ═════════ le coin des parents ═════════ */
  var coin = $('#coin');
  function ouvrirCoin() {
    taire(); coin.innerHTML = '<div class="page"><header><h2 id="coinTitre">Le coin des parents</h2><button type="button" class="btn" id="fermer">Fermer</button></header><div class="texte" tabindex="0"><p>Ce jeu est entièrement inventé : aucune vraie page, aucune vraie marque. Votre enfant n’y écrit rien, et rien ne quitte cet appareil. Voici, pour chaque mission de cette ville, ce qu’elle apprend et une question à se poser ensemble.</p>' +
      missions.map(function (m, i) { return '<h3>' + (i + 1) + '. ' + m.nom + '</h3><p>' + m.parents.mot + '</p><p class="q">' + m.parents.question + '</p>'; }).join('') + '</div></div>';
    coin.hidden = false; $('#fermer').addEventListener('click', fermerCoin); $('#fermer').focus();
  }
  function fermerCoin() { if (coin.hidden) return; coin.hidden = true; coin.innerHTML = ''; $('#parents').focus(); }
  coin.addEventListener('click', function (ev) { if (ev.target === coin) fermerCoin(); });
  coin.addEventListener('keydown', function (ev) { if (ev.key === 'Tab') { ev.preventDefault(); (document.activeElement === $('#fermer') ? $('.texte', coin) : $('#fermer')).focus(); } });

  /* ═════════ les commandes ═════════ */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); }); $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); sons.tic(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); sons.tic(); choisirAge(age === 4 ? 7 : 9); });
  $('#missions').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); sons.tic(); lancer(+b.dataset.i); });
  function reculer() { if (document.body.dataset.ecran === 'carte') accueil(); else carte(); }
  $('#maison').addEventListener('click', function () { audio(); reculer(); }); $('#parents').addEventListener('click', ouvrirCoin);
  // à 4 ans, tant que la consigne est affichée, on la redit en entier (et non le dernier mot entendu)
  function redite() { var c = jeu.d.t === 'tri' ? (jeu.d.items[jeu.S.k] || {}).mot : jeu.plus; return age === 4 && !jeu.gagnee && !texte.className ? jeu.d.txt + (c ? ' ' + c : '') : jeu.parle || texte.textContent; }
  function redire() { audio(); if (document.body.dataset.ecran !== 'jeu') { dire(jeu.parle, true); return; } if (jeu.d) { dire(redite(), true); anime($('#tete'), 'pop'); } }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire); btnSuite.addEventListener('click', function () { audio(); suivante(); });
  scene.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('button'); if (!b || b.disabled || !jeu.T || !jeu.d) return; audio();
    if (b.classList.contains('mobile')) { if (ev.detail === 0) toucherMobile(b); return; }                       // au clavier seulement : le doigt est déjà passé par pointerup
    jeu.T.clic(b, jeu.d);
  });
  [['pointerdown', 'bas'], ['pointermove', 'suit'], ['pointerup', 'haut'], ['pointercancel', 'haut']].forEach(function (x) { scene.addEventListener(x[0], function (ev) { if (jeu.T && jeu.d && jeu.T[x[1]] && !jeu.gagnee) jeu.T[x[1]](ev, jeu.d); }); });
  scene.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  document.addEventListener('dragstart', function (ev) { ev.preventDefault(); });                                // sinon la souris emporte l'image au lieu de la pièce
  scene.addEventListener('touchmove', function (ev) { if (ev.cancelable) ev.preventDefault(); }, { passive: false });      // sinon, après un glisser rapide, Chrome avale le toucher suivant
  document.addEventListener('keydown', function (ev) { if (ev.key !== 'Escape') return; if (!coin.hidden) fermerCoin(); else if (document.body.dataset.ecran !== 'accueil') reculer(); });
  var refait = 0; function redessine() { clearTimeout(refait); refait = setTimeout(function () { if (document.body.dataset.ecran === 'carte') placerCarte(); else placer(); }, 50); }
  window.addEventListener('resize', redessine); if (document.fonts && document.fonts.ready) document.fonts.ready.then(redessine);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { taire(); try { if (ctx) ctx.suspend(); } catch (e) { /* rien */ } } else { audio(); sons.pose(); } });
  if (synth) { choisirVoix(); try { synth.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* rien */ } }
  document.addEventListener('visibilitychange', function () {
    document.body.classList.toggle('cache', document.hidden); if (document.hidden) { taire(); lacher(true); } try { if (ctx) { if (document.hidden) ctx.suspend(); else if (!memo.muet) ctx.resume(); } } catch (e) { /* rien */ }
    try { $$('.voyage').forEach(function (v) { v.getAnimations().forEach(function (a) { if (document.hidden) a.pause(); else if (a.playState === 'paused') a.play(); }); }); } catch (e) { /* rien */ }
  });
  window.addEventListener('pagehide', taire);

  $('#ville').innerHTML = D.svg(D.ville(), '0 0 1200 420');
  $('#collines').innerHTML = '<svg viewBox="0 0 1200 300" preserveAspectRatio="none" aria-hidden="true"><path d="M0 120Q180 20 380 90T760 70t440 30v200H0Z" fill="#6a5cb8" opacity=".55"/><path d="M0 200q200-90 460-40t440-20 300 20v140H0Z" fill="#4d4398" opacity=".75"/></svg>';
  $('#age4 .im').innerHTML = D.un('mcalin'); $('#age7 .im').innerHTML = D.un('reseau'); $('#facteur').innerHTML = D.entiere('joie', { ailes: 'haut' }); $('.rang .im').innerHTML = D.tete('joie');
  majSon(); M.jeu = jeu; M.solution = function () { return jeu.T && jeu.d && jeu.T.solution ? jeu.T.solution(jeu.d) : null; };
  accueil();
})();
