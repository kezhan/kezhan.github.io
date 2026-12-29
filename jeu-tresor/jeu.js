// La carte au trésor : le moteur du jeu. Les missions sont dans donnees.js, les cartes sont tirées par cartes.js,
// les dessins sont dans dessins.js. Rien ne sort du navigateur : seuls l'avancement et le réglage du son sont gardés, sur l'appareil.
(function () {
  'use strict';
  var D = window.TRESOR_DONNEES, C = window.TRESOR_CARTES, X = window.TRESOR_DESSINS, ABC = 'ABCDEFGH';
  var corps = document.body, calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  function $(s, r) { return (r || document).querySelector(s); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }
  function pareil(a, b) { return a[0] === b[0] && a[1] === b[1]; }

  // ---------- mémoire locale ----------
  var CLE = 'jeu-tresor', memo = { muet: false, fait: { '4': [], '7': [], '9': [] }, serie: { '4': 0, '7': 0, '9': 0 } };
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && lu.fait && lu.serie) memo = lu; } catch (e) { /* pas de mémoire : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }

  var etat = { age: null, i: 0, e: 0, touche: null, fin: [], adresse: '', dit: '' };
  var minuteries = [];
  function apres(ms, f) { var id = setTimeout(f, calme ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }
  function nettoyer(parleEncore) { minuteries.forEach(clearTimeout); minuteries = []; etat.touche = null; etat.fin.forEach(function (f) { f(); }); etat.fin = []; if (window.speechSynthesis && !parleEncore) speechSynthesis.cancel(); }

  // ---------- sons (Web Audio) ----------
  var ctx = null;
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
    return ctx;
  }
  function ton(f, quand, duree, type, vol, vers) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var t = c.currentTime + (quand || 0), o = c.createOscillator(), g = c.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  function souffle(quand, duree, vol, coupe) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var n = Math.floor(c.sampleRate * duree), b = c.createBuffer(1, n, c.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    var s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime + (quand || 0);
    s.buffer = b; f.type = 'lowpass'; f.frequency.value = coupe || 600; g.gain.value = vol || 0.3;
    s.connect(f); f.connect(g); g.connect(c.destination); s.start(t);
  }
  var GAMME = [262, 294, 330, 392, 440, 523, 587, 659, 784, 880];
  var son = {
    tap: function () { ton(520, 0, 0.07, 'triangle', 0.1); },
    pas: function (i) { souffle(0, 0.07, 0.25, 900); ton(GAMME[(i || 0) % GAMME.length], 0, 0.12, 'triangle', 0.09); },
    bon: function () { ton(660, 0, 0.12, 'triangle', 0.13); ton(880, 0.09, 0.2, 'triangle', 0.13); },
    faux: function () { ton(220, 0, 0.22, 'sine', 0.13, 165); },
    mur: function () { souffle(0, 0.08, 0.4, 300); ton(110, 0, 0.1, 'sine', 0.12, 80); },
    temp: function (n) { ton([196, 330, 523, 784][n], 0, 0.25, 'triangle', 0.13); if (n === 3) ton(988, 0.1, 0.25, 'triangle', 0.12); },
    ouvre: function () { souffle(0, 0.35, 0.25, 500); [523, 659, 784, 1047].forEach(function (f, i) { ton(f, 0.15 + i * 0.09, 0.3, 'triangle', 0.13); }); },
    tresor: function () { souffle(0, 0.4, 0.3, 400); [392, 523, 659, 784, 1047, 1319].forEach(function (f, i) { ton(f, 0.2 + i * 0.1, i === 5 ? 0.7 : 0.25, 'triangle', 0.13); ton(f / 2, 0.2 + i * 0.1, 0.2, 'sine', 0.06); }); },
    fanfare: function () { [523, 523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { ton(f, i * 0.16, i === 7 ? 0.9 : 0.2, 'triangle', 0.14); ton(f / 2, i * 0.16, 0.2, 'sine', 0.08); }); }
  };

  // ---------- voix (celle de l'appareil, si elle existe) ----------
  var voix = null;
  function choisirVoix() {
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return x.localService; })[0] || v[0] || null;
  }
  function parler(t, ensuite) {   // ensuite : on attend la fin de la phrase en cours au lieu de la couper
    if (memo.muet || document.hidden || !window.speechSynthesis || !t) return;
    try { if (!ensuite) speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.92; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  function petit() { return etat.age === '4'; }
  function dire(t, ensuite) { if (petit()) parler(t, ensuite); }   // les encouragements à voix haute : pour celui qui ne lit pas encore

  // ---------- confettis ----------
  var toile = $('#confettis'), pinceau = toile.getContext('2d'), bouts = [], tourne = false;
  function confettis(n, x, y) {
    if (calme) return;
    var L = toile.width = innerWidth, H = toile.height = innerHeight, c = ['#d8443a', '#f4b72b', '#2aa7b8', '#fff7e3', '#35b36f', '#f08a24'], i;
    for (i = 0; i < n; i++) {
      var a = Math.random() * Math.PI * 2, v = 4 + Math.random() * 11;
      bouts.push({ x: x == null ? Math.random() * L : x * L, y: y == null ? -20 : y * H, vx: x == null ? (Math.random() - 0.5) * 4 : Math.cos(a) * v, vy: x == null ? 2 + Math.random() * 4 : Math.sin(a) * v - 5,
        r: Math.random() * 6, vr: (Math.random() - 0.5) * 0.4, t: 7 + Math.random() * 9, c: c[i % c.length], vie: 150 + Math.random() * 60 });
    }
    if (!tourne) { tourne = true; requestAnimationFrame(peindre); }
  }
  function peindre() {
    pinceau.clearRect(0, 0, toile.width, toile.height);
    bouts = bouts.filter(function (b) { return b.vie > 0 && b.y < toile.height + 30; });
    bouts.forEach(function (b) {
      b.x += b.vx; b.y += b.vy; b.vy += 0.22; b.vx *= 0.985; b.r += b.vr; b.vie--;
      pinceau.save(); pinceau.translate(b.x, b.y); pinceau.rotate(b.r); pinceau.globalAlpha = Math.min(1, b.vie / 30); pinceau.fillStyle = b.c;
      pinceau.fillRect(-b.t / 2, -b.t / 4, b.t, b.t / 2 * Math.abs(Math.cos(b.r * 2)) + 2); pinceau.restore();
    });
    if (bouts.length) requestAnimationFrame(peindre); else { tourne = false; pinceau.clearRect(0, 0, toile.width, toile.height); }
  }

  // ---------- écrans ----------
  var guide = $('#guideBulle'), zone = $('#feuille');
  function ecran(nom) {
    nettoyer(); corps.dataset.ecran = nom; document.documentElement.dataset.ecran = nom;
    ['accueil', 'tableau', 'mission', 'fin'].forEach(function (id) { $('#' + id).hidden = id !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'tableau' ? 'Revenir à l’accueil' : 'Revenir à la carte des îles');
  }
  function liste() { return D.missions[etat.age]; }
  function faits() { return faitsDe(etat.age); }
  function prochaine() { var f = faits(), N = liste().length, a = dAvance(), k, i; for (k = 0; k < N; k++) { i = (a + k) % N; if (!f[liste()[i].memo]) return i; } return -1; }      // la première île à faire, à partir de celle qui convient au joueur
  // rejouer une île déjà gagnée donne une autre carte : on compte les fois (absent des anciennes sauvegardes : zéro)
  function fois() { var f = memo.fois || (memo.fois = {}); return f[etat.age] || (f[etat.age] = []); }
  function tirage() { return (memo.serie[etat.age] || 0) + 1009 * (fois()[liste()[etat.i].memo] || 0); }
  // ---------- le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) ----------
  // trois archipels : 4, 7 et 9. Le dernier s'ouvre derrière la porte des plus grands, dès qu'il est à la portée du joueur ou que l'archipel 7 est fini.
  var JR = window.Joueurs, SERIES = ['4', '7', '9'], ouvertes = {};
  var NIVEAUX = { 4: [3, 3.3, 3.6, 3.9, 4.2, 4.5, 4.8, 5.1, 5.4, 5.7], 7: [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.7, 8, 8.3, 8.6], 9: [8.8, 9.3, 9.8, 10.3, 10.8, 11.3, 11.8, 12.3, 12.8, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function faitsDe(a) { return Array.isArray(memo.fait[a]) ? memo.fait[a] : (memo.fait[a] = []); }
  function finie(a) { return memo.serie[a] > 0 || D.missions[a].every(function (q) { return faitsDe(a)[q.memo]; }); }      // une nouvelle série ne se tire qu'une fois tout trouvé
  function commencee(a) { return memo.serie[a] > 0 || faitsDe(a).some(Boolean); }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && commencee('9')) ? '9' : p; }
  function dAvance() {
    if (!joueur()) return 0;
    var a = etat.age, porte = a === '4' ? '4' : '7';
    if (document.documentElement.getAttribute('data-palier') === porte) ouvertes[porte] = JR.avance(porte === '4' ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(NIVEAUX[a].length - 1, (ouvertes[porte] || 0) - (a === '9' ? NIVEAUX[7].length : 0)));
  }
  function avis(bien) { if (joueur() && !faits()[liste()[etat.i].memo]) JR.resultat(bien); }      // jamais sur une île déjà gagnée
  function majSeries() {
    var i = SERIES.indexOf(etat.age); $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie('7') || commencee('9') || cran() >= 8.8);
  }
  function nouvelleSerie() { memo.fait[etat.age] = []; fois().length = 0; memo.serie[etat.age] = (memo.serie[etat.age] || 0) + 1; garder(); }
  function fil(ici) {
    var o = $('#fil'), f = faits(); o.innerHTML = '';
    liste().forEach(function (q, i) { var li = el('li', (f[q.memo] ? 'ok' : '') + (i === ici ? ' ici' : '')); li.setAttribute('aria-label', 'Île ' + (i + 1) + (f[q.memo] ? ' : trésor trouvé' : '')); o.appendChild(li); });
  }
  function choisirAge(a) {
    etat.age = a; corps.dataset.age = a === '4' ? '4' : '7'; corps.dataset.serie = a;
    if (prochaine() < 0) nouvelleSerie();   // tout était trouvé : de nouvelles cartes
    garder(); tableau();
  }
  function tableau() {
    ecran('tableau'); fil(-1); majSeries();
    var o = $('#iles'), f = faits(), p = prochaine(), b2 = $('#butin'); o.innerHTML = ''; b2.innerHTML = '';
    liste().forEach(function (q, i) {
      var li = el('li'), b = el('button', 'ileB' + (f[q.memo] ? ' ok' : '') + (i === p ? ' prochaine' : '')), t = el('li', f[q.memo] ? 'ok' : '', X.tresor(q.tresor));
      b.style.setProperty('--i', i);
      b.innerHTML = '<span class="terre">' + X.ile(i) + (f[q.memo] ? '<span class="prise">' + X.tresor(q.tresor) + '</span>' : '<span class="num">' + (i + 1) + '</span>') + '</span><b>' + q.titre + '</b>';
      b.setAttribute('aria-label', 'Île ' + (i + 1) + ' : ' + q.titre + (f[q.memo] ? ' (trésor trouvé)' : ''));
      b.addEventListener('click', function () { audio(); son.tap(); ouvrir(i); });
      li.appendChild(b); o.appendChild(li);
      t.setAttribute('aria-label', f[q.memo] ? D.tresors[q.tresor] : 'trésor encore caché'); b2.appendChild(t);
    });
    sillage(); apres(700, sillage);
    etat.carte = p < 0 ? 'Tu as trouvé tous les trésors ! Touche une île pour y retourner.' : 'Touche le rond rouge qui bouge : c’est l’île numéro ' + (p + 1) + '.';
    dire(etat.carte);
  }
  // le sillage du bateau : un pointillé qui relie les îles dans l'ordre
  function sillage() {
    var svg = $('#sillage'), mer = svg.parentNode, cadre = { width: mer.clientWidth, height: mer.clientHeight }, d = '', pts = [];
    if (corps.dataset.ecran !== 'tableau' || !cadre.width) return;
    // on mesure avec les décalages de mise en page : ils ignorent l'animation d'arrivée des îles
    [].forEach.call(document.querySelectorAll('.ileB .terre'), function (p) {
      var x = 0, y = 0, n = p;
      while (n && n !== mer) { x += n.offsetLeft; y += n.offsetTop; n = n.offsetParent; }
      pts.push([x + p.offsetWidth / 2, y + p.offsetHeight * 0.62]);
    });
    pts.forEach(function (p, i) {
      if (!i) { d = 'M' + p[0] + ' ' + p[1]; return; }
      var q = pts[i - 1], mx = (p[0] + q[0]) / 2, my = (p[1] + q[1]) / 2 + (i % 2 ? 1 : -1) * Math.min(22, Math.abs(p[0] - q[0]) * 0.1);
      d += ' Q' + mx + ' ' + my + ' ' + p[0] + ' ' + p[1];
    });
    svg.setAttribute('viewBox', '0 0 ' + cadre.width + ' ' + cadre.height); svg.innerHTML = '<path d="' + d + '"/>';
  }

  // ---------- déroulé d'une mission ----------
  // typographie française : jamais de « ! », « ? », « : » ou guillemet seul en début de ligne
  function typo(t) { return t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function soigner(racine) {
    var w = document.createTreeWalker(racine, NodeFilter.SHOW_TEXT, null), n;
    while ((n = w.nextNode())) if (/ [!?:;»]|« /.test(n.nodeValue)) n.nodeValue = typo(n.nodeValue);
  }
  function consigne(html, parle) {
    var p = $('#consigne'); p.innerHTML = html; soigner(p); etat.dit = p.textContent;
    if (parle == null ? petit() : parle) parler(etat.dit, true);
  }
  function humeur(h) { guide.classList.remove('content', 'doute'); void guide.offsetWidth; guide.classList.add(h); }
  function ouvrir(i) {
    etat.i = i; etat.e = 0; ecran('mission'); fil(i);
    var d = $('#parchemin'); d.style.animation = 'none'; void d.offsetWidth; d.style.animation = '';
    etape();
  }
  function etape() {
    nettoyer(true);   // le bravo de l'étape d'avant se termine, puis vient la consigne
    var q = liste()[etat.i], pas = $('#pas'), j, def;
    def = C.fabriquer(q.etapes[etat.e], C.alea(C.graine(Number(etat.age), etat.i, etat.e, tirage())));
    etat.def = def; etat.rates = 0; $('#trouve').hidden = true;
    $('#numero').textContent = 'ÎLE N° ' + (etat.i + 1); $('#titre').textContent = q.titre;
    pas.innerHTML = ''; if (q.etapes.length > 1) for (j = 0; j < q.etapes.length; j++) pas.appendChild(el('i', j < etat.e ? 'f' : j === etat.e ? 'ici' : ''));
    zone.innerHTML = ''; zone.className = 't-' + def.type + (def.mode ? ' m-' + def.mode : '');
    (MODULES[def.type] || MODULES.enigme)(def, zone, { ok: reussi, erreur: rate });
    soigner(zone); ajuster();
  }
  // chaque carte prend toute la place libre : on mesure, puis on donne sa taille à une case
  function ajuster() {
    var rem = parseFloat(getComputedStyle(document.documentElement).fontSize) || 10, max = (petit() ? 13.5 : 10.5) * rem;
    if (innerHeight > innerWidth * 1.4) max *= 1.8;      // téléphone debout : la carte prend toute la largeur
    [].forEach.call(zone.querySelectorAll('.zoneCarte:not(.mini)'), function (z) {
      var k = z.firstChild, L, H;
      k.style.display = 'none'; L = z.clientWidth; H = z.clientHeight; k.style.display = '';
      k.style.setProperty('--c', Math.max(20, Math.floor(Math.min(L / Number(z.dataset.cols), H / Number(z.dataset.rows), z.querySelector('.coffres') ? max * 1.9 : max))) + 'px');
    });
  }
  function rate(elm) { etat.rates++; son.faux(); humeur('doute'); if (elm) { elm.classList.remove('non'); void elm.offsetWidth; elm.classList.add('non'); } }
  function reussi() {
    var q = liste()[etat.i];
    if (etat.def.type !== 'chaud') avis(!etat.rates);      // chaud ou froid : on cherche au hasard, ce n'est pas un savoir
    humeur('content');
    if (etat.e < q.etapes.length - 1) { confettis(26, 0.5, 0.45); etat.e++; etat.def = null; apres(500, etape); return; }
    nettoyer(true);
    var f = faits(), neuf = !f[q.memo], chute = q.chute; f[q.memo] = 1; fois()[q.memo] = (fois()[q.memo] || 0) + 1; garder();
    $('#objet').innerHTML = X.tresor(q.tresor); $('#chute').textContent = typo(chute);
    $('#trouve').hidden = false;
    son.tresor(); apres(500, function () { confettis(80, 0.5, 0.45); fil(etat.i); if (neuf) { var li = $('#fil').children[etat.i]; if (li) li.classList.add('pop'); } });
    etat.chute = chute + (petit() ? (prochaine() < 0 ? ' Touche le rond vert pour voir ton brevet.' : ' Touche le rond vert pour aller à l’île suivante.') : '');
    apres(900, function () { parler(etat.chute, true); });
    $('#suite').setAttribute('aria-label', prochaine() < 0 ? 'Voir mon brevet' : 'Île suivante');
    apres(900, function () { $('#suite').focus({ preventScroll: true }); });
  }
  function suivant() { var p = prochaine(); son.tap(); if (p < 0) fin(); else ouvrir(p); }

  // ---------- la fin d'une série ----------
  function fin() {
    ecran('fin'); fil(-1);
    var a = etat.age, j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2), m = $('#tresors'), lien = $('#paquet');
    $('#grade').textContent = a === '4' ? 'Mousse des sables' : a === '9' ? 'Cartographe en chef' : 'Capitaine des cartes';
    $('#bravo').textContent = a === '4' ? 'Sur, sous, devant, derrière, à gauche, à droite : tu sais toujours où chercher !' : a === '9' ? 'Caps, relief, kilomètres, latitudes : tu pourrais dessiner la carte toi-même !' : 'Quadrillage, boussole, légende, échelle : aucune carte ne te résiste !';
    m.innerHTML = ''; liste().forEach(function (q, i) { var s = el('i', '', X.tresor(q.tresor)); s.style.setProperty('--i', i); m.appendChild(s); });
    // un paquet de cartes par âge et par jour : rejouer la série le même jour n'en redonne pas
    etat.adresse = '';
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') etat.adresse = window.Paquet.donner(a === '4' ? '4' : '7', 'jeu-tresor-' + a + '-' + jour) || ''; } catch (e) { etat.adresse = ''; }
    lien.hidden = !etat.adresse; if (etat.adresse) lien.href = etat.adresse;
    son.fanfare(); confettis(120); apres(900, function () { confettis(90); }); apres(1900, function () { confettis(60, 0.75, 0.6); });
    etat.finale = a === '4' ? 'Bravo ! Tu as trouvé les dix trésors. Te voilà mousse des sables ! ' + (etat.adresse ? 'Touche le bouton jaune pour ouvrir ton paquet de cartes.' : 'Touche « Nouvelles cartes » pour rejouer.') : a === '9' ? 'Bravo ! Te voilà cartographe en chef.' : 'Bravo ! Te voilà capitaine des cartes.';
    apres(1200, function () { parler(etat.finale); });
  }

  // =====================================================================================
  //  la carte quadrillée : des cases à toucher, des étiquettes autour, un calque pour les tracés, et Lison
  // =====================================================================================
  function grille(o) {
    var w = o.w, h = o.h, zc = el('div', 'zoneCarte' + (o.mini ? ' mini' : '')), carte = el('div', 'carte ' + (o.cls || '')), plateau = el('div', 'plateauC'),
      G = { el: zc, plateau: plateau, cases: {} }, x, y, bordH = o.haut || o.bas ? 0.62 : 0, bordV = o.gauche ? 0.62 : 0, marge = o.nord == null ? 0.2 : 1.1;
    zc.dataset.cols = w + bordV + marge; zc.dataset.rows = h + bordH + marge;
    carte.style.setProperty('--w', w); carte.style.setProperty('--h', h);
    function etiquettes(t, cls) { var d = el('div', 'etq ' + cls); d.setAttribute('aria-hidden', 'true'); t.forEach(function (s) { d.appendChild(el('span', '', s)); }); G[cls] = d; carte.appendChild(d); }
    if (o.haut) etiquettes(o.haut, 'haut');
    if (o.gauche) etiquettes(o.gauche, 'gauche');
    function uneCase(x, y) {
      var c = el(o.fixe ? 'span' : 'button', 'c', o.dans ? o.dans(x, y) : '');
      c.dataset.x = x; c.dataset.y = y;
      if (!o.fixe) { c.setAttribute('aria-label', o.nom ? o.nom(x, y) : 'Case : colonne ' + (x + 1) + ', ligne ' + (y + 1)); if (o.surCase) c.addEventListener('click', function () { audio(); o.surCase(x, y, c); }); }
      G.cases[x + ',' + y] = c; plateau.appendChild(c);
    }
    for (y = 0; y < h; y++) for (x = 0; x < w; x++) uneCase(x, y);
    plateau.insertAdjacentHTML('beforeend', '<svg class="trace" viewBox="0 0 ' + w + ' ' + h + '" aria-hidden="true"></svg>');
    G.trace = plateau.lastChild;
    G.pionEl = el('div', 'pion', X.lison()); G.pionEl.hidden = true; G.pionEl.setAttribute('aria-hidden', 'true'); plateau.appendChild(G.pionEl);
    carte.appendChild(plateau);
    if (o.bas) etiquettes(o.bas, 'bas');
    if (o.nord != null) { carte.classList.add('avecNord'); carte.appendChild(el('div', 'nordT n' + o.nord, '<b>N</b>')); }
    zc.appendChild(carte);

    G.case = function (c) { return G.cases[c[0] + ',' + c[1]]; };
    // quand la case porte déjà un coffre ou une croix, Lison se range dans le coin pour ne rien cacher
    G.pion = function (c) { G.ou = c; G.pionEl.hidden = false; G.pionEl.style.setProperty('--px', c[0]); G.pionEl.style.setProperty('--py', c[1]); G.pionEl.classList.toggle('coin', !!G.case(c).querySelector('.objet')); };
    G.ligne = function (cs, cls, dec) { dec = dec || [0, 0]; G.trace.insertAdjacentHTML('beforeend', '<path class="' + cls + '" d="M' + cs.map(function (c) { return (c[0] + 0.5 + dec[0]) + ' ' + (c[1] + 0.5 + dec[1]); }).join('L') + '"/>'); return G.trace.lastChild; };
    G.efface = function (cls) { [].forEach.call(G.trace.querySelectorAll('.' + cls), function (p) { p.parentNode.removeChild(p); }); };
    G.pose = function (c, html, cls) { var s = el('span', 'objet ' + (cls || ''), html); G.case(c).appendChild(s); if (G.ou && pareil(G.ou, c)) G.pionEl.classList.add('coin'); return s; };
    // se promener : au doigt (on glisse de case en case), à la souris, ou au clavier
    G.marche = function (aller) {
      var tenu = false, dernier = '', quand = 0;
      function vise(ev) {
        var r = plateau.getBoundingClientRect(), x = Math.floor((ev.clientX - r.left) / r.width * w), y = Math.floor((ev.clientY - r.top) / r.height * h);
        if (x < 0 || y < 0 || x >= w || y >= h || dernier === x + ',' + y) return;
        dernier = x + ',' + y; aller(x, y);
      }
      function lache() { tenu = false; }
      plateau.classList.add('marche');
      plateau.addEventListener('pointerdown', function (ev) { tenu = true; dernier = ''; quand = Date.now(); audio(); vise(ev); });
      plateau.addEventListener('pointermove', function (ev) { if (tenu) { quand = Date.now(); vise(ev); } });
      window.addEventListener('pointerup', lache); window.addEventListener('pointercancel', lache);
      etat.fin.push(function () { window.removeEventListener('pointerup', lache); window.removeEventListener('pointercancel', lache); });
      plateau.addEventListener('click', function (ev) { var c = ev.target.closest ? ev.target.closest('.c') : null; if (c && Date.now() - quand > 600) aller(Number(c.dataset.x), Number(c.dataset.y)); });   // Entrée sur une case, au clavier
    };
    return G;
  }
  function parCase(syms) { var m = {}; syms.forEach(function (s) { m[s.x + ',' + s.y] = s.s; }); return m; }
  function nomCase(c) { return ABC[c[0]] + (c[1] + 1); }
  function suite(a, b) { var t = [], i; for (i = a; a <= b ? i <= b : i >= b; i += a <= b ? 1 : -1) t.push(i); return t; }
  // la carte d'une île, pour les 7 ans : ses dessins et, s'il le faut, ses lettres et ses nombres
  function ile(def, o) {
    var m = parCase(o.syms || def.syms || []);
    return grille({ w: def.w, h: def.h, cls: 'ile ' + (o.cls || ''), haut: o.lettres ? ABC.slice(0, def.w).split('') : null, gauche: o.lettres ? suite(1, def.h) : null, fixe: o.fixe, mini: o.mini, nord: o.nord, surCase: o.surCase,
      dans: function (x, y) { return m[x + ',' + y] ? X.sym(m[x + ',' + y]) : ''; },
      nom: function (x, y) { return 'Colonne ' + (x + 1) + ', ligne ' + (y + 1) + (m[x + ',' + y] ? ' : ' + D.symboles[m[x + ',' + y]].nom : ''); } });
  }
  function cadre(z, titre) {
    var deux = el('div', 'deux'), outil = el('aside', 'outil'), travail = el('div', 'travail');
    if (titre) outil.appendChild(el('h3', '', titre));
    deux.appendChild(outil); deux.appendChild(travail); z.appendChild(deux);
    return { outil: outil, travail: travail };
  }
  function boutons(noms, cls, surChoix) {
    var d = el('div', 'reponses ' + cls), R = { el: d, b: [] };
    noms.forEach(function (n, i) { var b = el('button', '', n); b.addEventListener('click', function () { audio(); surChoix(i, b); }); R.b.push(b); d.appendChild(b); });
    return R;
  }
  function aideT() { var p = el('p', 'aide'); p.setAttribute('role', 'status'); new MutationObserver(function () { soigner(p); }).observe(p, { childList: true }); return p; }
  // Lison marche le long d'un chemin, case après case
  function promener(G, chemin, puis, tracer) {
    chemin.forEach(function (c, i) { apres(i * 240, function () { G.pion(c); if (i) { son.pas(i); if (tracer) G.ligne([chemin[i - 1], c], 'fait'); } }); });
    apres(chemin.length * 240 + 150, puis);
  }
  function fleches(aller) { return function (t) { var k = { ArrowUp: 'N', ArrowRight: 'E', ArrowDown: 'S', ArrowLeft: 'O' }[t]; if (k) aller(C.VEC[k]); }; }

  // =====================================================================================
  //  4 ans
  // =====================================================================================
  var MODULES = {};

  // ---------- sur, sous, devant, derrière… : choisir la bonne image ----------
  MODULES.ou = function (def, z, api) {
    var A = D.animaux[def.animal], L = D.lieux[def.objet], images = el('div', 'images n' + def.choix.length), fini = false, fautes = 0, cartes = [];
    function ou(m) { return D.mots[m].replace('{le}', L.le).replace('{de}', L.de).replace('{les}', L.les); }
    consigne('Touche l’image où ' + A.le + ' est <b>' + ou(def.mot) + '</b>.');
    def.choix.forEach(function (m, i) {
      var b = el('button', 'image', X.scene(def.objet, m, def.animal)); b.style.setProperty('--i', i);
      b.setAttribute('aria-label', A.Le + ' ' + ou(m));
      b.addEventListener('click', function () {
        if (fini || b.disabled) return;
        audio();
        if (i === def.reponse) {
          fini = true; son.bon(); b.classList.remove('halo'); b.classList.add('trouve');
          cartes.forEach(function (x, k) { if (k !== i) x.classList.add('eteint'); });
          dire('Oui ! ' + A.Le + ' est ' + ou(m) + '.'); apres(2200, api.ok);
        } else {
          fautes++; api.erreur(b); dire('Ici, ' + A.le + ' est ' + ou(m) + '. Cherche ' + ou(def.mot) + '.');
          if (fautes >= 2 || def.choix.length === 2) dire('Touche l’image qui brille.', true);
          apres(450, function () { b.classList.add('eteint'); b.disabled = true; if (fautes >= 2 || def.choix.length === 2) cartes[def.reponse].classList.add('halo'); });
        }
      });
      cartes.push(b); images.appendChild(b);
    });
    z.appendChild(images);
  };

  // ---------- ranger la pièce d'or au bon endroit ----------
  MODULES.range = function (def, z, api) {
    var sc = el('div', 'sceneR', X.sceneRange()), fini = false, fautes = 0, spots = {};
    consigne('Pose la pièce d’or <b>' + D.range[def.mot] + '</b>.');
    Object.keys(X.CACHETTES).forEach(function (m) {
      var p = X.CACHETTES[m], b = el('button', 'cachette'); b.style.left = p[0] + '%'; b.style.top = p[1] + '%';
      b.dataset.m = m; b.setAttribute('aria-label', 'Poser la pièce ' + D.range[m]);
      b.addEventListener('click', function () {
        if (fini) return;
        audio();
        if (m === def.mot) { fini = true; b.innerHTML = X.tresor('piece'); b.classList.remove('halo'); b.classList.add('pleine'); son.bon(); dire('Bravo ! La pièce est ' + D.range[m] + '.'); apres(2200, api.ok); }
        else { fautes++; api.erreur(b); dire('Là, c’est ' + D.range[m] + '. Cherche ' + D.range[def.mot] + '.'); if (fautes >= 2) { spots[def.mot].classList.add('halo'); dire('Touche le rond qui brille.', true); } }
      });
      spots[m] = b; sc.appendChild(b);
    });
    z.appendChild(sc);
  };

  // ---------- suivre un chemin de flèches ----------
  MODULES.fleches = function (def, z, api) {
    var NOMS = { N: 'vers le haut', E: 'vers la droite', S: 'vers le bas', O: 'vers la gauche' }, bande = el('div', 'bande'), pos = 0, fautes = 0, fini = false, ici = def.depart.slice(), G;
    consigne('Regarde la flèche rouge, puis touche la case où elle emmène Lison.');
    def.dirs.forEach(function (d, i) { var s = el('span', 'fl', X.fleche(d)); s.style.setProperty('--i', i); bande.appendChild(s); });
    bande.setAttribute('role', 'img'); bande.setAttribute('aria-label', 'Les flèches : ' + def.dirs.map(function (d) { return NOMS[d]; }).join(', '));
    function viser() { [].forEach.call(bande.children, function (s, i) { s.classList.toggle('ici', i === pos); s.classList.toggle('fait', i < pos); }); }
    function tenter(x, y) {
      if (fini || x < 0 || y < 0 || x >= def.w || y >= def.h) return;
      var v = C.VEC[def.dirs[pos]], bon = [ici[0] + v[0], ici[1] + v[1]], f = bande.children[pos];
      if (pareil(bon, [x, y])) {
        G.case(bon).classList.remove('halo'); G.ligne([ici, bon], 'fait'); ici = bon; G.pion(ici); son.pas(pos); pos++; fautes = 0; viser();
        if (pos === def.dirs.length) { fini = true; apres(450, function () { G.pose(ici, X.coffre(true), 'pose'); son.ouvre(); dire('Bravo ! Tu as suivi toutes les flèches.'); }); apres(2400, api.ok); }
        return;
      }
      fautes++; api.erreur(G.case([x, y])); f.classList.remove('non'); void f.offsetWidth; f.classList.add('non');
      dire(fautes === 1 ? 'Regarde la flèche rouge : elle va ' + NOMS[def.dirs[pos]] + '.' : 'La flèche rouge va ' + NOMS[def.dirs[pos]] + '. Touche la case qui brille.');
      if (fautes >= 2) G.case(bon).classList.add('halo');
    }
    G = grille({ w: def.w, h: def.h, cls: 'sable', surCase: tenter });
    etat.touche = fleches(function (v) { tenter(ici[0] + v[0], ici[1] + v[1]); });
    z.classList.add('avecBande'); z.appendChild(bande); z.appendChild(G.el); G.case(ici).classList.add('depart'); G.pion(ici); viser();
  };

  // ---------- du dessin vu de face au plan vu d'en haut ----------
  MODULES.plan = function (def, z, api) {
    var O = D.objets[def.cible], K = cadre(z, 'Vu de face'), camp = el('div', 'camp n' + def.objets.length), fini = false, fautes = 0, bs = {};
    consigne('Voici ' + O.le + '. Touche-' + (O.f ? 'la' : 'le') + ' sur le plan du camp, où tout est dessiné vu d’en haut.');
    K.outil.appendChild(el('div', 'vueFace', X.objet(def.cible, 'face')));
    K.travail.appendChild(el('h3', 'titrePlan', 'Le plan, vu d’en haut'));
    def.objets.forEach(function (o, i) {
      var b = el('button', 'vueHaut', X.objet(o, 'dessus')); b.style.setProperty('--i', i); b.style.setProperty('--r', [-5, 4, -3, 6, -6, 3][i % 6] + 'deg');
      b.setAttribute('aria-label', 'Dessin numéro ' + (i + 1) + ' du plan');
      b.addEventListener('click', function () {
        if (fini || b.disabled) return;
        audio();
        if (o === def.cible) {
          fini = true; son.bon(); b.classList.remove('halo'); b.classList.add('trouve');
          Object.keys(bs).forEach(function (k) { if (k !== o) bs[k].classList.add('eteint'); });
          dire('Oui ! C’est ' + O.le + ', vu' + (O.f ? 'e' : '') + ' d’en haut.'); apres(2200, api.ok);
        } else {
          // l'aide : le dessin de face de ce qu'on a touché s'affiche dans le coin, pour comparer
          fautes++; api.erreur(b); dire('Ça, c’est ' + D.objets[o].le + ', vu d’en haut. Cherche ' + O.le + '.' + (fautes >= 2 ? ' Touche le dessin qui brille.' : ''));
          apres(450, function () { b.appendChild(el('span', 'deFace', X.objet(o, 'face'))); b.disabled = true; b.classList.add('vu'); if (fautes >= 2) bs[def.cible].classList.add('halo'); });
        }
      });
      bs[o] = b; camp.appendChild(b);
    });
    K.travail.appendChild(camp);
  };

  // ---------- le labyrinthe ----------
  MODULES.laby = function (def, z, api) {
    var w = def.w, h = def.h, ici = def.depart.slice(), fini = false, chocs = 0, G, murs = '', x, y;
    consigne('Guide Lison jusqu’au coffre : glisse ton doigt dans les couloirs, ou touche les cases une par une.');
    function ouvert(c, k) { return def.ouv[c[1] * w + c[0]] & (1 << k); }
    function avancer(k, n) {
      var v = C.VEC[C.CARD[k]], bouge = false, suiv;
      while (n-- > 0 && ouvert(ici, k)) { suiv = [ici[0] + v[0], ici[1] + v[1]]; G.ligne([ici, suiv], 'fait'); ici = suiv; bouge = true; if (pareil(ici, def.tresor)) break; }
      if (!bouge) { chocs++; son.mur(); G.pionEl.classList.remove('non'); void G.pionEl.offsetWidth; G.pionEl.classList.add('non'); if (chocs === 3 || chocs === 7) { aide(); dire('Suis les points jaunes.'); } else if (chocs < 3) dire('Il y a un mur. Cherche un autre passage.'); return; }
      G.pion(ici); son.pas(chocs);
      if (pareil(ici, def.tresor)) { fini = true; G.efface('aide'); apres(300, function () { G.case(ici).querySelector('.objet').innerHTML = X.coffre(true); son.ouvre(); dire('Bravo ! Lison a trouvé le coffre.'); }); apres(2200, api.ok); }
    }
    function aller(x, y) {
      if (fini) return;
      var dx = x - ici[0], dy = y - ici[1];
      if ((dx && dy) || (!dx && !dy)) return;
      avancer(dx > 0 ? 1 : dx < 0 ? 3 : dy > 0 ? 2 : 0, Math.abs(dx || dy));
    }
    function aide() {   // après plusieurs chocs : le début du bon chemin se dessine en pointillé
      var ch = C.route(w, h, ici, def.tresor, function (a, b, k) { return ouvert(a, k); });
      G.efface('aide'); if (ch) G.ligne(ch.slice(0, 4), 'aide');
    }
    G = grille({ w: w, h: h, cls: 'sable laby' }); G.marche(aller);
    for (y = 0; y < h; y++) for (x = 0; x < w; x++) {
      if (x < w - 1 && !ouvert([x, y], 1)) murs += 'M' + (x + 1) + ' ' + y + 'v1';
      if (y < h - 1 && !ouvert([x, y], 2)) murs += 'M' + x + ' ' + (y + 1) + 'h1';
    }
    G.trace.innerHTML = '<path class="murs" d="' + murs + '"/>';
    G.pose(def.tresor, X.coffre(false)); G.case(ici).classList.add('depart'); G.pion(ici);
    etat.touche = fleches(function (v) { if (!fini) avancer(C.CARD.indexOf(v === C.VEC.N ? 'N' : v === C.VEC.E ? 'E' : v === C.VEC.S ? 'S' : 'O'), 1); });
    z.appendChild(G.el);
  };

  // ---------- chaud ou froid ----------
  MODULES.chaud = function (def, z, api) {
    var K = cadre(z), jauge = el('ol', 'jauge'), n = 0, fini = false, G, NOMS = ['froid', 'tiède', 'chaud', 'brûlant'];
    consigne('Le trésor est caché sous le sable. Touche un tas de sable pour creuser.');
    [3, 2, 1, 0].forEach(function (i) { var li = el('li', 'n' + i, X.temp(i) + '<span>' + NOMS[i] + '</span>'); li.dataset.n = i; jauge.appendChild(li); });
    K.outil.appendChild(jauge); K.outil.classList.add('thermo');
    function creuser(x, y, c) {
      if (fini || c.dataset.vu) return;
      var d = C.ecart([x, y], def.tresor), niv = d === 1 ? 3 : d === 2 ? 2 : d === 3 ? 1 : 0;
      G.pion([x, y]);
      if (!d) { fini = true; G.case(def.tresor).classList.remove('halo'); G.pose([x, y], X.coffre(true), 'pose'); son.ouvre(); dire('Trouvé ! Bravo !'); [].forEach.call(jauge.children, function (li) { li.classList.remove('ici'); }); apres(2200, api.ok); return; }
      c.dataset.vu = 1; c.classList.add('creuse', 'n' + niv); c.insertAdjacentHTML('afterbegin', X.temp(niv)); c.setAttribute('aria-label', c.getAttribute('aria-label') + ' : ' + NOMS[niv]);
      son.temp(niv); dire(D.temp[niv] + (n >= 5 ? ' Touche le tas de sable qui brille.' : '')); humeur(niv >= 2 ? 'content' : 'doute');
      [].forEach.call(jauge.children, function (li) { li.classList.toggle('ici', Number(li.dataset.n) === niv); });
      if (++n >= 6) G.case(def.tresor).classList.add('halo');   // après six trous, le bon tas de sable se met à briller
    }
    G = grille({ w: def.w, h: def.h, cls: 'sable dunes', surCase: creuser, dans: function () { return '<i class="tas"></i>'; } });
    K.travail.appendChild(G.el);
  };

  // =====================================================================================
  //  7 ans
  // =====================================================================================

  // ---------- les cases : B4, comme à la bataille navale ----------
  MODULES.cases = function (def, z, api) {
    var K = cadre(z, 'Le carnet de bord'), fautes = 0, fini = false, G, but = nomCase(def.cible), lettre = '', nombre = '', aff, ok, tl = el('div', 'touchesL'), tn = el('div', 'touchesL'), bl = {}, bn = {};
    function aider() {   // l'aide : la bonne colonne s'allume, puis la bonne ligne, puis la case
      if (fautes >= 1) G.haut.children[def.cible[0]].classList.add('vise');
      if (fautes >= 2) G.gauche.children[def.cible[1]].classList.add('vise');
      if (fautes >= 3) G.case(def.cible).classList.add('halo');
    }
    if (def.mode === 'va') {
      consigne('Le capitaine a écrit : « Le trésor est en <b>' + but + '</b>. » Touche cette case.');
      K.outil.appendChild(el('div', 'grosCase', '<u>' + but[0] + '</u><u>' + but[1] + '</u>'));
      K.outil.appendChild(el('p', '', 'La <b>lettre</b> donne la colonne.<br>Le <b>nombre</b> donne la ligne.'));
      G = ile(def, { lettres: true, surCase: function (x, y, c) {
        if (fini) return;
        if (pareil([x, y], def.cible)) { fini = true; c.classList.remove('halo'); G.pose([x, y], X.coffre(true), 'pose'); son.ouvre(); apres(1500, api.ok); return; }
        fautes++; api.erreur(c); if (!c.querySelector('.nomC')) c.appendChild(el('i', 'nomC', nomCase([x, y]))); aider();
      } });
      K.travail.appendChild(G.el);
      return;
    }
    consigne('Dans quelle case se trouve' + (def.sym === 'ruines' ? 'nt' : '') + ' <b>' + D.symboles[def.sym].le + '</b> ? Donne la lettre, puis le nombre.');
    aff = el('div', 'grosCase'); aff.setAttribute('role', 'status'); ok = el('button', 'valider', 'OK');
    function maj() {
      aff.innerHTML = '<u' + (lettre ? '' : ' class="vide"') + '>' + (lettre || '?') + '</u><u' + (nombre ? '' : ' class="vide"') + '>' + (nombre || '?') + '</u>'; ok.disabled = !(lettre && nombre);
      Object.keys(bl).forEach(function (k) { bl[k].setAttribute('aria-pressed', k === lettre ? 'true' : 'false'); });
      Object.keys(bn).forEach(function (k) { bn[k].setAttribute('aria-pressed', k === nombre ? 'true' : 'false'); });
    }
    function valider() {
      if (fini || !lettre || !nombre) return;
      var p = [ABC.indexOf(lettre), Number(nombre) - 1], c = G.case(p);
      if (pareil(p, def.cible)) { fini = true; c.classList.remove('halo'); c.classList.add('trouve'); aff.classList.add('juste'); son.bon(); apres(1400, api.ok); return; }
      fautes++; api.erreur(aff); c.classList.add('faux'); c.appendChild(el('i', 'nomC', lettre + nombre)); apres(1500, function () { c.classList.remove('faux'); });
      lettre = nombre = ''; maj(); aider();
    }
    ABC.slice(0, def.w).split('').forEach(function (l) { var b = el('button', '', l); b.setAttribute('aria-label', 'Colonne ' + l); b.addEventListener('click', function () { if (fini) return; lettre = l; son.tap(); maj(); }); bl[l] = b; tl.appendChild(b); });
    suite(1, def.h).forEach(function (n) { var b = el('button', 'nb', n); b.setAttribute('aria-label', 'Ligne ' + n); b.addEventListener('click', function () { if (fini) return; nombre = String(n); son.tap(); maj(); }); bn[n] = b; tn.appendChild(b); });
    ok.addEventListener('click', valider);
    etat.touche = function (t) {
      var T = t.toUpperCase();
      if (t.length === 1 && bl[T]) lettre = T; else if (bn[t]) nombre = t; else if (t === 'Enter') { valider(); return; } else if (t === 'Backspace') { if (nombre) nombre = ''; else lettre = ''; } else return;
      maj();
    };
    tl.style.setProperty('--n', def.w > 5 ? Math.ceil(def.w / 2) : def.w); tn.style.setProperty('--n', def.h);
    K.outil.appendChild(aff); K.outil.appendChild(tl); K.outil.appendChild(tn); K.outil.appendChild(ok);
    G = ile(def, { lettres: true, fixe: true }); K.travail.appendChild(G.el); maj();
  };

  // ---------- les nœuds : le point (3 ; 2) ----------
  MODULES.noeuds = function (def, z, api) {
    var K = cadre(z, 'Le point de rendez-vous'), w = def.w, h = def.h, fautes = 0, fini = false, G, lignes = '', i, rep, ici = [def.cible[0], h - def.cible[1]];
    function pt(p) { return '(' + p[0] + ' ; ' + p[1] + ')'; }
    var ET = window.Langues && Langues.active ? Langues.t('(1 ; 2)').replace(/^\(1|2\)$/g, '') : ' ; ';      // « (3 ; 2) » en français, « (3, 2) » en anglais
    function couleurs(p) { return '(<b class="cx">' + p[0] + '</b>' + ET + '<b class="cy">' + p[1] + '</b>)'; }
    function aider() {
      if (fautes >= 1) { G.bas.children[def.cible[0]].classList.add('vise'); G.ligne([[def.cible[0], 0], [def.cible[0], h]], 'aide ax'); }
      if (fautes >= 2) { G.gauche.children[h - def.cible[1]].classList.add('vise'); G.ligne([[0, ici[1]], [w, ici[1]]], 'aide ay'); }
      if (fautes >= 3 && def.mode !== 'lis') G.case(ici).classList.add('halo');
    }
    G = grille({ w: w + 1, h: h + 1, cls: 'noeuds', bas: suite(0, w), gauche: suite(h, 0), fixe: def.mode === 'lis', dans: function () { return '<i class="pt"></i>'; },
      nom: function (x, y) { return 'Point : ' + x + ' vers la droite, ' + (h - y) + ' vers le haut'; },
      surCase: function (x, y, c) {
        if (fini) return;
        if (pareil([x, y], ici)) { fini = true; c.classList.remove('halo'); G.pose(ici, X.drapeau(), 'drapeauP pose'); son.bon(); apres(1500, api.ok); return; }
        fautes++; api.erreur(c); if (!c.querySelector('.nomC')) c.appendChild(el('i', 'nomC', pt([x, h - y]))); aider();
      } });
    for (i = 0; i <= w; i++) lignes += 'M' + (i + 0.5) + ' .5V' + (h + 0.5);
    for (i = 0; i <= h; i++) lignes += 'M.5 ' + (i + 0.5) + 'H' + (w + 0.5);
    G.trace.innerHTML = '<path class="lignes" d="' + lignes + '"/>';
    if (def.mode === 'lis') {
      consigne('Le drapeau flotte sur un point de rendez-vous. Lequel ?');
      G.pose(ici, X.drapeau(), 'drapeauP');
      K.outil.appendChild(el('p', '', 'Le <b class="cx">premier nombre</b> se lit en bas.<br>Le <b class="cy">second</b> se lit sur le côté.'));
      rep = boutons(def.choix.map(couleurs), 'points', function (n, b) {
        if (fini || b.disabled) return;
        if (n === def.reponse) { fini = true; b.classList.add('trouve'); son.bon(); apres(1400, api.ok); return; }
        fautes++; api.erreur(b); b.disabled = true; b.classList.add('eteint'); aider();
      });
      K.outil.appendChild(rep.el);
    } else {
      consigne('Plante le drapeau au point <b>' + pt(def.cible) + '</b>.');
      K.outil.appendChild(el('div', 'grosPoint', couleurs(def.cible)));
      K.outil.appendChild(el('p', '', 'D’abord <b class="cx">' + def.cible[0] + '</b> vers la droite, sur la ligne du bas.<br>Ensuite <b class="cy">' + def.cible[1] + '</b> vers le haut.'));
    }
    K.travail.appendChild(G.el);
  };

  // ---------- la boussole : « 3 cases vers le nord, 2 vers l'est » ----------
  MODULES.boussole = function (def, z, api) {
    var K = cadre(z, 'Les ordres de marche'), nord = def.nord || 0, fautes = 0, fini = false, G, ol = el('ol', 'ordres'), boite = el('div', 'boiteRose' + (nord ? ' tournee' : ''), X.rose(nord));
    consigne(nord ? 'Attention, la carte a tourné : le nord n’est plus en haut ! Regarde bien la boussole, puis touche la case où Lison arrive.'
      : 'Lison part de la case rouge. Lis ses ordres de marche, puis touche la case où elle arrive.');
    def.jambes.forEach(function (j) { ol.appendChild(el('li', '', '<b>' + j.n + '</b> case' + (j.n > 1 ? 's' : '') + ' vers <b>' + D.cardinaux[j.d].le + '</b>')); });
    K.outil.appendChild(boite); K.outil.appendChild(ol);
    G = ile(def, { surCase: function (x, y, c) {
      if (fini) return;
      if (pareil([x, y], def.arrivee)) {
        fini = true; G.efface('aide'); c.classList.remove('halo'); son.bon();
        promener(G, def.chemin, function () { G.pose(def.arrivee, X.coffre(true), 'pose'); son.ouvre(); apres(1300, api.ok); }, true);
        return;
      }
      // l'aide : la première ligne droite se dessine, puis tout le trajet, puis la case
      fautes++; api.erreur(c); boite.classList.add('vise'); G.efface('aide');
      G.ligne(fautes === 1 ? def.chemin.slice(0, def.jambes[0].n + 1) : def.chemin, 'aide'); ol.children[0].classList.add('vise');
      if (fautes >= 3) G.case(def.arrivee).classList.add('halo');
    } });
    G.case(def.depart).classList.add('depart'); G.pion(def.depart); K.travail.appendChild(G.el);
  };

  // ---------- la légende ----------
  MODULES.legende = function (def, z, api) {
    var K = cadre(z, 'La légende'), S = D.symboles[def.sym], fautes = 0, fini = false, G, liste = el('div', 'legende'), entrees = {}, m = parCase(def.syms), rep;
    function ceux() { return def.syms.filter(function (s) { return s.s === def.sym; }).map(function (s) { return G.case([s.x, s.y]); }); }
    def.sortes.forEach(function (s) {
      var e = el(def.mode === 'quoi' ? 'button' : 'div', 'entree', X.sym(s) + '<span>' + D.symboles[s].nom + '</span>'); entrees[s] = e; liste.appendChild(e);
      if (def.mode === 'quoi') e.addEventListener('click', function () {
        if (fini || e.disabled) return;
        audio();
        if (s === def.sym) { fini = true; e.classList.add('trouve'); G.case(def.cible).classList.remove('halo'); G.case(def.cible).classList.add('trouve'); son.bon(); apres(1400, api.ok); return; }
        fautes++; api.erreur(e); e.disabled = true; e.classList.add('eteint'); G.haut.children[def.cible[0]].classList.add('vise'); G.gauche.children[def.cible[1]].classList.add('vise');
        if (fautes >= 2) G.case(def.cible).classList.add('halo');
      });
    });
    K.outil.appendChild(liste);
    if (def.mode === 'trouve') {
      consigne('Le trésor est caché tout près <b>' + S.du + '</b>. Cherche son dessin dans la légende, puis touche-le sur la carte.');
      G = ile(def, { lettres: true, surCase: function (x, y, c) {
        var s = m[x + ',' + y];
        if (fini) return;
        if (pareil([x, y], def.cible)) { fini = true; c.classList.remove('halo'); c.classList.add('trouve'); entrees[def.sym].classList.add('trouve'); son.bon(); apres(1400, api.ok); return; }
        fautes++; api.erreur(c);
        if (s) { entrees[s].classList.remove('montre'); void entrees[s].offsetWidth; entrees[s].classList.add('montre'); }   // « ça, c'est le pont »
        if (fautes >= 2) entrees[def.sym].classList.add('vise');
        if (fautes >= 3) G.case(def.cible).classList.add('halo');
      } });
    } else if (def.mode === 'quoi') {
      consigne('Que trouve-t-on dans la case <b>' + nomCase(def.cible) + '</b> ? Réponds en touchant la légende.');
      G = ile(def, { lettres: true, fixe: true });
    } else {
      consigne('Combien ' + (/^[éè]/.test(S.pl) ? 'd’' : 'de ') + '<b>' + S.pl + '</b> y a-t-il sur la carte ? Regarde bien la légende.');
      entrees[def.sym].classList.add('vise');
      rep = boutons(def.choix.map(String), 'chiffres', function (n, b) {
        if (fini || b.disabled) return;
        if (def.choix[n] === def.reponse) { fini = true; b.classList.add('trouve'); ceux().forEach(function (c) { c.classList.add('trouve'); }); son.bon(); apres(1500, api.ok); return; }
        fautes++; api.erreur(b); b.disabled = true; b.classList.add('eteint');
        if (fautes >= 2) ceux().forEach(function (c) { c.classList.add('halo'); });   // l'aide : toutes les cases à compter s'allument
      });
      K.outil.appendChild(rep.el);
      G = ile(def, { lettres: true, fixe: true });
    }
    K.travail.appendChild(G.el);
  };

  // ---------- coder un trajet ----------
  function regrouper(dirs) { var j = []; dirs.forEach(function (d) { if (j.length && j[j.length - 1].d === d) j[j.length - 1].n++; else j.push({ d: d, n: 1 }); }); return j; }
  function puces(j) { return j.map(function (x) { return '<span class="puce"><b>' + x.n + '</b>' + x.d + '</span>'; }).join(''); }
  function lire(j) { return j.map(function (x) { return x.n + ' vers ' + D.cardinaux[x.d].le; }).join(', puis '); }
  MODULES.coder = function (def, z, api) {
    var K = cadre(z, 'Ton message'), code = [], fini = false, enMarche = false, fautes = 0, G, ligne = el('div', 'code'), croix = el('div', 'croixB'), bas = el('div', 'actions'),
      partir = el('button', 'valider', 'Partir !'), gomme = el('button', 'petitB', '⌫'), aide = aideT();
    consigne('Lison doit suivre le pointillé jusqu’à la croix. Écris son trajet avec N, E, S et O, puis touche « Partir ! ».');
    function maj() {
      var j = regrouper(code);
      ligne.innerHTML = j.length ? puces(j) : '<span class="vide">3 N veut dire : 3 cases vers le nord.</span>';
      ligne.setAttribute('aria-label', 'Ton message : ' + (lire(j) || 'vide')); partir.disabled = !code.length; gomme.disabled = !code.length;
    }
    function ajouter(d) { if (fini || enMarche || code.length >= 16) return; code.push(d); son.tap(); maj(); }
    function effacer() { if (fini || enMarche) return; code.pop(); maj(); }
    function lancer() {
      var ch = [def.depart], bons = 0, i, v, c = def.depart, faux = false, reste;
      if (fini || enMarche || !code.length) return;
      enMarche = true; if (aide.textContent) { aide.textContent = ''; ajuster(); }
      for (i = 0; i < code.length; i++) { v = C.VEC[code[i]]; c = [c[0] + v[0], c[1] + v[1]]; if (!def.chemin[i + 1] || !pareil(def.chemin[i + 1], c)) { faux = true; break; } ch.push(c); bons++; }
      promener(G, ch, function () {
        if (!faux && bons === def.chemin.length - 1) { fini = true; G.pose(def.arrivee, X.coffre(true), 'pose'); son.ouvre(); apres(1400, api.ok); return; }
        fautes++; api.erreur(G.pionEl);
        aide.textContent = faux ? (bons ? 'Lison quitte le pointillé ! Je garde le début, qui était juste.' : 'Lison quitte le pointillé dès le départ.') : 'Lison s’arrête trop tôt : il manque des cases.';
        if (fautes >= 2) { reste = regrouper(def.chemin.slice(bons + 1).map(function (p, n) { var a = def.chemin[bons + n]; return p[0] > a[0] ? 'E' : p[0] < a[0] ? 'O' : p[1] > a[1] ? 'S' : 'N'; })); aide.textContent += ' Ensuite : ' + reste[0].n + ' case' + (reste[0].n > 1 ? 's' : '') + ' vers ' + D.cardinaux[reste[0].d].le + '.'; }
        code = code.slice(0, bons); maj(); ajuster();
        apres(1000, function () { G.pion(def.depart); enMarche = false; });
      });
    }
    ['N', 'O', 'E', 'S'].forEach(function (d) { var b = el('button', 'd' + d, d); b.setAttribute('aria-label', 'Une case vers ' + D.cardinaux[d].le); b.addEventListener('click', function () { ajouter(d); }); croix.appendChild(b); });
    croix.appendChild(el('i', 'moyeu'));
    gomme.setAttribute('aria-label', 'Effacer la dernière case'); gomme.addEventListener('click', effacer); partir.addEventListener('click', lancer);
    ligne.setAttribute('role', 'img'); bas.appendChild(gomme); bas.appendChild(partir);
    K.outil.appendChild(ligne); K.outil.appendChild(croix); K.outil.appendChild(bas);
    etat.touche = function (t) { var T = t.toUpperCase(); if (T === 'W') T = 'O'; if (t.length === 1 && 'NESO'.indexOf(T) >= 0) ajouter(T); else if (t === 'Backspace') effacer(); else if (t === 'Enter') lancer(); };
    G = ile(def, { fixe: true }); G.ligne(def.chemin, 'route'); G.pose(def.arrivee, X.croix()); G.case(def.depart).classList.add('depart'); G.pion(def.depart);
    K.travail.appendChild(G.el); K.travail.appendChild(aide); maj();   // le conseil s'écrit sous la carte, qui se resserre un peu
  };

  // ---------- décoder le trajet d'un autre ----------
  MODULES.decoder = function (def, z, api) {
    var K = cadre(z, 'Le message du guetteur'), L = 'ABC', DEC = [[-0.13, -0.13], [0, 0], [0.13, 0.13]], fini = false, G, rep, traits = [], bouts = [], aide = aideT();
    consigne('Le guetteur a envoyé ce message. Quel chemin décrit-il : A, B ou C ?');
    function choisir(i) {
      if (fini || rep.b[i].disabled) return;
      if (i === def.reponse) {
        fini = true; rep.b[i].classList.add('trouve'); son.bon();
        traits.forEach(function (t, k) { if (k !== i) { t.classList.add('eteinte'); bouts[k].classList.add('eteint'); } });
        promener(G, def.routes[i].chemin, function () { apres(900, api.ok); });
        return;
      }
      def.jambes.some(function (j, n) {   // l'aide : le premier endroit où ce chemin ne suit pas le message
        var r = def.routes[i].jambes[n]; if (r.d === j.d) return false;
        aide.textContent = 'Le chemin ' + L[i] + (n ? ' tourne vers ' : ' part vers ') + D.cardinaux[r.d].le + ', mais le message dit : vers ' + D.cardinaux[j.d].le + '.'; return true;
      });
      api.erreur(rep.b[i]); rep.b[i].disabled = true; rep.b[i].classList.add('eteint'); traits[i].classList.add('eteinte'); bouts[i].classList.add('eteint');
    }
    K.outil.appendChild(el('div', 'code', puces(def.jambes))); K.outil.lastChild.setAttribute('role', 'img'); K.outil.lastChild.setAttribute('aria-label', 'Le message : ' + lire(def.jambes));
    K.outil.appendChild(el('div', 'boiteRose petite', X.rose(0)));
    rep = boutons(L.split('').map(function (l, i) { return '<i class="r' + i + '"></i>' + l; }), 'abc', choisir);
    rep.b.forEach(function (b, i) { b.setAttribute('aria-label', 'Chemin ' + L[i]); });
    K.outil.appendChild(rep.el); K.outil.appendChild(aide);
    G = ile(def, { syms: [], surCase: function (x, y) { def.routes.forEach(function (r, i) { if (pareil(r.chemin[r.chemin.length - 1], [x, y])) choisir(i); }); } });
    def.routes.forEach(function (r, i) { traits.push(G.ligne(r.chemin, 'route r' + i, DEC[i])); bouts.push(G.pose(r.chemin[r.chemin.length - 1], '<b class="lettreR r' + i + '">' + L[i] + '</b>')); });
    G.case(def.depart).classList.add('depart'); G.pion(def.depart); K.travail.appendChild(G.el);
  };

  // ---------- l'échelle : 1 carreau = 10 pas ----------
  MODULES.echelle = function (def, z, api) {
    var K = cadre(z, 'L’échelle de la carte'), fini = false, fautes = 0, G, rep, aide = aideT();
    consigne('En suivant le pointillé, combien de pas y a-t-il entre <b>' + D.symboles[def.a.s].le + '</b> et <b>' + D.symboles[def.b.s].le + '</b> ?');
    function compter(pas) { def.chemin.forEach(function (c, i) { var k = G.case(c), r = k.querySelector('.rang'); if (!i) return; if (!r) { r = el('i', 'rang'); k.appendChild(r); } r.textContent = pas ? i * def.unite : i; }); }
    K.outil.appendChild(el('div', 'regle', '<i></i><span>1 carreau = <b>' + def.unite + ' pas</b></span>'));
    rep = boutons(def.choix.map(function (n) { return n + ' pas'; }), 'nombres', function (i, b) {
      if (fini || b.disabled) return;
      if (def.choix[i] === def.reponse) {
        fini = true; b.classList.add('trouve'); compter(true); son.bon();
        aide.innerHTML = def.carreaux + ' carreaux de ' + def.unite + ' pas : cela fait <b>' + def.reponse + ' pas</b>.'; apres(2400, api.ok); return;
      }
      fautes++; api.erreur(b); b.disabled = true; b.classList.add('eteint'); compter(false);
      aide.textContent = fautes > 1 ? 'Il y a ' + def.carreaux + ' carreaux, et chacun vaut ' + def.unite + ' pas.' : 'Compte les carreaux du chemin : je les ai numérotés.';
    });
    K.outil.appendChild(rep.el); K.outil.appendChild(aide);
    G = ile(def, { syms: [def.a, def.b].concat(def.syms), fixe: true }); G.ligne(def.chemin, 'route');
    K.travail.appendChild(G.el);
  };

  // ---------- le plus court chemin ----------
  MODULES.court = function (def, z, api) {
    var K = cadre(z, 'Le compteur de pas'), mur = parCase(def.murs), chemin = [def.depart], fini = false, bloque = false, fautes = 0, G,
      compteur = el('div', 'compteur', '<b>0</b><span>pas</span>'), record = el('p', 'record'), aide = aideT(), encore = el('button', 'petitB', 'Recommencer');
    consigne('Emmène Lison jusqu’au coffre par le chemin le plus court. On ne traverse ni l’eau ni les rochers !');
    function bout() { return chemin[chemin.length - 1]; }
    function dessiner() { G.efface('fait'); if (chemin.length > 1) G.ligne(chemin, 'fait'); G.pion(bout()); compteur.firstChild.textContent = chemin.length - 1; }
    function unPas(c) {
      var avant = chemin[chemin.length - 2];
      if (c[0] < 0 || c[1] < 0 || c[0] >= def.w || c[1] >= def.h) return false;
      if (avant && pareil(avant, c)) { chemin.pop(); son.tap(); return true; }   // revenir sur ses pas efface le dernier
      if (mur[C.cle(c)] || chemin.some(function (p) { return pareil(p, c); })) return false;
      chemin.push(c); son.pas(chemin.length); return true;
    }
    function recommencer() { chemin = [def.depart]; bloque = false; G.efface('aide'); dessiner(); }
    function arrivee() {
      var n = chemin.length - 1;
      if (n === def.min) { fini = true; G.case(def.tresor).querySelector('.objet').innerHTML = X.coffre(true); son.ouvre(); aide.textContent = n + ' pas : impossible de faire plus court !'; apres(1700, api.ok); return; }
      fautes++; bloque = true; api.erreur(compteur); record.innerHTML = 'Le plus court : <b>' + def.min + ' pas</b>'; aide.textContent = 'Tu as fait ' + n + ' pas. Il existe un chemin plus court !';
      apres(1600, function () {
        recommencer();
        if (fautes >= 2) G.ligne(C.route(def.w, def.h, def.depart, def.tresor, function (a, b) { return !mur[C.cle(b)]; }).slice(0, Math.ceil(def.min / 2) + 1), 'aide');   // l'aide : la moitié du bon chemin
      });
    }
    function aller(x, y) {
      var ici = bout(), dx = Math.sign(x - ici[0]), dy = Math.sign(y - ici[1]), bouge = false;
      if (fini || bloque || (dx && dy) || (!dx && !dy)) return;
      while (!pareil(ici, [x, y]) && unPas([ici[0] + dx, ici[1] + dy])) { bouge = true; ici = bout(); if (pareil(ici, def.tresor)) break; }
      if (!bouge) { son.mur(); return; }
      dessiner(); if (pareil(ici, def.tresor)) arrivee();
    }
    encore.addEventListener('click', function () { if (!fini && !bloque) { son.tap(); recommencer(); } });
    K.outil.appendChild(compteur); K.outil.appendChild(record); K.outil.appendChild(encore); K.outil.appendChild(aide);
    G = grille({ w: def.w, h: def.h, cls: 'ile court', dans: function (x, y) { return mur[x + ',' + y] === 'rocher' ? X.objet('rocher', 'dessus') : ''; },
      nom: function (x, y) { return 'Colonne ' + (x + 1) + ', ligne ' + (y + 1) + (mur[x + ',' + y] ? ' : ' + (mur[x + ',' + y] === 'eau' ? 'de l’eau' : 'un rocher') : ''); } });
    def.murs.forEach(function (m) { G.case([m.x, m.y]).classList.add(m.s); });
    G.marche(aller); G.pose(def.tresor, X.coffre(false)); G.case(def.depart).classList.add('depart');
    etat.touche = fleches(function (v) { var b = bout(); aller(b[0] + v[0], b[1] + v[1]); });
    K.travail.appendChild(G.el); dessiner();
  };

  // ---------- la carte qui tourne ----------
  MODULES.pivot = function (def, z, api) {
    var K = cadre(z, 'La carte à l’endroit'), QUOI = ['', 'd’un quart de tour vers la droite', 'd’un demi-tour', 'd’un quart de tour vers la gauche'], d2 = { w: def.n, h: def.n }, fautes = 0, fini = false, G, mini, pres;
    consigne('La grande carte a tourné ' + QUOI[def.tours] + '. Aide-toi des dessins pour retrouver la case de la croix, puis touche-la.');
    mini = ile(d2, { syms: def.syms, fixe: true, mini: true, nord: 0 }); mini.pose(def.tresor, X.croix());
    K.outil.appendChild(mini.el); K.outil.appendChild(el('p', '', 'Le <b>N</b> montre toujours le nord.'));
    pres = def.syms.filter(function (s) { return C.ecart([s.x, s.y], def.tresor) === 1; })[0];
    G = ile(d2, { syms: def.tournes, nord: def.tours, surCase: function (x, y, c) {
      var t;
      if (fini) return;
      if (pareil([x, y], def.image)) { fini = true; c.classList.remove('halo'); G.pose([x, y], X.croix(), 'pose'); son.bon(); apres(500, function () { c.querySelector('.objet').innerHTML = X.coffre(true); son.ouvre(); }); apres(1900, api.ok); return; }
      // l'aide : le repère voisin de la croix s'allume sur les deux cartes
      fautes++; api.erreur(c); t = C.tourner([pres.x, pres.y], def.n, def.tours);
      mini.case([pres.x, pres.y]).classList.add('vise'); G.case(t).classList.add('vise');
      if (fautes >= 3) G.case(def.image).classList.add('halo');
    } });
    K.travail.appendChild(G.el);
  };

  // ---------- la grande chasse : des indices à combiner ----------
  MODULES.chasse = function (def, z, api) {
    var K = cadre(z, 'Les indices'), nord = def.nord || 0, i = 0, fautes = 0, fini = false, G, ol = el('ol', 'indices'), ici = null, haut = el('div', 'instruments' + (nord ? ' tournee' : ''));
    consigne('La grande chasse ! Suis les indices un par un : touche chaque fois la case où Lison doit se rendre.' + (nord ? ' Attention, le nord n’est pas en haut !' : ''));
    haut.innerHTML = X.rose(nord) + '<div class="regle"><i></i><span>1 carreau = <b>10 pas</b></span></div>';
    function texte(e, n) {
      var S = D.symboles[e.s];
      if (e.k === 'lieu') return n ? 'Rejoins <b>' + S.le + '</b>.' : 'Pars <b>' + S.du + '</b>.';
      if (e.k === 'case') return (n ? 'Va dans la case ' : 'Pars de la case ') + '<b>' + nomCase(e.c) + '</b>.';
      if (e.k === 'pas') return 'Avance de <b>' + e.n + ' case' + (e.n > 1 ? 's' : '') + '</b> vers <b>' + D.cardinaux[e.d].le + '</b>.';
      return 'Fais <b>' + (e.n * 10) + ' pas</b> vers <b>' + D.cardinaux[e.d].le + '</b>.';
    }
    def.etapes.forEach(function (e, n) { ol.appendChild(el('li', '', '<span>' + texte(e, n) + '</span>')); });
    ol.appendChild(el('li', '', '<span>Creuse : le trésor est là !</span>'));
    function viser() { [].forEach.call(ol.children, function (li, n) { li.classList.toggle('ici', n === i); li.classList.toggle('fait', n < i); li.classList.toggle('cache', n > i); }); }
    function nettoie() { [].forEach.call(K.travail.querySelectorAll('.vise, .halo'), function (e) { e.classList.remove('vise', 'halo'); }); haut.classList.remove('vise'); }
    G = ile(def, { lettres: true, surCase: function (x, y, c) {
      var e = def.etapes[i], li = ol.children[i];
      if (fini) return;
      if (pareil([x, y], e.c)) {
        nettoie(); fautes = 0; if (ici) G.ligne([ici, e.c], 'fait'); ici = e.c; G.pion(ici); son.pas(i); i++; viser();
        if (i === def.etapes.length) { fini = true; apres(700, function () { G.pose(ici, X.coffre(true), 'pose'); son.ouvre(); }); apres(2300, api.ok); }
        return;
      }
      // l'aide dépend de l'indice : la colonne et la ligne, le dessin du lieu, la boussole, le nombre de carreaux
      fautes++; api.erreur(c);
      if (e.k === 'case') { G.haut.children[e.c[0]].classList.add('vise'); if (fautes >= 2) G.gauche.children[e.c[1]].classList.add('vise'); }
      else if (e.k === 'lieu') { if (!li.querySelector('svg')) li.insertAdjacentHTML('beforeend', X.sym(e.s)); }
      else { haut.classList.add('vise'); if (e.k === 'echelle' && fautes >= 2 && !li.querySelector('em')) li.firstChild.insertAdjacentHTML('beforeend', ' <em>(' + (e.n * 10) + ' pas, c’est ' + e.n + ' carreaux.)</em>'); }
      if (fautes >= 3) G.case(e.c).classList.add('halo');
    } });
    K.outil.appendChild(haut); K.outil.appendChild(ol); K.travail.appendChild(G.el); viser();
  };

  // ---------- les énigmes de grands.js : une carte, un carnet, et une case à toucher ou une réponse à choisir ----------
  MODULES.enigme = function (def, z, api) {
    var K = cadre(z, def.titre), fini = false, fautes = 0, G, rep, aide = aideT(), m = parCase(def.syms), ol, DEC = [[-0.13, -0.13], [0, 0], [0.13, 0.13]], L = 'ABCD', a = def.axes, w = a ? 2 * a[0] + 1 : def.w, h = a ? 2 * a[1] + 1 : def.h, lignes = '', i;
    consigne(def.consigne);
    function chaque(f) { for (var y = 0; y < h; y++) for (var x = 0; x < w; x++) f([x, y]); }
    function ecrire(c, cls, t) { var k = G.case(c); if (!k.querySelector('.' + cls)) k.appendChild(el('i', cls, String(t))); }
    function aider() {
      var A = def.aides[Math.min(fautes, def.aides.length) - 1];
      G.efface('aide'); [].forEach.call(K.travail.querySelectorAll('.c.vise'), function (c) { c.classList.remove('vise'); });
      if (A.trace) G.ligne(A.trace, 'aide'); if (A.trace2) G.ligne(A.trace2, 'aide');
      (A.vise || []).forEach(function (c) { G.case(c).classList.add('vise'); });
      if (A.compte) def.routes[0].forEach(function (c, n) { if (n) ecrire(c, 'rang', n); });
      if (A.altitudes) chaque(function (c) { ecrire(c, 'nomC', def.brut.H[c[1]][c[0]] * 100); });
      if (A.minutes) chaque(function (c) { ecrire(c, 'nomC', def.brut.minutes[def.brut.grille[c[1]][c[0]]]); });
      aide.textContent = A.t; if (fautes >= 3 && def.cible) G.case(def.cible).classList.add('halo'); ajuster();
    }
    function gagne() {
      fini = true; G.efface('aide'); [].forEach.call(K.travail.querySelectorAll('.halo'), function (c) { c.classList.remove('halo'); }); son.bon(); aide.classList.add('juste'); aide.textContent = def.fin; ajuster();
      function ouvre() {
        if (def.coffre) { G.pose(def.cible, X.coffre(true), 'pose'); son.ouvre(); }
        if (def.coffres) { G.case([def.solution, 0]).querySelector('.objet').innerHTML = X.coffre(true); son.ouvre(); }
        apres(2300, api.ok);
      }
      if (def.chemin) promener(G, def.chemin, ouvre, true); else ouvre();
    }
    function non(e) { fautes++; api.erreur(e); aider(); }
    if (def.dense || def.lignes.length > 3 || def.choix && def.rose) K.outil.classList.add('dense');
    if (def.rose) K.outil.appendChild(el('div', 'boiteRose', X.rose(0)));
    if (def.lignes.length) { ol = el('ul', 'carnet'); def.lignes.forEach(function (l) { ol.appendChild(el('li', '', l)); }); K.outil.appendChild(ol); }
    if (def.legende) { ol = el('ul', 'nuances'); def.legende.forEach(function (l) { ol.appendChild(el('li', '', '<i class="' + l[0] + '"></i>' + l[1])); }); K.outil.appendChild(ol); }
    if (def.choix) {
      rep = boutons(def.choix.map(function (t, n) { return def.abc ? '<i class="r' + n + '"></i>' + t : def.type === 'message' ? '<span translate="no">' + t + '</span>' : t; }), def.abc ? 'abc' : def.coffres || def.type === 'relatif' ? 'lettresB' + (def.coffres ? '' : ' motsB') : def.larges ? 'larges' : 'nombres', function (n, b) {
        if (fini || b.disabled) return;
        if (n === def.reponse) { b.classList.add('trouve'); gagne(); return; }
        b.disabled = true; b.classList.add('eteint'); non(b);
      });
      K.outil.appendChild(rep.el);
    }
    G = grille({ w: w, h: h, cls: (a ? 'noeuds repere' + (def.brut.globe ? ' globe' : '') : 'ile') + (def.coffres ? ' coffres' : ''), fixe: !def.cible, haut: def.lettres ? ABC.slice(0, w).split('') : null, gauche: def.gauche || (def.lettres ? suite(1, h) : null), bas: def.bas || null,
      dans: function (x, y) { return a ? '<i class="pt"></i>' : def.fond && def.fond[y][x].t ? '<i class="lettreC" translate="no">' + def.fond[y][x].t + '</i>' : m[x + ',' + y] ? X.sym(m[x + ',' + y]) : ''; },
      nom: function (x, y) { return a ? 'Point : ' + def.bas[x] + ', ' + def.gauche[y] : 'Case ' + nomCase([x, y]) + (m[x + ',' + y] ? ' : ' + D.symboles[m[x + ',' + y]].nom : ''); },
      surCase: function (x, y, c) { if (fini) return; if (pareil([x, y], def.cible)) { gagne(); return; } non(c); } });
    if (def.fond) chaque(function (c) { var k = def.fond[c[1]][c[0]].c; if (k) G.case(c).classList.add(k); });
    if (a) {
      for (i = 0; i < w; i++) lignes += 'M' + (i + 0.5) + ' .5V' + (h - 0.5); for (i = 0; i < h; i++) lignes += 'M.5 ' + (i + 0.5) + 'H' + (w - 0.5);
      G.trace.innerHTML = '<path class="lignes" d="' + lignes + '"/><path class="axes" d="M' + (a[0] + 0.5) + ' .3V' + (h - 0.3) + 'M.3 ' + (a[1] + 0.5) + 'H' + (w - 0.3) + '"/>';
    }
    if (def.drapeau) G.pose(def.drapeau, X.drapeau(), 'drapeauP');
    if (def.coffres) for (i = 0; i < w; i++) { G.pose([i, 0], X.coffre(false)); ecrire([i, 0], 'nomC', L[i]); }
    if (def.routes) def.routes.forEach(function (r, n) { G.ligne(r, def.abc ? 'route r' + n : 'route', def.abc ? DEC[n] : null); });
    if (def.arrivee) G.pose(def.arrivee, X.croix());
    if (def.depart) { G.case(def.depart).classList.add('depart'); G.pion(def.depart); }
    K.travail.appendChild(G.el); K.travail.appendChild(aide);
  };

  // ---------- mise en route ----------
  $('#decor').innerHTML = X.decor();
  ['#guideAccueil', '#guideBulle', '#guideFin'].forEach(function (s) { $(s).innerHTML = X.perroquet(); });
  $('#lisonAccueil').innerHTML = X.lison();
  $('[data-icone="4"]').innerHTML = X.scene('table', 'sur', 'crabe');
  $('[data-icone="7"]').innerHTML = X.rose(0);
  [].forEach.call(document.querySelectorAll('.badge'), function (b) { b.addEventListener('click', function () { audio(); son.bon(); choisirAge(choisirPorte(b.dataset.age)); }); });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(etat.age) + x[1]]; if (!s) return; audio(); son.tap(); choisirAge(s); }); });
  $('#maison').addEventListener('click', function () { son.tap(); if (corps.dataset.ecran === 'tableau') ecran('accueil'); else tableau(); });
  $('#suite').addEventListener('click', suivant);
  $('#redire').addEventListener('click', function () { audio(); parler(etat.dit); });
  [['#redireCarte', 'carte'], ['#redireChute', 'chute'], ['#redireFin', 'finale']].forEach(function (r) { $(r[0]).innerHTML = $('#redire').innerHTML; $(r[0]).addEventListener('click', function () { audio(); parler(etat[r[1]]); }); });
  $('#rejouer').addEventListener('click', function () { nouvelleSerie(); son.tap(); tableau(); });
  $('#changer').addEventListener('click', function () { son.tap(); ecran('accueil'); });
  var bSon = $('#son');
  function majSon() { bSon.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); bSon.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  bSon.addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); son.bon(); } });
  majSon();
  document.addEventListener('keydown', function (ev) {
    if (ev.ctrlKey || ev.metaKey || ev.altKey || !etat.touche || corps.dataset.ecran !== 'mission' || !$('#trouve').hidden) return;
    var t = ev.key, sur = document.activeElement;
    if ((t === 'Enter' || t === ' ') && sur && sur.tagName === 'BUTTON') return;   // laisser le bouton faire son travail
    if (t.length === 1 || t === 'Backspace' || t === 'Enter' || /^Arrow/.test(t)) { etat.touche(t); if (t === 'Backspace' || t === ' ' || /^Arrow/.test(t)) ev.preventDefault(); }
  });
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { sillage(); if (corps.dataset.ecran === 'mission') ajuster(); });
  window.addEventListener('resize', function () { sillage(); if (corps.dataset.ecran === 'mission') ajuster(); });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  // Pour le joueur automatique (outils/jouer.js) : l'étape en cours, à lire seulement.
  window.Tresor = { get encours() { return { ecran: corps.dataset.ecran, age: etat.age, i: etat.i, e: etat.e, def: corps.dataset.ecran === 'mission' ? etat.def : null, trouve: !$('#trouve').hidden, serie: etat.age ? memo.serie[etat.age] || 0 : 0 }; } };
  ecran('accueil');
})();
