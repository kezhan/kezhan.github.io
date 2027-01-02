// L'atelier des guirlandes : l'interface. La physique est dans sim.js, les défis dans defis.js.
// Rien ne sort du navigateur : la progression et le réglage du son restent dans localStorage.
(function () {
  'use strict';
  var S = window.Sim, D = window.Defis;
  function $(s, r) { return (r || document).querySelector(s); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var COUL = ['#ffd24d', '#ff6b5e', '#5fe0b7', '#6fc3ff', '#ff9ad5', '#b79bff'];
  var DIR = [[0, -1], [1, 0], [0, 1], [-1, 0]];
  var BORD = ['50 0', '100 50', '50 100', '0 50'];

  var plateau = $('#plateau'), tiroir = $('#tiroir'), bd = $('#bandeau'), guirlande = $('#guirlande');
  var memo = { muet: false, prise: false, fait: { '4': 0, '7': 0, '9': 0 }, hors: { '4': [], '7': [], '9': [] } };      // fait : combien de défis réussis à la suite ; hors : ceux que l'on a réussis plus loin, en sautant
  try {
    var lu = JSON.parse(localStorage.getItem('circuits-atelier') || 'null');
    if (lu) { memo.muet = !!lu.muet; memo.prise = !!lu.prise; memo.fait['4'] = borne(lu.fait && lu.fait['4'], '4'); memo.fait['7'] = borne(lu.fait && lu.fait['7'], '7'); memo.fait['9'] = borne(lu.fait && lu.fait['9'], '9'); ['4', '7', '9'].forEach(function (a) { var h = lu.hors && lu.hors[a]; if (Array.isArray(h)) memo.hors[a] = h.filter(function (x, i) { return x >= 0 && x < D[a].length && x % 1 === 0 && h.indexOf(x) === i; }); }); }
  } catch (x) { /* navigation privée : on joue sans mémoire */ }
  function borne(v, a) { v = Math.floor(+v); return v > 0 ? Math.min(D[a].length, v) : 0; }   // une sauvegarde abîmée ne doit pas casser le jeu
  function garde() { try { localStorage.setItem('circuits-atelier', JSON.stringify(memo)); } catch (x) { /* tant pis */ } }

  /* six étapes, une par année d'école (annees.js) : l'enfant arrive à la sienne, toutes restent ouvertes */
  var JR = window.Joueurs, ETAPES = D.ETAPES, marche = 0;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
  function fait(x) { return x[1] < memo.fait[x[0]] || memo.hors[x[0]].indexOf(x[1]) >= 0; }
  function eu(k) { return fait(ETAPES[marche].l[k]); }
  function noteDefi(k) {                     // fait[série] compte les défis réussis à la suite ; les autres sont dans hors
    if (eu(k)) return; var x = ETAPES[marche].l[k], a = x[0];
    memo.hors[a].push(x[1]); while (memo.hors[a].indexOf(memo.fait[a]) >= 0) memo.fait[a]++;
    memo.hors[a] = memo.hors[a].filter(function (n) { return n >= memo.fait[a]; }); garde();
  }
  function finie(m) { return ETAPES[m].l.every(fait); }
  function choisirMarche(p) {                // le niveau du joueur ; sans joueur, la porte touchée
    if (!joueur()) return p === '4' ? 0 : 2; var c = JR.difficulte();
    return c < 5 || c < 6 && !finie(0) ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5;
  }
  function propose() { var k = ETAPES[marche].l.findIndex(function (x) { return !fait(x); }); return k < 0 ? 0 : k; }
  function avance() { var l = ETAPES[marche].l; return Math.round(10 * l.filter(fait).length / l.length); }      // le jardin a dix groupes de lumières
  function entre() { audio(); commence(function () { charge(propose()); }); }
  function nomEtape(m) { return m ? 'Étape ' + m : 'Étape étoile, pour la maternelle'; }
  function majMarches() {
    $('#marches').innerHTML = ETAPES.map(function (x, m) { return '<button type="button" class="marche' + (finie(m) ? ' faite' : '') + (m === marche ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === marche) + '" aria-label="' + nomEtape(m) + '">' + (m || '★') + '</button>'; }).join('');
  }

  var age = '4', mode = 'defis', num = 0, e = null, els = [], fils = [], geste = null, fantome = null;
  var minuteries = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); }

  // typographie française : pas de retour à la ligne avant ? ! : ; (espace insécable)
  function typo(t) { return t.replace(/ ([?!:;])/g, '\u00a0$1'); }
  function typoDans(el) {
    var w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT, null), n;
    while ((n = w.nextNode())) if (/ [?!:;]/.test(n.nodeValue)) n.nodeValue = typo(n.nodeValue);
  }

  /* ------------------------------------------------------------------ sons et voix */
  var ac = null;
  function audio() {
    if (!ac) { try { ac = new (window.AudioContext || window.webkitAudioContext)(); } catch (x) { return null; } }
    if (ac.state === 'suspended') ac.resume();
    return ac;
  }
  function note(f, quand, duree, forme, vol, f2) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.04);
  }
  function son(q) {
    if (memo.muet) return;
    if (q === 'tic') note(560, 0, 0.07, 'triangle', 0.12, 760);
    else if (q === 'pose') { note(300, 0, 0.09, 'sine', 0.16, 520); note(780, 0.05, 0.08, 'triangle', 0.07); }
    else if (q === 'pop') note(520, 0, 0.1, 'sine', 0.12, 260);
    else if (q === 'clac') { note(150, 0, 0.05, 'square', 0.07); note(1100, 0.02, 0.04, 'triangle', 0.08); }
    else if (q === 'fixe') note(190, 0, 0.08, 'sine', 0.08);
    else if (q === 'non') { note(260, 0, 0.14, 'sine', 0.12, 200); note(200, 0.13, 0.2, 'sine', 0.1, 160); }
    else if (q === 'bzz') { note(72, 0, 0.36, 'sawtooth', 0.09); note(76, 0, 0.36, 'square', 0.04); }
    else if (q === 'aide') { note(880, 0, 0.1, 'sine', 0.07); note(1320, 0.09, 0.14, 'sine', 0.06); }
    else if (q === 'allume') note(660, 0, 0.16, 'sine', 0.1, 990);
    else if (q === 'ding') [1319, 1047].forEach(function (f, k) { note(f, k * 0.4, 0.7, 'sine', 0.16); note(f * 2.4, k * 0.4, 0.4, 'sine', 0.04); });
    else if (q === 'bravo') [523, 659, 784, 1047, 1319].forEach(function (f, k) { note(f, k * 0.09, 0.32, 'triangle', 0.13); note(f * 2, k * 0.09 + 0.02, 0.2, 'sine', 0.04); });
    else if (q === 'fin') [523, 659, 784, 659, 784, 1047, 1319, 1568].forEach(function (f, k) { note(f, k * 0.14, 0.4, 'triangle', 0.13); note(f / 2, k * 0.14, 0.4, 'sine', 0.06); });
  }
  var voix = null;
  function choisirVoix() {
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    var ici = v.filter(function (x) { return x.localService; });      // une voix de l'appareil, pas un service en ligne
    voix = ici.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || ici[0] || null;
  }
  // ce que dit la voix à 4 ans, où l’on ne lit pas : consignes, conseils, erreurs, bravos
  function dit4(t) { if (marche < 3) dire(t); }
  function dire(t) {
    if (memo.muet || !window.speechSynthesis || !voix) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(t.replace(/’/g, "'").replace(/\u00a0/g, ' '));
      u.voice = voix; u.lang = voix.lang; u.rate = 0.95; u.pitch = 1.1;
      speechSynthesis.speak(u);
    } catch (x) { /* pas de voix : la consigne reste écrite et montrée */ }
  }

  /* ------------------------------------------------------------------ étincelles (canvas) */
  // Les lueurs sont floues : une toile à l'échelle 1 suffit (quatre fois moins de points à remplir qu'en ×2),
  // et on n'efface à chaque image que le rectangle où l'on a dessiné.
  var toile = $('#etincelles'), tc = toile.getContext('2d'), grains = [], tourne = false, avant = 0, sale = null;
  function taille() { toile.width = innerWidth; toile.height = innerHeight; sale = null; mesureDecor(); mesureCourant(); }
  function eclats(x, y, n, c, genre) {
    if (CALME || document.hidden) return;
    for (var k = 0; k < n; k++) {
      var a = Math.random() * Math.PI * 2, v = genre === 'feu' ? 90 + Math.random() * 230 : 20 + Math.random() * 70;
      grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - (genre === 'feu' ? 0 : 60 + Math.random() * 80), vie: 0,
        max: genre === 'feu' ? 0.9 + Math.random() * 0.7 : 1.3 + Math.random() * 1.4, r: 2 + Math.random() * 3, c: c, g: genre, ph: Math.random() * 6 });
    }
    if (!tourne) { tourne = true; avant = 0; requestAnimationFrame(pas); }
  }
  function pas(t) {
    var dt = avant ? Math.min(0.05, (t - avant) / 1000) : 0.016, x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9; avant = t;
    if (sale) tc.clearRect(sale[0], sale[1], sale[2], sale[3]);
    tc.globalCompositeOperation = 'lighter';
    grains = grains.filter(function (g) {
      g.vie += dt; if (g.vie > g.max) return false;
      if (g.g === 'feu') { g.vy += 150 * dt; g.vx *= 0.985; g.vy *= 0.985; } else { g.vx += Math.sin(g.vie * 5 + g.ph) * 90 * dt; g.vy *= 0.992; }
      g.x += g.vx * dt; g.y += g.vy * dt;
      var a = 1 - g.vie / g.max, R = g.r * 3.4;
      if (g.x < -R || g.y < -R || g.x > toile.width + R || g.y > toile.height + R) return true;   // hors de l'écran : rien à peindre
      tc.fillStyle = g.c;
      tc.globalAlpha = a * 0.22; tc.beginPath(); tc.arc(g.x, g.y, R, 0, 7); tc.fill();
      tc.globalAlpha = a; tc.beginPath(); tc.arc(g.x, g.y, g.r, 0, 7); tc.fill();
      if (g.x - R < x0) x0 = g.x - R; if (g.y - R < y0) y0 = g.y - R; if (g.x + R > x1) x1 = g.x + R; if (g.y + R > y1) y1 = g.y + R;
      return true;
    });
    tc.globalAlpha = 1;
    sale = x1 > x0 ? [Math.floor(x0) - 2, Math.floor(y0) - 2, Math.ceil(x1 - x0) + 4, Math.ceil(y1 - y0) + 4] : null;
    if (grains.length) requestAnimationFrame(pas); else { tourne = false; if (sale) tc.clearRect(sale[0], sale[1], sale[2], sale[3]); sale = null; }
  }
  function eteintEclats() { grains = []; }       // la boucle s'arrête d'elle-même à l'image suivante, toile effacée

  /* ------------------------------------------------------------------ dessin des pièces */
  function demis(p) {                        // les demi-chemins d'une pièce, du bord vers le centre (repère non tourné)
    if (p.t === 'fil') {
      if (p.f === 'L') return [{ k: 0, d: 'M50 0Q50 25 62.5 37.5' }, { k: 1, d: 'M100 50Q75 50 62.5 37.5' }];
      return S.FORMES[p.f].map(function (k) { return { k: k, d: 'M' + BORD[k] + 'L50 50' }; });
    }
    var c = signes() ? { amp: 28, inter: 26, objet: 20, pile: 44 }[p.t] : { amp: 24, inter: 26, objet: 20, pile: 18 }[p.t];
    if (p.t === 'vv') return [{ k: 3, d: 'M0 50L50 50', v: 'M0 50L26 50' }, { k: 0, d: 'M50 0L50 50', v: 'M50 0L50 22' }, { k: 2, d: 'M50 100L50 50', v: 'M50 100L50 78' }];
    return [{ k: 3, d: 'M0 50L50 50', v: 'M0 50L' + c + ' 50' }, { k: 1, d: 'M100 50L50 50', v: 'M100 50L' + (100 - c) + ' 50' }];
  }
  var ICONES = {
    crayon: '<path d="M28 44h34l12 6-12 6H28z" fill="#ffb52e" stroke="#0a102b" stroke-width="2" stroke-linejoin="round"/><path d="M62 44l12 6-12 6z" fill="#f0dcb8"/><path d="M24 50h50" stroke="#565d78" stroke-width="5" stroke-linecap="round"/>',
    cle: '<circle cx="37" cy="50" r="9" fill="none" stroke="#dfe5f2" stroke-width="6"/><path class="trait-metal" d="M46 50h25M62 50v8M70 50v7"/>',
    cuillere: '<ellipse cx="38" cy="50" rx="11" ry="8.5" class="metal"/><path class="trait-metal" d="M48 50h24"/><path d="M33 47q5-3 9 0" fill="none" stroke="#fff" stroke-width="2" stroke-linecap="round" opacity=".7"/>',
    piece: '<circle cx="50" cy="50" r="18" fill="#ffcf5a" stroke="#d6922a" stroke-width="3"/><circle cx="50" cy="50" r="11.5" fill="none" stroke="#d6922a" stroke-width="2"/><path d="M47 45l4-3v15" fill="none" stroke="#d6922a" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>',
    gomme: '<g transform="rotate(-10 50 50)"><rect x="29" y="39" width="42" height="22" rx="5" fill="#ff9ad5"/><path d="M34 39h12v22H34a5 5 0 0 1-5-5V44a5 5 0 0 1 5-5z" fill="#6fc3ff"/><rect x="29" y="39" width="42" height="22" rx="5" fill="none" stroke="#0a102b" stroke-width="2"/></g>',
    ficelle: '<path d="M27 52c5-15 10 12 16 0s9 11 15-1 9 9 15-1" fill="none" stroke="#0a102b" stroke-width="8" stroke-linecap="round"/><path d="M27 52c5-15 10 12 16 0s9 11 15-1 9 9 15-1" fill="none" stroke="#ecd49b" stroke-width="4.5" stroke-linecap="round" stroke-dasharray="5 2.5"/>',
    trombone: '<path d="M66 42H36a8 8 0 0 0 0 16h30a5.5 5.5 0 0 0 0-11H40" fill="none" stroke="#0a102b" stroke-width="8" stroke-linecap="round"/><path d="M66 42H36a8 8 0 0 0 0 16h30a5.5 5.5 0 0 0 0-11H40" fill="none" stroke="#dfe5f2" stroke-width="4" stroke-linecap="round"/>',
    regle: '<rect x="24" y="40" width="52" height="20" rx="3" fill="#b79bff" stroke="#0a102b" stroke-width="2"/><path d="M31 40v8M38 40v5M45 40v8M52 40v5M59 40v8M66 40v5" stroke="#0a102b" stroke-width="2"/>',
    bouchon: '<path d="M33 37h34l4 26H29z" fill="#c98a55" stroke="#0a102b" stroke-width="2" stroke-linejoin="round"/><circle cx="42" cy="46" r="2" fill="#8f5a2e"/><circle cx="56" cy="43" r="1.6" fill="#8f5a2e"/><circle cx="50" cy="54" r="2" fill="#8f5a2e"/><circle cx="61" cy="55" r="1.6" fill="#8f5a2e"/><circle cx="38" cy="57" r="1.5" fill="#8f5a2e"/>'
  };
  function signes() { return !!(e && e.defi && e.defi.symboles); }      // le plan dessiné avec les signes des schémas
  var CREME = ' fill="none" stroke="#fff4dc" stroke-linecap="round"';
  function art(p, flux) {                    // flux : avec les points du courant dessinés (images de l'accueil seulement)
    var h = demis(p), rot = '<rect class="vide" width="100" height="100"/>', droit = '';
    ['gaine', 'lueur', 'fil'].forEach(function (cl) {
      h.forEach(function (s) { rot += '<path class="' + cl + '" data-k="' + s.k + '" d="' + (s.v || s.d) + '"/>'; });
    });
    if (flux) h.forEach(function (s) { rot += '<path class="flux" pathLength="50" d="' + s.d + '"/>'; });
    if (signes() && p.t === 'pile') {
      var pp = DIR[(1 + p.r) % 4]; rot += '<rect class="vide" x="10" y="14" width="80" height="72"/><path d="M56 20V80"' + CREME + ' stroke-width="5"/><path d="M44 34V66"' + CREME + ' stroke-width="11"/>';
      droit += '<path d="M' + (50 + pp[0] * 26 + (pp[0] ? 0 : 24) - 6) + ' ' + (50 + pp[1] * 26 - (pp[0] ? 24 : 0)) + 'h12M' + (50 + pp[0] * 26 + (pp[0] ? 0 : 24)) + ' ' + (50 + pp[1] * 26 - (pp[0] ? 24 : 0) - 6) + 'v12" fill="none" stroke="#ff6b5e" stroke-width="4" stroke-linecap="round"/>';
    } else if (signes() && p.t === 'amp') {
      droit += '<g class="ampoule" style="--c:' + COUL[(p.c || 0) % 6] + '"><rect class="vide" width="100" height="100"/><circle cx="50" cy="50" r="22" fill="#18214a" stroke="#fff4dc" stroke-width="5"/><circle class="feu" cx="50" cy="50" r="20"/><path d="M35 35L65 65M65 35L35 65"' + CREME + ' stroke-width="5"/></g>';
    } else if (signes() && p.t === 'inter') {
      rot += '<circle cx="26" cy="50" r="6" fill="#fff4dc"/><circle cx="74" cy="50" r="6" fill="#fff4dc"/><g class="levier"><rect x="-31" y="14" width="114" height="72" fill="none"/><path d="M26 50H74"' + CREME + ' stroke-width="6"/></g>';
    } else if (p.g === 'helice') {
      rot += '<circle cx="22" cy="50" r="6" fill="#f5e6c8"/><circle cx="78" cy="50" r="6" fill="#f5e6c8"/>';
      droit += '<circle cx="50" cy="50" r="27" fill="#0a102b"/><circle cx="50" cy="50" r="24" fill="#2b3a78"/><g class="pales"><rect class="vide" width="100" height="100"/>' + [0, 120, 240].map(function (a, i) { return '<path transform="rotate(' + a + ' 50 50)" d="M50 50C38 38 40 12 54 8c10 8 6 30-4 42z" fill="' + ['#ff6b5e', '#ffd24d', '#5fe0b7'][i] + '" stroke="#0a102b" stroke-width="2.5" stroke-linejoin="round"/>'; }).join('') + '<circle cx="50" cy="50" r="7" fill="#fff4dc" stroke="#0a102b" stroke-width="2.5"/></g>';
    } else if (p.g === 'cloche') {
      rot += '<circle cx="22" cy="50" r="6" fill="#f5e6c8"/><circle cx="78" cy="50" r="6" fill="#f5e6c8"/>';
      droit += '<circle cx="50" cy="50" r="29" fill="#0a102b"/><path class="ding" d="M16 30q-8 12 0 26M84 30q8 12 0 26" fill="none" stroke="#ffd24d" stroke-width="4" stroke-linecap="round"/><g class="battant"><rect class="vide" width="100" height="100"/><circle cx="50" cy="70" r="6" fill="#ff6b5e"/><path d="M50 26c-13 0-16 11-16 22 0 8-3 12-6 17h44c-3-5-6-9-6-17 0-11-3-22-16-22z" fill="#ffd24d" stroke="#0a102b" stroke-width="2.5" stroke-linejoin="round"/></g>';
    } else if (p.t === 'pile') {
      rot += '<rect x="14" y="28" width="68" height="44" rx="15" fill="#0a102b"/><rect x="82" y="41" width="7" height="18" rx="3.5" fill="#0a102b"/><rect x="81" y="44" width="5.5" height="12" rx="2.7" fill="#ffd24d"/>' +
        '<rect x="17" y="31" width="62" height="38" rx="12" fill="#fff1cf"/>' +
        '<path d="M29 31a12 12 0 0 0-12 12v14a12 12 0 0 0 12 12h3V31z" fill="#3b4aa0"/><path d="M64 31h3a12 12 0 0 1 12 12v14a12 12 0 0 1-12 12h-3z" fill="#ff6b5e"/>' +
        '<rect class="chaud" x="17" y="31" width="62" height="38" rx="12"/>';
      var pl = DIR[(1 + p.r) % 4], mn = DIR[(3 + p.r) % 4], px = 50 + pl[0] * 22, py = 50 + pl[1] * 22, mx = 50 + mn[0] * 22, my = 50 + mn[1] * 22;
      droit += '<path class="signe" d="M' + (px - 3.5) + ' ' + py + 'h7M' + px + ' ' + (py - 3.5) + 'v7M' + (mx - 3.5) + ' ' + my + 'h7"/>' +
        '<g class="visage"><path class="dort" d="M39 48q3.5 3 7 0M54 48q3.5 3 7 0M46 58h8"/>' +
        '<g class="vit"><circle class="oeil" cx="43" cy="47" r="3.6"/><circle class="oeil" cx="57" cy="47" r="3.6"/><path d="M43 55q7 7 14 0"/></g>' +
        '<path class="ko" d="M39 43l7 7M46 43l-7 7M54 43l7 7M61 43l-7 7M42 59q2.7-4 5.4 0t5.4 0t5.4 0"/></g>';
    } else if (p.t === 'amp') {
      rot += '<circle cx="24" cy="50" r="6" fill="#f5e6c8"/><circle cx="76" cy="50" r="6" fill="#f5e6c8"/>';
      droit += '<circle class="douille" cx="50" cy="50" r="22"/><g class="ampoule" style="--c:' + COUL[(p.c || 0) % 6] + '"><rect class="vide" width="100" height="100"/>' +
        '<circle class="verre" cx="50" cy="50" r="25"/><circle class="feu" cx="50" cy="50" r="25"/>' +
        '<path class="filament" d="M39 57q2-13 6-5t5 0t5 0q4-8 6 5"/><path class="reflet" d="M33 45a18 18 0 0 1 11-11"/></g>';
    } else if (p.t === 'inter') {
      rot += '<rect x="12" y="34" width="76" height="32" rx="16" fill="#0a102b" opacity=".6"/><circle cx="26" cy="50" r="7.5" fill="#f5e6c8"/><circle cx="74" cy="50" r="7.5" fill="#f5e6c8"/>' +
        '<g class="levier"><rect x="-31" y="14" width="114" height="72" fill="none"/><path d="M26 50H72" fill="none" stroke="#0a102b" stroke-width="13" stroke-linecap="round"/>' +
        '<path d="M26 50H72" fill="none" stroke="#fff1cf" stroke-width="8" stroke-linecap="round"/><circle cx="73" cy="50" r="9.5" fill="#ff6b5e" stroke="#0a102b" stroke-width="2.5"/></g>';
    } else if (p.t === 'vv') {
      rot += '<path d="M26 50L50 22M26 50L50 78" fill="none" stroke="#0a102b" stroke-width="26" stroke-linecap="round" stroke-linejoin="round" opacity=".5"/><circle cx="26" cy="50" r="7.5" fill="#f5e6c8"/><circle cx="50" cy="22" r="7.5" fill="#f5e6c8"/><circle cx="50" cy="78" r="7.5" fill="#f5e6c8"/>' +
        '<g transform="translate(26 50)"><g class="aiguille"><path d="M0 0H36" fill="none" stroke="#0a102b" stroke-width="13" stroke-linecap="round"/><path d="M0 0H36" fill="none" stroke="#fff1cf" stroke-width="8" stroke-linecap="round"/><circle cx="37" cy="0" r="9.5" fill="#ff6b5e" stroke="#0a102b" stroke-width="2.5"/></g></g>';
    } else if (p.t === 'objet') {
      rot += '<path d="M15 43h11l6 7-6 7H15z" fill="#f5e6c8" stroke="#0a102b" stroke-width="2" stroke-linejoin="round"/><path d="M85 43H74l-6 7 6 7h11z" fill="#f5e6c8" stroke="#0a102b" stroke-width="2" stroke-linejoin="round"/>';
      droit += ICONES[p.quoi] || '';
    }
    return { rot: rot, droit: droit };
  }
  function classes(p) { return 't-' + p.t + (p.g ? ' g-' + p.g : '') + (p.ferme ? ' ferme' : '') + (p.retire ? ' retire' : ''); }
  function corps(p, angle, flux) {
    var a = art(p, flux);
    return '<g class="corps"><rect class="vide" width="100" height="100"/><g class="rot" style="transform:rotate(' + angle * 90 + 'deg)">' + a.rot + '</g><g class="droit">' + a.droit + '</g></g>';
  }
  function svgPiece(p, plus, flux) { return '<g class="case ' + classes(p) + (plus || '') + '">' + corps(p, p.r, flux) + '</g>'; }
  function nomPiece(p) {
    return p.t === 'pile' ? 'une pile' : p.g === 'helice' ? 'une hélice' : p.g === 'cloche' ? 'une sonnette' : p.t === 'amp' ? 'une ampoule' : p.t === 'inter' ? 'un interrupteur' : p.t === 'vv' ? 'un va-et-vient' : p.t === 'objet' ? S.OBJETS[p.quoi].nom :
      { I: 'un fil droit', L: 'un fil coudé', T: 'un fil à trois branches', X: 'un croisement' }[p.f];
  }

  /* ------------------------------------------------------------------ le jardin */
  function hasard(g) { return function () { g = (g * 16807) % 2147483647; return g / 2147483647; }; }
  function courbe(p0, c, p1, t) { var u = 1 - t; return [u * u * p0[0] + 2 * u * t * c[0] + t * t * p1[0], u * u * p0[1] + 2 * u * t * c[1] + t * t * p1[1]]; }
  function lampe(x, y, c, r) {
    return '<circle class="h" cx="' + x + '" cy="' + y + '" r="' + r * 4.2 + '" fill="url(#hal-' + c + ')"/><circle class="b clign" style="--c:' + COUL[c] + '" cx="' + x + '" cy="' + y + '" r="' + r + '"/>';
  }
  function fil(p0, c, p1, n, couls) {
    var s = '<path d="M' + p0 + 'Q' + c + ' ' + p1 + '" fill="none" stroke="#0a102b" stroke-width="2.5"/>';
    for (var k = 0; k < n; k++) { var q = courbe(p0, c, p1, (k + 0.6) / (n + 0.2)); s += '<rect x="' + (q[0] - 2.5) + '" y="' + (q[1] - 1) + '" width="5" height="6" rx="1.5" fill="#0a102b"/>' + lampe(q[0].toFixed(1), (q[1] + 10).toFixed(1), couls[k % couls.length], 6.5); }
    return s;
  }
  function dessineDecor() {
    var r = hasard(7), k, s = '<defs><linearGradient id="ciel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#0d1538"/><stop offset=".4" stop-color="#252765"/>' +
      '<stop offset=".68" stop-color="#63397a"/><stop offset=".87" stop-color="#c9607a"/><stop offset="1" stop-color="#f6a56c"/></linearGradient>' +
      '<radialGradient id="lune-halo"><stop offset="0" stop-color="#fff4dc" stop-opacity=".5"/><stop offset="1" stop-color="#fff4dc" stop-opacity="0"/></radialGradient>';
    COUL.forEach(function (c, i) { s += '<radialGradient id="hal-' + i + '"><stop offset="0" stop-color="' + c + '" stop-opacity=".95"/><stop offset=".3" stop-color="' + c + '" stop-opacity=".42"/><stop offset="1" stop-color="' + c + '" stop-opacity="0"/></radialGradient>'; });
    s += '</defs><rect width="1200" height="620" fill="url(#ciel)"/>';
    // Les étoiles scintillent, les lampes clignotent, les lucioles volent : rien de tout cela n'est animé dans ce grand dessin
    // (le navigateur le repeindrait en entier à chaque image). Ce sont des calques posés dessus (#calques), dont on n'anime
    // que l'opacité ou la position d'ensemble : la carte graphique s'en charge, le jeu reste fluide sur une tablette.
    var ciel = ['', '', ''], cache = [[190, 330, 135], [70, 385, 100], [305, 372, 98], [150, 262, 105], [262, 280, 92], [1030, 150, 50]];
    for (k = 0; k < 70; k++) {
      r();
      var ex = Math.round(r() * 1200), ey = Math.round(r() * r() * 440), er = (0.8 + r() * 1.6).toFixed(1);
      if (cache.some(function (c) { return (ex - c[0]) * (ex - c[0]) + (ey - c[1]) * (ey - c[1]) < c[2] * c[2]; })) continue;   // derrière l'arbre ou la lune
      ciel[k % 3] += '<circle cx="' + ex + '" cy="' + ey + '" r="' + er + '" fill="#fff4dc"/>';
    }
    s += '<circle cx="1030" cy="150" r="150" fill="url(#lune-halo)"/><circle cx="1030" cy="150" r="46" fill="#fff4dc"/><circle cx="1014" cy="138" r="9" fill="#f0e0b8"/><circle cx="1046" cy="166" r="6" fill="#f0e0b8"/><circle cx="1036" cy="128" r="4" fill="#f0e0b8"/>';
    // collines, mare, sol
    s += '<path d="M0 580Q160 520 330 566T700 552T1020 560T1200 540V800H0Z" fill="#3f2f72"/>' +
      '<path d="M0 640Q230 580 470 632T900 622T1200 630V800H0Z" fill="#2a2a63"/>' +
      '<g transform="translate(1104 0)"><rect x="-7" y="560" width="14" height="110" rx="5" fill="#1b1f4d"/><circle cx="0" cy="540" r="58" fill="#1c3a57"/><circle cx="-34" cy="566" r="36" fill="#1c3a57"/><circle cx="32" cy="570" r="34" fill="#214a63"/></g>' +
      '<path d="M0 716Q300 684 600 712T1200 700V800H0Z" fill="#171d47"/>' +
      '<ellipse cx="830" cy="742" rx="170" ry="26" fill="#3a4a93" opacity=".75"/><path d="M760 740h70M800 750h90M860 734h46" stroke="#fff4dc" stroke-width="3" stroke-linecap="round" opacity=".35"/>';
    for (k = 0; k < 26; k++) { var gx = Math.round(r() * 1200), gy = 730 + Math.round(r() * 60); s += '<path d="M' + gx + ' ' + gy + 'l-5-12M' + gx + ' ' + gy + 'l1-15M' + gx + ' ' + gy + 'l6-11" stroke="#25306a" stroke-width="2.5" stroke-linecap="round"/>'; }
    // l'arbre
    s += '<path d="M158 800Q182 690 172 560L158 440H228L212 560Q204 690 238 800Z" fill="#3a2848"/>' +
      '<path d="M206 546Q262 524 300 452" fill="none" stroke="#3a2848" stroke-width="13" stroke-linecap="round"/><path d="M176 526Q118 508 84 462" fill="none" stroke="#3a2848" stroke-width="11" stroke-linecap="round"/>' +
      '<circle cx="190" cy="330" r="135" fill="#1b4a5a"/><circle cx="70" cy="385" r="100" fill="#1b4a5a"/><circle cx="305" cy="372" r="98" fill="#1b4a5a"/>' +
      '<circle cx="150" cy="262" r="105" fill="#215a66"/><circle cx="262" cy="280" r="92" fill="#215a66"/>' +
      '<circle cx="120" cy="300" r="60" fill="#2c7479" opacity=".7"/><circle cx="240" cy="250" r="48" fill="#2c7479" opacity=".7"/><circle cx="62" cy="362" r="40" fill="#2c7479" opacity=".6"/>';
    // 7 : la guirlande de l'arbre
    s += '<g class="lum" data-n="7">' + fil([36, 398], [185, 474], [334, 398], 7, [1, 0, 2, 4, 3, 0, 1]) + '</g>';
    // 6 : le lampion de la branche
    s += '<g class="lum" data-n="6"><path d="M300 452v24" stroke="#0a102b" stroke-width="2.5"/><circle class="h" cx="300" cy="496" r="62" fill="url(#hal-4)"/>' +
      '<ellipse class="b" style="--c:#ff9ad5" cx="300" cy="496" rx="16" ry="20"/><path d="M290 480q-6 16 0 32M310 480q6 16 0 32M300 476v40" fill="none" stroke="#0a102b" stroke-width="1.5" opacity=".45"/>' +
      '<rect x="294" y="473" width="12" height="5" rx="2" fill="#0a102b"/><path d="M300 516v10" stroke="#0a102b" stroke-width="2.5" stroke-linecap="round"/></g>';
    // le poteau et 3 : sa guirlande
    s += '<rect x="23" y="508" width="9" height="232" rx="4" fill="#4a3350"/><circle cx="27.5" cy="507" r="7" fill="#4a3350"/>' +
      '<g class="lum" data-n="3">' + fil([122, 490], [72, 566], [28, 510], 4, [2, 0, 1, 3]) + '</g>';
    // l'échelle et la cabane
    s += '<path d="M142 572L134 736M168 572L162 736M140 600h27M139 626h26M138 652h26M137 678h26M136 704h26" fill="none" stroke="#8a5a3a" stroke-width="5" stroke-linecap="round"/>' +
      '<path d="M128 572L172 622M262 572L216 622" stroke="#5c3b2c" stroke-width="8" stroke-linecap="round"/><rect x="114" y="562" width="162" height="13" rx="4" fill="#8a5636"/>' +
      '<rect x="134" y="484" width="122" height="80" rx="4" fill="#c7774a"/><path d="M164 486v76M195 486v76M226 486v76" stroke="#a9603a" stroke-width="2"/>' +
      '<path d="M116 492L195 430L274 492Z" fill="#e2574c" stroke="#b83f3a" stroke-width="4" stroke-linejoin="round"/><path d="M150 478l45-35" stroke="#ff8a7a" stroke-width="4" stroke-linecap="round" opacity=".7"/>' +
      '<path d="M150 564V530a15 15 0 0 1 30 0v34z" fill="#6e4129"/><circle cx="174" cy="548" r="2.5" fill="#ffd24d"/>';
    // 2 : la fenêtre
    s += '<g class="lum" data-n="2"><circle class="h" cx="222" cy="524" r="58" fill="url(#hal-0)"/><circle class="b" style="--c:#ffe08a" cx="222" cy="524" r="17"/>' +
      '<path d="M222 507v34M205 524h34" stroke="#6e4129" stroke-width="3"/><circle cx="222" cy="524" r="17" fill="none" stroke="#6e4129" stroke-width="4"/></g>';
    // 1 : la lanterne de la porte
    s += '<g class="lum" data-n="1"><path d="M126 494v12" stroke="#0a102b" stroke-width="2.5"/><circle class="h" cx="126" cy="517" r="46" fill="url(#hal-0)"/>' +
      '<rect class="b" style="--c:#ffd24d" x="118" y="507" width="16" height="20" rx="4"/><rect x="116" y="504" width="20" height="5" rx="2" fill="#0a102b"/><rect x="116" y="526" width="20" height="4" rx="2" fill="#0a102b"/></g>';
    // 9 : les trois lampions sous la cabane
    s += '<g class="lum" data-n="9"><path d="M200 575v14M225 575v20M250 575v12" stroke="#0a102b" stroke-width="2"/>' + lampe(200, 597, 3, 8) + lampe(225, 603, 2, 8) + lampe(250, 595, 5, 8) + '</g>';
    // 10 : l'étoile du toit
    s += '<g class="lum" data-n="10"><circle class="h" cx="195" cy="412" r="70" fill="url(#hal-0)"/>' +
      '<path class="b clign" style="--c:#ffd24d" d="M195 392l5.6 12.4 13.5 1.5-10 9.2 2.7 13.3-11.8-6.7-11.8 6.7 2.7-13.3-10-9.2 13.5-1.5z" stroke="#0a102b" stroke-width="1.5" stroke-linejoin="round"/></g>';
    // 4 : le tipi
    s += '<g class="lum" data-n="4"><ellipse class="h" cx="80" cy="712" rx="104" ry="84" fill="url(#hal-0)"/><path d="M80 644l-9-16M80 644l9-16" stroke="#4a3350" stroke-width="4" stroke-linecap="round"/>' +
      '<path class="b" style="--c:#ffdf9a" d="M28 756L80 642L132 756Z" stroke="#0a102b" stroke-width="2" stroke-linejoin="round"/><path d="M53 702h54M41 728h78" stroke="#e2574c" stroke-width="4" opacity=".75"/>' +
      '<path d="M64 756L80 706L96 756Z" fill="#3a2848"/></g>';
    // 5 : les champignons
    s += '<g class="lum" data-n="5">';
    [[262, 764, 1], [292, 776, 0], [318, 760, 2]].forEach(function (m) {
      s += '<circle class="h" cx="' + m[0] + '" cy="' + (m[1] - 4) + '" r="34" fill="url(#hal-' + m[2] + ')"/><rect x="' + (m[0] - 4) + '" y="' + (m[1] - 2) + '" width="8" height="14" rx="3" fill="#f0e0b8"/>' +
        '<path class="b" style="--c:' + COUL[m[2]] + '" d="M' + (m[0] - 14) + ' ' + m[1] + 'a14 12 0 0 1 28 0z"/>';
    });
    s += '</g>';
    $('#decor').innerHTML = s;
    // 8 : les lucioles, en deux vols
    var vols = ['', ''];
    [[40, 604], [96, 648], [152, 690], [232, 654], [292, 612], [312, 694], [204, 726], [60, 676], [258, 566], [336, 640]].forEach(function (l, i) {
      vols[i % 2] += '<circle class="h" cx="' + l[0] + '" cy="' + l[1] + '" r="16" fill="url(#hal-l)"/><circle class="b" style="--c:#eaff9a" cx="' + l[0] + '" cy="' + l[1] + '" r="3.2" opacity=".9"/>';
    });
    // le voile sombre qui passe sur les lampes allumées pour les faire clignoter : une copie de chaque lampe
    var voile = '';
    $$('#decor .clign').forEach(function (b) {
      var n = b.closest('.lum').getAttribute('data-n');
      voile += b.tagName.toLowerCase() === 'circle' ? '<circle class="v" data-n="' + n + '" cx="' + b.getAttribute('cx') + '" cy="' + b.getAttribute('cy') + '" r="' + b.getAttribute('r') + '"/>' :
        '<path class="v" data-n="' + n + '" d="' + b.getAttribute('d') + '"/>';
    });
    function calque(cl, x, y, w, h, dedans, plus) {
      return '<svg class="cq ' + cl + '" viewBox="' + x + ' ' + y + ' ' + w + ' ' + h + '" style="--x:' + x + ';--y:' + y + ';--w:' + w + ';--h:' + h + '"' + (plus || '') + '>' + dedans + '</svg>';
    }
    var halo = '<defs><radialGradient id="hal-l"><stop offset="0" stop-color="' + COUL[2] + '" stop-opacity=".95"/><stop offset=".3" stop-color="' + COUL[2] + '" stop-opacity=".42"/><stop offset="1" stop-color="' + COUL[2] + '" stop-opacity="0"/></radialGradient></defs>';
    $('#calques').innerHTML = calque('scint s1', 0, 0, 1200, 445, ciel[0]) + calque('scint s2', 0, 0, 1200, 445, ciel[1]) + calque('scint s3', 0, 0, 1200, 445, ciel[2]) +
      calque('veille', 20, 380, 330, 240, voile) +
      calque('lum vole', 0, 530, 380, 240, halo + vols[0], ' data-n="8"') + calque('lum vole v2', 0, 530, 380, 240, vols[1], ' data-n="8"');
  }
  // les calques suivent exactement le grand dessin : --u est la taille à l'écran d'une unité du décor
  function mesureDecor() {
    var r = $('#decor').getBoundingClientRect();
    if (r.width) $('#calques').style.setProperty('--u', Math.max(r.width / 1200, r.height / 800) + 'px');
  }
  function majDecor(n, pop) {
    $$('.lum').forEach(function (g) {
      var k = +g.getAttribute('data-n'), on = k <= n;
      if (on && pop && !g.classList.contains('on')) { g.classList.add('pop'); setTimeout(function () { g.classList.remove('pop'); }, 800); }
      g.classList.toggle('on', on);
    });
    $$('#calques .v').forEach(function (v) { v.classList.toggle('on', +v.getAttribute('data-n') <= n); });
  }

  /* ------------------------------------------------------------------ le plan de travail */
  function dessinePlateau() {
    var w = e.w, h = e.h, s = '', x, y, i, p;
    plateau.setAttribute('viewBox', '-8 -8 ' + (w * 100 + 16) + ' ' + (h * 100 + 16));
    plateau.style.setProperty('--w', w); plateau.style.setProperty('--h', h);
    for (y = 0; y <= h; y++) for (x = 0; x <= w; x++) s += '<circle class="pt" cx="' + x * 100 + '" cy="' + y * 100 + '" r="3"/>';
    s += '<g id="cases">';
    for (i = 0; i < w * h; i++) {
      p = e.cases[i]; x = i % w; y = (i - x) / w;
      s += '<g class="case' + (p ? ' ' + classes(p) : '') + (e.fentes[i] ? ' fente' : '') + (e.tourne[i] ? ' tourne' : '') + (p && e.pose[i] ? ' pose' : '') +
        '" data-i="' + i + '" transform="translate(' + x * 100 + ' ' + y * 100 + ')"><rect class="touche" width="100" height="100"/>';
      if (e.fentes[i] && !p) {
        s += '<rect class="trou" x="8" y="8" width="84" height="84" rx="18"/>';
        // à 4 ans, le trou montre en pointillé la forme du fil qui manque : la consigne dit de chercher « la même forme »
        if (e.fixe && e.solution[i] && e.solution[i].t === 'fil') s += '<g class="ombre">' + corps(e.solution[i], e.solution[i].r) + '</g>';
      }
      else if (p && e.tourne[i]) s += '<circle class="plaque ronde" cx="50" cy="50" r="46"/><path class="fleche" d="M12 34A41 41 0 0 1 34 12M34 12l-9 0M34 12l-2 9M88 66A41 41 0 0 1 66 88M66 88l9 0M66 88l2-9"/>';
      else if (p && e.pose[i]) s += '<rect class="plaque" x="5" y="5" width="90" height="90" rx="18"/>';
      if (p) s += corps(p, e.angle[i]);
      // le sens voulu : deux flèches autour de l'hélice
      if (p && p.g === 'helice' && !e.libre && e.defi.but && e.defi.but.sens) s += '<g class="voulu"' + (e.defi.but.sens[p.c] < 0 ? ' transform="translate(100 0) scale(-1 1)"' : '') + '><path d="M14 30A41 41 0 0 1 50 7M50 7l-9-5M50 7l-7 8M86 70A41 41 0 0 1 50 93M50 93l9 5M50 93l7-8"/></g>';
      s += '</g>';
    }
    s += '</g><g id="halos">';
    for (i = 0; i < w * h; i++) {
      p = e.cases[i]; if (!p || p.t !== 'amp' || p.g) continue;
      x = i % w; y = (i - x) / w;
      s += '<g transform="translate(' + (x * 100 + 50) + ' ' + (y * 100 + 50) + ')"><g class="halo" data-h="' + i + '" style="--c:' + COUL[(p.c || 0) % 6] + '"><circle r="86" fill="url(#hal-' + (p.c || 0) % 6 + ')"/><g class="rayons">';
      for (var k = 0; k < 8; k++) s += '<path d="M0 -37V-46" transform="rotate(' + k * 45 + ')"/>';
      s += '</g></g></g>';
    }
    s += '</g><g id="aides"></g>';
    plateau.innerHTML = s;
    plateau.classList.toggle('libre', !!e.libre); $('#jeu').classList.toggle('symboles', signes());
    if (!(e.repos > Date.now())) plateau.classList.remove('repos');
    els = $$('.case', plateau);
    fils = els.map(function (el) {             // les morceaux de fil de chaque case, rangés par côté, pour ne pas les rechercher à chaque coup
      var o = {};
      $$('[data-k]', el).forEach(function (n) { var k = n.getAttribute('data-k'); (o[k] = o[k] || []).push(n); });
      return o;
    });
    mesureCourant();
  }
  function dessineTiroir() {
    tiroir.innerHTML = e.tiroir.map(function (t, n) {
      var nom = t.p.t === 'objet' ? '<span>' + S.OBJETS[t.p.quoi].court + '</span>' : '';
      return '<button type="button" class="piece' + (t.ou >= 0 ? ' partie' : '') + (e.choix === n ? ' choisie' : '') + '" data-n="' + n + '" aria-label="' + nomPiece(t.p) + '">' +
        '<svg viewBox="0 0 100 100">' + svgPiece(t.p) + '</svg>' + nom + '</button>';
    }).join('');
    tiroir.hidden = !e.tiroir.length;
    ajusteTiroir();
  }
  function ajusteTiroir() {                  // beaucoup de pièces (atelier libre) : on les rétrécit pour qu'elles tiennent toutes
    tiroir.style.removeProperty('--cote');
    var n = e ? e.tiroir.length : 0;
    if (!n || getComputedStyle(tiroir).flexWrap === 'wrap') return;
    var place = (tiroir.clientWidth - (n - 1) * 10) / n;
    if (place < tiroir.clientHeight) tiroir.style.setProperty('--cote', Math.floor(place) + 'px');
  }
  function dessineObjectif() {
    var but = (e.defi && e.defi.but) || {}, s = '';
    if (!e.libre && !but.logique) S.ampoules(e.solution).forEach(function (i, k) {
      var on = !but.seules || but.seules.indexOf(k) >= 0;
      s += '<i class="but ' + (on ? 'on' : 'off') + '" data-i="' + i + '" data-k="' + k + '" style="--c:' + COUL[(e.solution[i].c || 0) % 6] + '"></i>';
    });
    $('#objectif').innerHTML = s;
  }

  function calcule() {
    var res = S.simuler(e.w, e.h, e.cases), but = (e.defi && e.defi.but) || {}, allumees = 0;
    plateau.classList.toggle('court', res.court);
    flots = []; trous = [];
    e.cases.forEach(function (p, i) {
      if (!p) { if (e.fentes[i] && !e.libre) trous.push(i); return; }
      var el = els[i], r = res.cases[i];
      S.portsCanon(p).forEach(function (k) {
        var cur = r.i[(k + p.r) % 4], q = Math.abs(cur) / S.I_NOM, on = q > 0.04;
        (fils[i][k] || []).forEach(function (n) { n.classList.toggle('vif', on); });
        if (on) flots.push(flot(i, p, k, cur < 0, Math.max(0.13, Math.min(2.2, 0.5 / q))));
      });
      if (p.t === 'amp') {
        var lum = p.retire ? 0 : r.p, vive = lum >= S.ALLUMEE, halo = $('[data-h="' + i + '"]', plateau);
        if (vive) allumees++;
        el.classList.toggle('allume', vive); el.style.setProperty('--p', Math.min(1.3, lum).toFixed(2));
        if (halo) { halo.classList.toggle('allume', vive); halo.style.setProperty('--p', Math.min(1.3, lum).toFixed(2)); }
        if (p.g === 'helice') el.classList.toggle('rebours', S.sensDe(p, r) < 0);
        if (p.g === 'cloche' && vive && !e.sonne) son('ding'); if (p.g === 'cloche') e.sonne = vive;
        var b = $('#objectif [data-i="' + i + '"]');
        if (b) {
          var cible = b.classList.contains('on');
          b.classList.toggle('fait', but.niveaux ? lum >= but.niveaux[+b.getAttribute('data-k')][0] && lum <= but.niveaux[+b.getAttribute('data-k')][1] : cible ? lum >= (but.fort ? S.FORTE : S.ALLUMEE) : lum < S.ETEINTE);
          b.classList.toggle('faible', cible && vive && lum < S.FORTE);
        }
      }
      if (p.t === 'pile') { var ko = Math.abs(r.I) > 8; el.classList.toggle('ko', ko); el.classList.toggle('vit', !ko && Math.abs(r.I) > 0.04 * S.I_NOM); }
    });
    if (e.libre) majDecor(Math.min(10, allumees), true);
    if (allumees > (e.allumees || 0) && !e.fini) son('allume');
    e.allumees = allumees;
    if (!e.fini && !e.libre && S.gagne(e.defi.but, res, e.cases)) reussi();
    lanceCourant();
    return res;
  }

  /* ------------------------------------------------------------------ le courant qui coule (canvas posé sur le plan) */
  // Les petits points qui avancent dans les fils et le battement des trous sont dessinés sur une toile, pas dans le SVG :
  // animer des dizaines de tracés SVG obligeait le navigateur à tout recalculer et repeindre à chaque image.
  // La boucle ne tourne que s'il y a du courant ou un trou à montrer, et s'arrête quand l'onglet est caché.
  var toileC = $('#courant'), cc = toileC.getContext('2d'), flots = [], trous = [], coule = false, repere = null;
  function tournePt(x, y, r) { for (; r > 0; r--) { var t = x; x = 100 - y; y = t; } return [x, y]; }
  function flot(i, p, k, inv, duree) {       // un demi-chemin, du bord de la case vers son centre, dans le repère du plan
    var x = i % e.w * 100, y = (i - i % e.w) / e.w * 100, coude = p.t === 'fil' && p.f === 'L';
    var a = [[50, 0], [100, 50], [50, 100], [0, 50]][k], b = coude ? [62.5, 37.5] : [50, 50], c = coude ? (k === 0 ? [50, 25] : [75, 50]) : null;
    a = tournePt(a[0], a[1], p.r); b = tournePt(b[0], b[1], p.r); if (c) c = tournePt(c[0], c[1], p.r);
    return { a: [a[0] + x, a[1] + y], b: [b[0] + x, b[1] + y], c: c && [c[0] + x, c[1] + y], inv: inv, d: duree,
      vu: p.t === 'fil' ? 50 : { amp: 24, inter: 26, objet: 20, pile: 18, vv: k === 3 ? 26 : 22 }[p.t] };      // sous une ampoule ou une pile, on ne voit que le bout du fil
  }
  function mesureCourant() {
    if (!e || $('#jeu').hidden) return;
    var z = $('#zone').getBoundingClientRect(), m = plateau.getScreenCTM(), d = Math.min(2, window.devicePixelRatio || 1);
    if (!m || !z.width) return;
    var w = Math.round(z.width * d), h = Math.round(z.height * d);
    if (toileC.width !== w || toileC.height !== h) { toileC.width = w; toileC.height = h; }
    repere = { k: m.a * d, x: (m.e - z.left) * d, y: (m.f - z.top) * d };
    if (!coule) dessineCourant(performance.now());
  }
  function dessineCourant(t) {
    cc.setTransform(1, 0, 0, 1, 0, 0); cc.clearRect(0, 0, toileC.width, toileC.height);
    if (!repere || !e) return;
    cc.setTransform(repere.k, 0, 0, repere.k, repere.x, repere.y);
    if (trous.length && !e.fini) {
      cc.fillStyle = 'rgba(255,210,77,' + (CALME ? 0.06 : 0.065 - 0.065 * Math.cos(t / 1600 * 6.2832)).toFixed(3) + ')';
      cc.beginPath();
      trous.forEach(function (i) {
        var x = i % e.w * 100 + 8, y = (i - i % e.w) / e.w * 100 + 8, c = 84, r = 18;
        cc.moveTo(x + r, y); cc.arcTo(x + c, y, x + c, y + c, r); cc.arcTo(x + c, y + c, x, y + c, r); cc.arcTo(x, y + c, x, y, r); cc.arcTo(x, y, x + c, y, r); cc.closePath();
      });
      cc.fill();
    }
    if (!flots.length) return;
    cc.fillStyle = '#fffbe6'; cc.beginPath();
    flots.forEach(function (f) {
      var ph = CALME ? 0.5 : (t / 1000 / f.d) % 1, j, s, u, v, x, y;
      if (f.inv) ph = 1 - ph;
      for (j = 0; j < 2; j++) {
        s = (ph + j) * 25; if (s > f.vu) continue;
        u = s / 50; v = 1 - u;
        if (f.c) { x = v * v * f.a[0] + 2 * v * u * f.c[0] + u * u * f.b[0]; y = v * v * f.a[1] + 2 * v * u * f.c[1] + u * u * f.b[1]; }
        else { x = v * f.a[0] + u * f.b[0]; y = v * f.a[1] + u * f.b[1]; }
        cc.moveTo(x + 3.25, y); cc.arc(x, y, 3.25, 0, 6.2832);
      }
    });
    cc.fill();
  }
  function boucleCourant(t) {
    coule = false;
    dessineCourant(t);
    if (!e || CALME || document.hidden || !(flots.length || (trous.length && !e.fini))) return;
    coule = true; requestAnimationFrame(boucleCourant);
  }
  function lanceCourant() { if (!coule) { coule = true; requestAnimationFrame(boucleCourant); } }
  document.addEventListener('visibilitychange', function () { if (document.hidden) eteintEclats(); else if (e) lanceCourant(); });
  if (window.ResizeObserver) new ResizeObserver(function () { mesureCourant(); }).observe($('#zone'));

  /* ------------------------------------------------------------------ messages et aides */
  var tMsg = 0, tAide = 0, tAideFin = 0, RAPPEL = 900;      // RAPPEL : l'aide qui vient après beaucoup d'essais, expliquée comme si on l'avait demandée
  function message(t, ton) {
    var c = $('#consigne');
    clearTimeout(tMsg);
    c.textContent = typo(t); c.className = ton || '';
    if (ton) tMsg = setTimeout(function () { if (e) message(e.libre ? TEXTE_LIBRE : e.defi.dire); }, 6500);
  }
  var TEXTE_COURT = 'Court-circuit ! Le courant prend un raccourci : la pile chauffe et les ampoules restent éteintes.';
  var REBOURS = 'L’hélice tourne, mais à l’envers ! Le courant arrive par le mauvais côté.';
  var DOUCEMENT = 'Doucement ! Regarde bien par où passe le chemin.';
  var TEXTE_LIBRE = 'Glisse les pièces sur le plan, touche-les pour les tourner. Invente tes circuits !';

  function ecarts() {
    var l = [], ordre = { remplace: 0, pose: 1, tourne: 2, visse: 3, bascule: 4 }, libre = e.defi.ordre === 'libre' && e.fentes.every(function (f, i) { return !f || e.cases[i]; });
    e.solution.forEach(function (s, i) {
      var c = e.cases[i];
      if (!s) { if (c) l.push({ i: i, quoi: 'remplace' }); return; }
      if (!c) { l.push({ i: i, quoi: 'pose' }); return; }
      if (libre && e.fentes[i]) return;       // les trous sont pleins, et l'ordre est libre
      if (c.t !== s.t || (c.g || '') !== (s.g || '') || (c.t === 'fil' && c.f !== s.f) || (c.t === 'objet' && (S.OBJETS[c.quoi].conduit !== S.OBJETS[s.quoi].conduit || S.OBJETS[c.quoi].r !== S.OBJETS[s.quoi].r))) l.push({ i: i, quoi: 'remplace' });
      else if (!S.memesPorts(c, s)) l.push({ i: i, quoi: e.pose[i] && e.fixe ? 'remplace' : 'tourne' });
      else if (c.retire) l.push({ i: i, quoi: 'visse' });
      else if (c.t === 'inter' && c.ferme !== s.ferme && !(e.defi.but && e.defi.but.logique)) l.push({ i: i, quoi: 'bascule' });
    });
    return l.sort(function (a, b) { return ordre[a.quoi] - ordre[b.quoi]; });
  }
  function cacheAide() {
    clearTimeout(tAideFin);
    var a = $('#aides'); if (a) a.innerHTML = '';
    $$('.piece.clin').forEach(function (b) { b.classList.remove('clin'); });
  }
  // ce que dit le coup de pouce : où est le souci, et quoi faire
  function texteAide(a) {
    var c = e.cases[a.i], s = e.solution[a.i];
    if (a.quoi === 'visse') return 'Cette ampoule est dévissée : le courant ne peut pas la traverser. Touche-la pour la revisser !';
    if (a.quoi === 'tourne' && s.t === 'pile' && e.defi.astuce) return e.defi.astuce;
    if (a.quoi === 'tourne' && s.t === 'pile') return 'Regarde cette pile : le + de l’une doit toucher le − de l’autre. Touche-la pour la tourner !';
    if (e.defi.astuce && a.quoi !== 'tourne' && a.quoi !== 'bascule') return e.defi.astuce;
    if (e.defi.but && e.defi.but.niveaux && s.t === 'objet') return 'La clé laisse tout passer, la gomme arrête tout. Quel objet laisse passer un peu de courant ?';
    if (a.quoi === 'tourne' && e.etaitCourt) return 'Il y a un raccourci : par ce fil, le courant évite l’ampoule. Touche-le pour le tourner !';
    if (a.quoi === 'tourne') return 'Ici, le chemin est coupé : ce fil est mal tourné. Touche-le pour le tourner !';
    if (a.quoi === 'bascule') return s.ferme ? 'L’interrupteur est ouvert : le courant ne passe pas. Appuie dessus !' : 'Cet interrupteur est fermé : il laisse passer le courant vers l’ampoule qui doit être éteinte. Appuie dessus pour l’ouvrir !';
    if (a.quoi === 'pose') return s.t === 'objet' ? 'Il y a un trou dans le chemin. Le courant traverse les métaux : lequel de ces objets est en métal ?' : 'Il y a un trou dans le chemin. Pose ici le fil qui a cette forme !';
    if (c && c.t === 'objet' && !S.OBJETS[c.quoi].conduit) return S.OBJETS[c.quoi].dit + ' Essaie un objet en métal !';
    return 'Cette pièce ne ferme pas le chemin ici. Regarde la forme qu’il faut !';
  }
  function montreAide(demandee) {
    if (e && e.tri) { if (demandee && !e.fini) TRI.pouce(); return; }
    if (!e || e.fini || e.libre || geste) return;
    var l = ecarts(); if (!l.length) return;
    cacheAide();
    var a = l[0], x = a.i % e.w * 100, y = (a.i - a.i % e.w) / e.w * 100, s = e.solution[a.i];
    if (demandee) { e.fautes += 2; message(texteAide(a), 'aide'); dit4(texteAide(a)); }
    var cherche = s && s.t === 'objet';                   // l’objet conducteur, c’est la question du défi : on ne le montre pas
    var g = '<circle class="anneau" cx="' + (x + 50) + '" cy="' + (y + 50) + '" r="47"/>';
    if (s && a.quoi !== 'bascule' && a.quoi !== 'visse' && !cherche) g += '<g class="spectre ' + (a.quoi === 'tourne' ? 'trait' : 'plein') + '" transform="translate(' + x + ' ' + y + ')">' + svgPiece(s) + '</g>';
    if (a.quoi === 'tourne' || a.quoi === 'bascule' || a.quoi === 'visse') g += '<g class="doigt" transform="translate(' + (x + 46) + ' ' + (y + 58) + ')"><g class="tape"><rect class="vide" x="-20" y="-10" width="60" height="70"/>' +
      '<path d="M0 0c0-9 12-9 12 0v17l12 3c5 1 7 5 6 10l-3 14c-1 5-5 8-10 8H6c-4 0-7-2-9-5L-13 30c-3-5 3-9 7-5l6 6z"/></g></g>';
    $('#aides').innerHTML = g;
    if (s && (a.quoi === 'pose' || a.quoi === 'remplace')) e.tiroir.forEach(function (t, n) {
      var memeSorte = t.p.t === s.t && (s.t !== 'fil' || (t.p.f === s.f && (!e.fixe || S.memesPorts(t.p, s)))) &&
        (!cherche || a.quoi === 'pose' || S.OBJETS[t.p.quoi].conduit);      // d’abord tous les objets ; après une erreur, ceux qui conviennent
      if (t.ou < 0 && memeSorte) { var b = $('.piece[data-n="' + n + '"]'); if (b) b.classList.add('clin'); }
    });
    son('aide');
    tAideFin = setTimeout(cacheAide, 5200);
  }
  function programmeAide(vite) {
    clearTimeout(tAide);
    if (!e || e.libre || e.fini || e.tri) return;
    tAide = setTimeout(function () { montreAide(vite === RAPPEL); programmeAide(); }, vite || (marche < 2 ? 13000 : 24000));
  }

  /* ------------------------------------------------------------------ actions du joueur */
  function voisin(i, c) { var x = i % e.w + DIR[c][0], y = (i - i % e.w) / e.w + DIR[c][1]; return x < 0 || y < 0 || x >= e.w || y >= e.h ? -1 : y * e.w + x; }
  function oriente(i, p) {
    if (e.fixe) return;                                   // à 4 ans, la pièce garde la forme montrée dans le tiroir
    if (p.t === 'fil' && !e.libre) { p.r = 0; return; }   // à 7 ans, c'est à l'enfant de tourner les fils
    var cand = p.t === 'fil' || p.t === 'vv' ? [0, 1, 2, 3] : [p.r, (p.r + 1) % 4], mieux = p.r, score = -99;
    cand.forEach(function (r) {
      var q = D.copie(p), sc = 0; q.r = r;
      S.ports(q).forEach(function (c) { var j = voisin(i, c); if (j < 0) sc -= 1; else if (e.cases[j] && S.ports(e.cases[j]).indexOf((c + 2) % 4) >= 0) sc += 2; });
      if (sc > score) { score = sc; mieux = r; }
    });
    p.r = mieux;
  }
  function apres(quoi) {
    e.coups++; cacheAide();
    var res = calcule();
    if (e.fini) return;
    if (quoi && quoi.objet !== undefined && e.cases[quoi.objet]) {
      var p = e.cases[quoi.objet], o = S.OBJETS[p.quoi], passe = Math.max.apply(null, res.cases[quoi.objet].i.map(Math.abs)) > 0.04 * S.I_NOM;
      if (!o.conduit) { e.fautes++; secoue(quoi.objet, 'refus'); son('non'); message(o.dit, 'dit'); dit4(o.dit); if (!e.libre) programmeAide(3500); e.etaitCourt = res.court; return; }
      if (passe) { message(o.dit, 'oui'); dit4(o.dit); }
    }
    if (res.court && !e.etaitCourt) { e.fautes++; son('bzz'); message(TEXTE_COURT, 'dit'); dit4(TEXTE_COURT); }
    e.etaitCourt = res.court;
    if (!e.libre && e.defi.but && e.defi.but.sens && S.ampoules(e.cases).some(function (i, k) { var s = S.sensDe(e.cases[i], res.cases[i]); return s && s !== e.defi.but.sens[k]; })) { message(REBOURS, 'dit'); dit4(REBOURS); }
    if (!e.libre && e.coups % 8 === 0) programmeAide(RAPPEL); else programmeAide();
  }
  function secoue(i, cl) { var el = els[i]; if (!el) return; el.classList.remove(cl); el.getBoundingClientRect(); el.classList.add(cl); }
  function choisit(n) {
    e.choix = n;
    $$('.piece', tiroir).forEach(function (b) { b.classList.toggle('choisie', +b.getAttribute('data-n') === n); });
    plateau.classList.toggle('attend', n != null);
  }
  function enleve(i) {
    var n = e.ids[i];
    if (n != null && e.tiroir[n] && !e.tiroir[n].infini) e.tiroir[n].ou = -1;
    e.cases[i] = null; e.pose[i] = false; e.ids[i] = null;
  }
  function poseDepuis(n, i) {
    var t = e.tiroir[n], p = D.copie(t.p);
    if (e.cases[i]) enleve(i);
    if (p.t === 'amp' && e.libre) p.c = e.nbAmp++;
    oriente(i, p);
    e.cases[i] = p; e.pose[i] = true; e.angle[i] = p.r; e.ids[i] = t.infini ? null : n;
    if (!t.infini) t.ou = i;
    redessine(i); son('pose');
    apres(p.t === 'objet' ? { objet: i } : null);
  }
  function deplace(a, b) {
    var p = e.cases[a], n = e.ids[a], q = e.cases[b], m = e.ids[b];
    e.cases[b] = p; e.ids[b] = n; e.pose[b] = true;
    if (q) { e.cases[a] = q; e.ids[a] = m; } else { e.cases[a] = null; e.ids[a] = null; e.pose[a] = false; }
    [a, b].forEach(function (i) {
      var c = e.cases[i]; if (!c) return;
      if (c.t !== 'fil' || e.libre) oriente(i, c);
      e.angle[i] = c.r;
      if (e.ids[i] != null && e.tiroir[e.ids[i]]) e.tiroir[e.ids[i]].ou = i;
    });
    redessine(b); son('pose');
    apres(p.t === 'objet' ? { objet: b } : null);
  }
  function redessine(i) {
    dessinePlateau(); dessineTiroir();
    if (i != null && els[i]) els[i].classList.add('arrive');
  }
  // Taper partout très vite n'est pas chercher : après cinq touches de suite sur la même pièce (plus d'un tour complet), ou six
  // touches en deux secondes dont deux sur des cases qui ne bougent pas, le plan se repose un instant et montre où regarder.
  function affole(i, inerte) {
    var t = Date.now(), l = e.touches = (e.touches || []).filter(function (x) { return t - x.t < 2000; });
    l.push({ t: t, i: i, inerte: inerte });
    return l.filter(function (x) { return x.i === i; }).length >= 5 || (l.length >= 6 && l.filter(function (x) { return x.inerte; }).length >= 2);
  }
  function touche(i) {
    var p = e.cases[i];
    if (e.fini) return;
    if (!e.libre) {
      if (Date.now() < (e.repos || 0)) { secoue(i, 'fixe'); return; }
      var active = p ? p.t === 'inter' || p.t === 'vv' || p.t === 'amp' && p.retire || e.tourne[i] || (e.pose[i] && !e.fixe) : e.fentes[i];
      if (affole(i, !active)) {
        e.repos = Date.now() + 1500; e.touches = [];
        plateau.classList.add('repos'); plusTard(function () { plateau.classList.remove('repos'); }, 1500);
        secoue(i, 'fixe'); son('non'); choisit(null);
        montreAide();
        message(DOUCEMENT, 'aide'); dit4(DOUCEMENT);
        return;
      }
    }
    if (e.choix != null && e.fentes[i] && (!p || e.pose[i])) { var n = e.choix; choisit(null); poseDepuis(n, i); return; }
    if (!p) {
      if (e.fentes[i]) $$('.piece:not(.partie)', tiroir).forEach(function (b) { b.classList.add('clin'); setTimeout(function () { b.classList.remove('clin'); }, 1400); });
      return;
    }
    if (p.t === 'inter' || p.t === 'vv') { p.ferme = !p.ferme; els[i].classList.toggle('ferme', p.ferme); son('clac'); apres(); return; }
    if (p.t === 'amp' && (e.libre || p.retire)) { p.retire = !p.retire; els[i].classList.toggle('retire', p.retire); son(p.retire ? 'pop' : 'pose'); apres(); return; }
    if (e.tourne[i] || (e.pose[i] && !e.fixe)) {
      p.r = (p.r + 1) % 4; e.angle[i]++;
      if (p.t === 'pile') dessinePlateau(); else $('.rot', els[i]).style.transform = 'rotate(' + e.angle[i] * 90 + 'deg)';
      son('tic'); apres(); return;
    }
    secoue(i, 'fixe'); son('fixe');
  }

  // gestes : un appui court touche la pièce, un appui glissé la déplace (au doigt comme à la souris)
  function caseSous(cx, cy) {
    var m = plateau.getScreenCTM(); if (!m) return -1;
    var pt = plateau.createSVGPoint(); pt.x = cx; pt.y = cy; pt = pt.matrixTransform(m.inverse());
    var x = Math.floor(pt.x / 100), y = Math.floor(pt.y / 100);
    return x < 0 || y < 0 || x >= e.w || y >= e.h ? -1 : y * e.w + x;
  }
  function libreEn(i) { return i >= 0 && e.fentes[i] && (!e.cases[i] || e.pose[i]); }
  // on abandonne le geste en cours (changement d'écran ou de défi pendant qu'un doigt tient une pièce)
  function lache() {
    if (fantome) { fantome.remove(); fantome = null; }
    if (geste && geste.el) geste.el.classList.remove('ailleurs');
    geste = null; plateau.classList.remove('attend');
  }
  plateau.addEventListener('pointerdown', function (ev) {
    if (!e || geste || (ev.button && ev.button !== 0)) return;
    var c = ev.target.closest && ev.target.closest('.case'); if (!c) return;
    var i = +c.getAttribute('data-i');
    ev.preventDefault();
    geste = { src: 'case', i: i, x: ev.clientX, y: ev.clientY, id: ev.pointerId, peut: !!(e.cases[i] && e.pose[i]) && !e.fini };
  });
  tiroir.addEventListener('pointerdown', function (ev) {
    if (!e || geste || e.fini) return;
    var b = ev.target.closest && ev.target.closest('.piece'); if (!b || b.classList.contains('partie')) return;
    ev.preventDefault();
    geste = { src: 'tiroir', n: +b.getAttribute('data-n'), x: ev.clientX, y: ev.clientY, id: ev.pointerId, peut: true };
  });
  tiroir.addEventListener('click', function (ev) {          // au clavier : Entrée choisit la pièce
    if (!e || e.fini || ev.detail !== 0) return;
    var b = ev.target.closest('.piece'); if (!b || b.classList.contains('partie')) return;
    var n = +b.getAttribute('data-n'); choisit(e.choix === n ? null : n);
  });
  window.addEventListener('pointermove', function (ev) {
    if (!geste || ev.pointerId !== geste.id) return;
    if (!e) { lache(); return; }
    if (!geste.traine) {
      if (!geste.peut || Math.abs(ev.clientX - geste.x) + Math.abs(ev.clientY - geste.y) < 12) return;
      var p = geste.src === 'case' ? e.cases[geste.i] : e.tiroir[geste.n].p, r = plateau.getBoundingClientRect(), vb = plateau.viewBox.baseVal;
      var cote = Math.min(r.width / vb.width, r.height / vb.height) * 100;
      geste.traine = true; geste.cote = cote; cacheAide(); choisit(null);
      fantome = document.createElement('div'); fantome.id = 'fantome'; fantome.style.width = fantome.style.height = cote + 'px';
      fantome.innerHTML = '<svg viewBox="0 0 100 100">' + svgPiece(p) + '</svg>';
      fantome.style.transform = 'translate(' + (ev.clientX - cote / 2) + 'px,' + (ev.clientY - cote / 2) + 'px)';
      document.body.appendChild(fantome);
      geste.el = geste.src === 'case' ? els[geste.i] : $('.piece[data-n="' + geste.n + '"]');
      geste.el.classList.add('ailleurs'); plateau.classList.add('attend');
    }
    // la pièce suit le doigt une fois par image, pas à chaque événement (une tablette en envoie plusieurs par image)
    geste.px = ev.clientX; geste.py = ev.clientY;
    if (!geste.suit) { geste.suit = true; requestAnimationFrame(suitDoigt.bind(null, geste)); }
  }, { passive: true });
  function suitDoigt(g) {
    g.suit = false;
    if (geste !== g || !fantome || !e) return;
    fantome.style.transform = 'translate(' + (g.px - g.cote / 2) + 'px,' + (g.py - g.cote / 2) + 'px)';
    var i = caseSous(g.px, g.py);
    if (i !== g.vise) {
      if (g.vise >= 0 && els[g.vise]) els[g.vise].classList.remove('vise');
      g.vise = libreEn(i) ? i : -1;
      if (g.vise >= 0) els[g.vise].classList.add('vise');
    }
  }
  function finGeste(ev, annule) {
    if (!geste || ev.pointerId !== geste.id) return;
    var g = geste; geste = null;
    if (!e) { lache(); return; }
    if (!g.traine) {
      if (annule) return;
      if (g.src === 'case') touche(g.i); else choisit(e.choix === g.n ? null : g.n);
      return;
    }
    if (fantome) { fantome.remove(); fantome = null; }
    plateau.classList.remove('attend'); g.el.classList.remove('ailleurs');
    if (g.vise >= 0 && els[g.vise]) els[g.vise].classList.remove('vise');
    if (annule) return;
    var i = caseSous(ev.clientX, ev.clientY);
    if (g.src === 'tiroir') { if (libreEn(i)) poseDepuis(g.n, i); }
    else if (i !== g.i) {
      if (libreEn(i)) deplace(g.i, i);
      else if (i < 0) { enleve(g.i); redessine(null); son('pop'); apres(); }
    }
  }
  // Après un glissé rapide au doigt, Chromium croit à un élan de défilement et avale l'appui suivant pendant une à deux
  // secondes : le bouton « Défi suivant » ne répondait pas juste après avoir posé la dernière pièce. On dit donc au
  // navigateur que les gestes commencés sur le plan ou sur une pièce du tiroir sont à nous (le jeu, lui, écoute les pointeurs).
  plateau.addEventListener('touchstart', function (ev) { if (ev.cancelable) ev.preventDefault(); }, { passive: false });
  tiroir.addEventListener('touchstart', function (ev) { if (ev.cancelable && ev.target.closest && ev.target.closest('.piece')) ev.preventDefault(); }, { passive: false });
  window.addEventListener('pointerup', function (ev) { finGeste(ev, false); }, { passive: true });
  window.addEventListener('pointercancel', function (ev) { finGeste(ev, true); }, { passive: true });

  /* ------------------------------------------------------------------ réussite, question, fête */
  var ETOILE = '<svg viewBox="0 0 24 24"><path d="M12 2l2.9 6.6 7.1.7-5.4 4.8 1.6 7L12 17.4 5.8 21.1l1.6-7L2 9.3l7.1-.7z" fill="#ffd24d" stroke="#e0a11b" stroke-width="1.2" stroke-linejoin="round"/></svg>';
  var FLECHE = '<svg viewBox="0 0 24 24"><path d="M5 12h14M13 6l6 6-6 6"/></svg>';
  var TRI = window.Tri({ el: $('#tri'), S: S, ICONES: ICONES, svgPiece: svgPiece, piece: D.piece, son: son, audio: audio, message: message, dit: dit4, typoDans: typoDans, fini: function (ms) { e.fini = true; clearTimeout(tMsg); if (joueur() && !eu(num)) JR.resultat(e.fautes < 2); plusTard(fete, ms); } });
  function bandeau(html) { $('#bas').hidden = false; bd.innerHTML = html; typoDans(bd); bd.hidden = false; }
  function centre(el) { var r = el.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }
  function reussi() {
    e.fini = true; clearTimeout(tAide); cacheAide(); choisit(null); clearTimeout(tMsg);
    if ($('#consigne').className !== 'oui') message(e.defi.dire);      // une aide ou un reproche n'a plus rien à faire là
    if (joueur() && !eu(num)) JR.resultat(e.fautes < 2);      // un défi déjà réussi ne compte pas deux fois
    if (e.defi.but && e.defi.but.logique) { plusTard(essaie, 500); return; }
    if (e.defi.question && !e.repondu) plusTard(poseQuestion, 900); else plusTard(fete, 350);
  }
  // la règle est bonne : le jeu essaie lui-même toutes les positions des boutons, un bouton à la fois, pour la montrer
  function essaie() {
    var bs = S.boutons(e.cases), n = 1 << bs.length, k = 0, mieux = 0, plus = -1;
    message('Regarde : essayons toutes les positions des boutons.', 'oui');
    (function pas() {
      if (k > n) { message(e.defi.dire); fete(); return; }
      var code = k < n ? k ^ (k >> 1) : mieux; k++;  // code de Gray, puis on finit sur la position la plus lumineuse
      bs.forEach(function (i, j) { var v = !!(code >> j & 1), p = e.cases[i]; if (p.ferme !== v) { p.ferme = v; els[i].classList.toggle('ferme', v); son('clac'); } });
      calcule(); if (e.allumees > plus) { plus = e.allumees; mieux = code; }
      plusTard(pas, k > n ? 300 : n > 4 ? 650 : 900);
    })();
  }
  function poseQuestion() {
    var q = e.defi.question;
    son('aide');
    if (q.choix) {
      bandeau('<p><b>À ton avis ?</b> ' + q.texte + '</p>' + q.choix.map(function (c, k) { return '<button type="button" class="rep mot" data-rep="' + k + '">' + c[0] + '</button>'; }).join(''));
      dit4(q.texte); return;
    }
    bandeau('<p><b>À ton avis ?</b> ' + q.texte + '</p><button type="button" class="rep allumee" data-rep="1"><i></i>Elle reste allumée</button><button type="button" class="rep" data-rep="0"><i></i>Elle s’éteint</button>');
  }
  function change() {                        // l'ampoule se dévisse ou la pile se retourne ; un second appel remet tout en place
    var q = e.defi.question, i = D.change(e.cases, q.change || { devisse: q.devisse }), p = e.cases[i];
    if (p.t === 'pile') { e.angle[i] = p.r; dessinePlateau(); } else els[i].classList.toggle('retire', p.retire);
  }
  function repond(reste) {
    var q = e.defi.question, juste = q.choix ? +reste === q.bonne : (reste === '1') === q.reste, i;
    e.repondu = true;
    if (joueur() && !eu(num)) JR.resultat(juste);
    change(son('pop'));
    bandeau('<p>Regardons…</p>');
    plusTard(function () {
      calcule();
      son(juste ? 'allume' : 'aide');
      bandeau('<p><b>' + (juste ? 'Bien vu ! ' : 'Regarde bien : ') + '</b>' + q.explique + '</p><button type="button" class="gros" id="revisse">' + (q.change && q.change.retourne !== undefined ? 'Remettre la pile' : 'Revisser l’ampoule') + '</button>');
    }, 700);
  }
  var VERT = ' Touche le bouton vert pour continuer.';
  function fete() {
    var dernier = num === ETAPES[marche].l.length - 1, k = 0;
    son('bravo');
    S.ampoules(e.cases).forEach(function (i) {
      var c = centre(els[i]), col = COUL[(e.cases[i].c || 0) % 6];
      plusTard(function () { eclats(c[0], c[1], 22, col, 'luciole'); eclats(c[0], c[1], 8, '#fff4dc', 'luciole'); }, 120 * k++);
    });
    noteDefi(num);
    majGuirlande(num); majDecor(avance(), true); majMarches();
    var lamp = $('.lampion[data-n="' + num + '"]');
    if (lamp && lamp.offsetParent) { var c = centre(lamp); eclats(c[0], c[1] + 6, 14, COUL[num % 6], 'feu'); }
    bandeau('<span class="etoiles">' + ETOILE + ETOILE + ETOILE + '</span><p>' + e.defi.bravo + '</p><button type="button" class="gros" id="suite">' + (dernier ? 'Voir le jardin' : 'Défi suivant') + FLECHE + '</button>');
    dit4(e.defi.bravo + (num < 2 ? VERT : ''));
  }
  bd.addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !e) return;
    if (b.hasAttribute('data-rep')) repond(b.getAttribute('data-rep'));
    else if (b.id === 'revisse') {
      change(); son('pose'); bd.hidden = true; calcule(); plusTard(fete, 500);
    } else if (b.id === 'suite') { if (num === ETAPES[marche].l.length - 1) final(); else charge(num + 1); }
  });

  /* ------------------------------------------------------------------ déroulé */
  function ecran(nom) {
    document.body.setAttribute('data-ecran', nom);
    $('#jeu').hidden = nom !== 'jeu'; $('#final').hidden = nom !== 'final';
    $('#maison').hidden = nom === 'accueil';
    mesureDecor();
  }
  function construitGuirlande() {
    var s = '<svg viewBox="0 0 100 50" preserveAspectRatio="none" aria-hidden="true"><path d="M0 4Q25 20 50 12T100 4"/></svg>';
    for (var k = 0; k < ETAPES[marche].l.length; k++) s += '<button type="button" class="lampion" data-n="' + k + '" style="--c:' + COUL[k % 6] + '" aria-label="Défi ' + (k + 1) + '"></button>';
    guirlande.innerHTML = s;
  }
  function majGuirlande(pop) {
    $$('.lampion', guirlande).forEach(function (b, k) {
      b.classList.toggle('on', eu(k)); b.classList.toggle('ici', k === num);
      if (k === pop) { b.classList.add('pop'); setTimeout(function () { b.classList.remove('pop'); }, 800); }
    });
  }
  guirlande.addEventListener('click', function (ev) {
    var b = ev.target.closest('.lampion'); if (!b || b.disabled || mode !== 'defis') return;
    charge(+b.getAttribute('data-n'));
  });
  function partie(d, defi) {
    var n = d.w * d.h, k;
    e = { defi: defi, w: d.w, h: d.h, solution: d.solution, cases: d.depart.map(function (p) { return p ? D.copie(p) : null; }), fentes: d.fentes, tourne: d.tourne,
      pose: [], ids: [], angle: [], tiroir: d.tiroir.map(function (p) { return { p: p, ou: -1 }; }), coups: 0, fautes: 0, fini: false, choix: null, fixe: age === '4' && mode === 'defis', nbAmp: 0 };
    for (k = 0; k < n; k++) { e.pose.push(false); e.ids.push(null); e.angle.push(e.cases[k] ? e.cases[k].r : 0); }
  }
  var variante = null;                       // le défi tel qu'il vient d'être tiré : « recommencer » redonne exactement le même
  $('#marches').addEventListener('click', function (ev) { var b = ev.target.closest('.marche'); if (!b) return; marche = +b.getAttribute('data-m'); construitGuirlande(); entre(); });
  function charge(n, meme) {
    toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); eteintEclats(); lache(); TRI.lache();
    mode = 'defis'; num = n; document.body.setAttribute('data-mode', 'defis');
    var x = ETAPES[marche].l[n], defi = D[x[0]][x[1]]; age = x[0];
    document.body.setAttribute('data-geste', defi.tri ? 'tri' : 'plan'); $('#tri').hidden = !defi.tri; $('#zone').hidden = !!defi.tri;
    if (defi.tri) variante = { defi: defi, d: { w: 0, h: 0, solution: [], depart: [], fentes: [], tourne: [], tiroir: [] }, meme: meme };
    else if (!meme || !variante || variante.defi !== defi) variante = { defi: defi, d: D.varie(defi, Math.random) };
    partie(variante.d, defi);
    $('#num').textContent = marche < 2 ? String(n + 1) : 'Défi ' + (n + 1) + '/' + ETAPES[marche].l.length;
    $('#titre').textContent = defi.titre; message(defi.dire);
    bd.hidden = true;
    ecran('jeu'); majGuirlande(-1); majDecor(avance()); majMarches();
    if (defi.tri) { e.tri = true; flots = []; trous = []; $('#bas').hidden = true; TRI.ouvre(e, defi, meme); dit4(defi.dire); return; }
    $('#bas').hidden = false;
    dessinePlateau(); dessineTiroir(); dessineObjectif();
    var res = calcule(); e.etaitCourt = res.court;
    dit4(defi.dire);
    programmeAide(defi.montre ? 1600 : 0);
  }
  var MODELE_LIBRE = ['I1', 'L0', 'T0', 'P0', 'A0', 'S0', 'O0:cle', 'O0:gomme'];
  function atelier() {
    toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); lache();
    $('#tri').hidden = true; $('#zone').hidden = false; $('#bas').hidden = false; document.body.setAttribute('data-geste', 'plan');
    mode = 'libre'; document.body.setAttribute('data-mode', 'libre');
    var debout = innerHeight > innerWidth, w = debout ? 5 : 7, h = debout ? 6 : 4, d = { w: w, h: h, solution: [], depart: [], fentes: [], tourne: [], tiroir: [] }, k;
    for (k = 0; k < w * h; k++) { d.solution.push(null); d.depart.push(null); d.fentes.push(true); d.tourne.push(false); }
    partie(d, null);
    e.libre = true;
    e.tiroir = MODELE_LIBRE.map(function (s) { return { p: D.piece(s), ou: -1, infini: true }; });
    [[1, 1, 'L1'], [2, 1, 'A0'], [3, 1, 'I1'], [4, 1, 'L2'], [1, 2, 'L0'], [2, 2, 'P0'], [3, 2, 'S0'], [4, 2, 'L3']].forEach(function (c) {
      var i = c[1] * w + c[0], p = D.piece(c[2]);
      if (p.t === 'amp') p.c = e.nbAmp++;
      e.cases[i] = p; e.pose[i] = true; e.angle[i] = p.r;
    });
    $('#num').textContent = '∞'; $('#titre').textContent = 'Atelier libre'; message(TEXTE_LIBRE);
    bd.hidden = true;
    ecran('jeu'); dessinePlateau(); dessineTiroir(); dessineObjectif();
    calcule();
    dit4(TEXTE_LIBRE);
  }
  var tFeux = [];
  var FINS = ['Tu as fermé tous les chemins : la lumière est partout !', 'Boutons, sonnette et guirlandes : le courant t’obéit !', 'Une boucle fermée, et des conducteurs tout le long : tu connais le secret du courant.',
    'Série, dérivation, moteur : tu sais choisir le bon chemin pour le courant.', 'Schémas, piles et courts-circuits : tu lis et tu répares comme un électricien, comme une électricienne.', 'ET, OU, va-et-vient et nœuds : tu câbles comme un électricien, comme une électricienne.']
    .map(function (t) { return t + ' En vrai, on essaie seulement avec une pile et un adulte.'; });
  function motFin() {
    return 'Bravo ! ' + $('#mot-fin').textContent + ($('#paquet').hidden ? '' : ' Tu as gagné un paquet de cartes : touche le cadeau !') + ' Pour rejouer, touche le bouton vert.';
  }
  function final() {
    toutArreter();
    ecran('final'); majDecor(10, true); son('fin');
    $('#mot-fin').textContent = typo(FINS[marche]);
    var adresse = '', j = new Date(), jour = j.getFullYear() + '-' + ('0' + (j.getMonth() + 1)).slice(-2) + '-' + ('0' + j.getDate()).slice(-2);
    // un paquet de Cartes des sciences par étape et par jour : la raison empêche d'en regagner en boucle
    try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(marche < 2 ? '4' : '7', 'circuits-etape-' + marche + '-' + jour) || ''; } catch (x) { adresse = ''; }
    var lien = $('#paquet'); lien.hidden = !adresse; if (adresse) lien.href = adresse;
    tFeux.forEach(clearTimeout); tFeux = [];
    for (var k = 0; k < 14; k++) tFeux.push(setTimeout(function () {
      if (document.body.getAttribute('data-ecran') !== 'final') return;
      eclats(innerWidth * (0.1 + Math.random() * 0.8), innerHeight * (0.08 + Math.random() * 0.4), 46, COUL[Math.floor(Math.random() * 6)], 'feu');
    }, 300 + k * 520));
    dit4(motFin());
  }
  var PRISE = 'Pour essayer en vrai, on prend seulement une pile, jamais d’eau, et on reste avec un adulte. Les prises de la maison sont très dangereuses : on n’y touche jamais et on n’y met rien ! Tu as compris ? Touche le bouton vert.';
  function commence(f) {
    if (memo.prise) { f(); return; }
    $('#prise').hidden = false;
    dire(PRISE);
    $('#compris').onclick = function () { memo.prise = true; garde(); $('#prise').hidden = true; f(); };
    $('#compris').focus();
  }
  function accueil() {
    toutArreter(); clearTimeout(tAide); clearTimeout(tMsg); tFeux.forEach(clearTimeout); lache(); eteintEclats();
    e = null; ecran('accueil'); majDecor(10);
  }

  /* ------------------------------------------------------------------ mise en place */
  function dessinsAccueil() {
    var pile = D.piece('P0'), amp = D.piece('A0'), sw = D.piece('S0'), cle = D.piece('O0:cle'), amp2 = D.piece('A0');
    sw.ferme = true; amp2.c = 2;
    function vif(s) { return s.replace(/class="(fil|lueur|flux)"/g, 'class="$1 vif"'); }
    $('[data-dessin="petit"]').innerHTML = '<g transform="translate(0 0)">' + vif(svgPiece(pile, ' vit', true)) + '</g><g transform="translate(100 0)">' + vif(svgPiece(amp, ' allume', true)) + '</g>';
    $('[data-dessin="grand"]').innerHTML = '<g transform="translate(-50 0)">' + vif(svgPiece(sw, '', true)) + '</g><g transform="translate(50 0)">' + vif(svgPiece(cle, '', true)) + '</g><g transform="translate(150 0)">' + vif(svgPiece(amp2, ' allume', true)) + '</g>';
    // la guirlande du titre : le fil, puis une lampe sur deux dans chacun des deux dessins qui clignotent à tour de rôle
    var s = ['<path d="M0 6Q150 52 300 26T600 6"/>', '', ''], pts = [[0, 6], [150, 52], [300, 26]], k, q;
    for (k = 0; k < 5; k++) { q = courbe(pts[0], pts[1], pts[2], (k + 0.5) / 5); s[1 + k % 2] += '<circle cx="' + q[0].toFixed(1) + '" cy="' + (q[1] + 9).toFixed(1) + '" r="8" fill="' + COUL[k % 6] + '"/>'; }
    for (k = 0; k < 5; k++) { q = courbe([300, 26], [450, 0], [600, 6], (k + 0.5) / 5); s[1 + (k + 1) % 2] += '<circle cx="' + q[0].toFixed(1) + '" cy="' + (q[1] + 9).toFixed(1) + '" r="8" fill="' + COUL[(k + 5) % 6] + '"/>'; }
    $$('.fil-titre').forEach(function (g, n) { g.innerHTML = s[n]; });
    $('#dessin-prise').innerHTML = '<rect x="34" y="20" width="110" height="110" rx="20" fill="#fff" stroke="#131b42" stroke-width="4"/><circle cx="89" cy="75" r="38" fill="#e9dfc6" stroke="#131b42" stroke-width="3"/>' +
      '<circle cx="74" cy="78" r="6" fill="#131b42"/><circle cx="104" cy="78" r="6" fill="#131b42"/><circle cx="89" cy="56" r="4.5" fill="#9a927e"/>' +
      '<circle cx="89" cy="75" r="62" fill="none" stroke="#e5352b" stroke-width="11"/><path d="M45 31L133 119" stroke="#e5352b" stroke-width="11" stroke-linecap="round"/>' +
      '<g transform="translate(168 12) scale(1.25)">' + svgPiece(pile, ' vit') + '</g><circle cx="262" cy="112" r="17" fill="#5fe0b7" stroke="#131b42" stroke-width="3"/><path d="M254 112l6 6 10-12" fill="none" stroke="#131b42" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>';
  }
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }

  dessineDecor(); construitGuirlande(); dessinsAccueil(); majSon(); majDecor(10); typoDans(document.body);
  taille(); window.addEventListener('resize', function () { taille(); ajusteTiroir(); }, { passive: true });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre

  $$('.age').forEach(function (b) {
    b.addEventListener('click', function () {
      marche = choisirMarche(b.getAttribute('data-age')); construitGuirlande(); entre();
    });
  });
  $('#libre').addEventListener('click', function () { audio(); commence(atelier); });
  $('#vers-libre').addEventListener('click', atelier);
  $('#rejouer').addEventListener('click', function () { charge(0); });
  $('#changer').addEventListener('click', accueil);
  $('#maison').addEventListener('click', accueil);
  $('#son').addEventListener('click', function () {
    memo.muet = !memo.muet; garde(); majSon();
    if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); son('tic'); }
  });
  $('#redire').addEventListener('click', function () { 
    if (!e) return;
    audio();
    // une question, une explication ou un bravo est affiché : c’est lui qu’on relit
    if (!bd.hidden) { dire($('p', bd).textContent + ($('.rep', bd) ? ' ' + $$('.rep', bd).map(function (b) { return b.textContent; }).join(', ou ') + ' ?' : $('.gros', bd) ? VERT : '')); return; }
    var t = e.libre ? TEXTE_LIBRE : e.defi.dire;
    dire(t); message(t);
  });
  $('#redire-prise').addEventListener('click', function () { audio(); dire(PRISE); });
  $('#redire-fin').addEventListener('click', function () { audio(); dire(motFin()); });
  $('#coup-de-pouce').addEventListener('click', function () { audio(); montreAide(true); });
  $('#refaire').addEventListener('click', function () { if (!e) return; if (e.libre) atelier(); else charge(num, true); });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && e) choisit(null); });
})();
