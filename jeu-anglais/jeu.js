// Hello ! Le voyage en ballon : le jeu. Les mots et les dessins sont dans mots.js, les grandes escales dans grands.js ; ici la carte, les voix, les activités.
// Quatre voyages : « 4 » et « 7 », les deux entrées de l'accueil ; avec un joueur, son niveau ouvre aussi « 3 » (trois mots, deux images) et « 9 » (la grande ville, 9 à 12 ans).
(function () {
  'use strict';
  var A = window.Anglais, M = A.MOTS, TH = A.THEMES, VILLE = A.LIEUX, LIEUX = VILLE, G9 = window.AnglaisGrands, K = A.encre;
  function $(id) { return document.getElementById(id); }
  var CLE = 'voyage-en-ballon-anglais', CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var zone = $('zone');

  // ---------- ce qu'on garde (dans ce navigateur seulement) ----------
  // Une sauvegarde abîmée (autre version, valeurs absurdes, fichier coupé) ne doit rien casser : on ne reprend que ce qui a un sens.
  function entier(x, min, max) { x = Math.round(Number(x)); return x >= min ? Math.min(max, x) : min; }
  function relis(lu) {
    var e = { son: true, fait: { '4': {}, '7': {} }, mots: { '4': {}, '7': {} } }, connus = { '9': G9.IDS };
    if (!lu || typeof lu !== 'object') return e;
    e.son = lu.son !== false;
    if (lu.niveau > 0) e.niveau = entier(lu.niveau, 0, 7);            // combien de grandes escales sont déjà ouvertes d'avance
    ['3', '4', '7', '9'].forEach(function (a) {
      var f = lu.fait && lu.fait[a], m = lu.mots && lu.mots[a];
      if (!e.fait[a]) { if (!f && !m) return; e.fait[a] = {}; e.mots[a] = {}; }      // les voyages de 3 et de 9 ans ne s'écrivent que s'ils ont servi
      if (f && typeof f === 'object') (a === '9' ? G9.ESCALES : VILLE).forEach(function (l) { var n = entier(f[l.id], 0, 3); if (n > 0) e.fait[a][l.id] = n; });
      if (m && typeof m === 'object') Object.keys(connus[a] || M).forEach(function (id) { var x = Object.prototype.hasOwnProperty.call(m, id) ? m[id] : null; if (x && typeof x === 'object') e.mots[a][id] = { e: entier(x.e, 0, 6), v: entier(x.v, 0, 9999) }; });
    });
    return e;
  }
  var etat = relis(null);
  try { etat = relis(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }

  // ---------- le joueur : son niveau choisit le voyage et l'escale proposée ; sans joueur, rien ne change ----------
  var JR = window.Joueurs, age = null;
  var NIVEAUX = { '4': [3, 3.6, 4, 4.4, 4.8, 5.2, 5.5, 5.8], '7': [5.4, 6, 6.4, 6.8, 7.2, 7.6, 8, 8.4], '9': G9.AGES };      // le niveau où chaque escale convient
  function joueur() { try { return JR && JR.actif && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return age === '3' || age === '4'; }            // on ne lit pas : tout est dit
  function jeune() { var j = !petit() && joueur(); return !!j && +j.age < 6; }      // un bon niveau, mais pas encore lecteur : les consignes se disent aussi
  function parle() { return petit() || jeune(); }
  function tout(a) { return !!etat.fait[a] && (a === '9' ? G9.ESCALES : VILLE).every(function (l) { return etat.fait[a][l.id]; }); }
  function commence(a) { return !!etat.fait[a] && Object.keys(etat.fait[a]).length > 0; }
  function grands() { return !!joueur() && (cran() >= 8.8 || commence('9') || tout('7')); }
  function choisitPorte(a) { return a === '4' && joueur() && cran() < 4 && !tout('3') ? '3' : a === '7' && grands() ? '9' : a; }
  function entre(a) {
    age = (a === '9' || a === '3') && !joueur() ? (a === '9' ? '7' : '4') : a === '3' || a === '4' || a === '9' ? a : '7';
    LIEUX = age === '9' ? G9.ESCALES : VILLE; PAYS.pos = PORT.pos = null; dernier = -1;
    if (!etat.fait[age]) { etat.fait[age] = {}; etat.mots[age] = {}; }
    document.body.dataset.age = petit() ? '4' : '7'; document.body.classList.toggle('grands', age === '9');
  }
  // les escales ouvertes d'avance. Le moteur retient celles du voyage « 7 » sous la même clé que le « 9 » : les grandes escales ont donc leur propre compte (etat.niveau).
  function avance() {
    if (!joueur() || !NIVEAUX[age]) return 0; if (age !== '9') return JR.avance(NIVEAUX[age]);
    var d = cran(), n = 0; while (n < G9.AGES.length - 1 && G9.AGES[n] <= d - 1) n++;
    if (n > (etat.niveau || 0)) { etat.niveau = n; garde(); } return etat.niveau || 0;
  }
  function autrePage() {            // la série d'à côté, qu'un bouton discret propose sur la carte : [voyage, le nom du bouton]
    if (!joueur()) return null;
    return age === '9' ? ['7', 'Premières escales'] : age === '7' ? (grands() ? ['9', 'Grandes escales'] : null) : age === '3' ? ['4', 'Plus d’escales'] : cran() < 4 || commence('3') ? ['3', 'Petites escales'] : null;
  }
  function jour() { var d = new Date(); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2); }
  function alea(n) { return Math.floor(Math.random() * n); }
  function melange(t) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = alea(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function unParmi(t) { return t[alea(t.length)]; }

  // ---------- sons (WebAudio) ----------
  var ctx = null, sortie = null;
  function audio() {
    if (!etat.son) return;
    if (ctx) { if (ctx.state === 'suspended') try { ctx.resume(); } catch (e) { } return; }
    var C = window.AudioContext || window.webkitAudioContext; if (!C) return;
    try { ctx = new C(); sortie = ctx.createGain(); sortie.gain.value = 0.45; sortie.connect(ctx.destination); } catch (e) { ctx = null; }
  }
  function note(f, quand, duree, vol, type, vers) {
    if (!ctx || !etat.son) return;
    try {
      var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
      g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || 0.25, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + duree);
      o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { }
  }
  var SON = {
    clic: function () { note(700, 0, 0.1, 0.1, 'triangle'); },
    carte: function () { note(520, 0, 0.12, 0.14, 'triangle', 780); },
    pose: function (i) { note([523, 587, 659, 698, 784, 880, 988, 1047, 1175, 1319][i % 10], 0, 0.3, 0.2, 'triangle'); },
    bon: function () { note(659, 0, 0.25, 0.22, 'triangle'); note(988, 0.12, 0.4, 0.22, 'triangle'); },
    oups: function () { note(330, 0, 0.22, 0.13, 'sine', 262); },
    vent: function () { note(220, 0, 1.2, 0.07, 'sine', 440); note(330, 0.1, 1.1, 0.05, 'triangle', 660); },
    fete: function () { [523, 659, 784, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.13, 0.6, 0.2, 'triangle'); }); }
  };

  // ---------- voix : l'anglais avec une voix anglaise, les consignes en français ----------
  var synth = null, voixEn = null, voixFr = null, nbVoix = 0, voixSures = false;
  try { synth = (window.speechSynthesis && window.SpeechSynthesisUtterance) ? window.speechSynthesis : null; } catch (e) { }
  function codeLangue(l) { return String(l || '').replace(/_/g, '-'); }          // certains Android écrivent « en_GB »
  function choisirVoix() {
    var v = []; try { v = (synth && synth.getVoices()) || []; } catch (e) { }
    function trouve(regs) { var i, j; for (i = 0; i < regs.length; i++) for (j = 0; j < v.length; j++) if (regs[i].test(codeLangue(v[j].lang))) return v[j]; return null; }
    nbVoix = v.length; voixEn = trouve([/^en-GB/i, /^en-US/i, /^en/i]); voixFr = trouve([/^fr-FR/i, /^fr/i]);
    if (nbVoix) voixSures = true;
    majVoix();
  }
  function audible() { return etat.son && !!voixEn; }       // l'enfant entend-il vraiment l'anglais ? sinon on écrit le mot et sa prononciation
  function majVoix() {
    document.body.classList.toggle('sans-voix', !audible());
    var ecrit = 'chaque mot s’affiche avec sa prononciation, pour qu’un grand le lise. Le «\u00a0ç\u00a0» se dit la langue entre les dents.';
    $('voix').textContent = !etat.son ? 'Le son est coupé\u00a0: ' + ecrit
      : voixEn && voixFr ? 'Rien ne quitte cet appareil\u00a0: les progrès restent ici.'
      : voixEn ? 'Pas de voix française sur cet appareil\u00a0: Kiko dit les mots anglais, et un grand lit les consignes.'
      : !voixSures ? 'Rien ne quitte cet appareil\u00a0: les progrès restent ici.'          // les voix arrivent parfois un instant après la page
      : nbVoix ? 'Pas de voix anglaise sur cet appareil\u00a0: ' + ecrit : 'Pas de voix sur cet appareil\u00a0: ' + ecrit;
    $('voix').classList.toggle('alerte', !etat.son || (voixSures && !(voixEn && voixFr)));
  }
  function EN(t) { return { t: t, l: 'en' }; }
  function FR(t) { return { t: t, l: 'fr' }; }
  function dis(parts) {
    if (!synth || !etat.son || document.hidden || !parts || !parts.length) return;
    try {
      synth.cancel();
      parts.forEach(function (q) {
        if (!q || !q.t) return;
        var en = q.l === 'en', voix = en ? voixEn : voixFr;
        if (!voix && (en || nbVoix > 0)) return;            // pas de voix anglaise connue : le silence (le mot est écrit), jamais une voix française qui lit de l'anglais
        var u = new SpeechSynthesisUtterance(q.t);
        u.lang = voix ? codeLangue(voix.lang) : (en ? 'en-GB' : 'fr-FR'); if (voix) u.voice = voix; u.rate = en ? 0.8 : 0.95; u.pitch = 1.1;
        synth.speak(u);
      });
      var k = $('kiko'); k.classList.add('parle'); clearTimeout(dis.t); dis.t = setTimeout(function () { k.classList.remove('parle'); }, 1300);
    } catch (e) { }
  }
  function majSon() { $('son').setAttribute('aria-pressed', etat.son ? 'false' : 'true'); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); majVoix(); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else if (synth) try { synth.cancel(); } catch (e) { } });

  // ---------- répétition espacée : un mot raté pèse plus lourd, un mot su s'allège ----------
  var S = null;
  function fiche(id) { var f = etat.mots[age][id]; if (!f) f = etat.mots[age][id] = { e: 0, v: 0 }; return f; }
  function su(id) { var f = fiche(id); f.v++; if (f.e > 0) f.e--; }
  function rate(id) { var f = fiche(id); f.v++; f.e = Math.min(6, f.e + 2); }
  function poids(id) { var f = etat.mots[age][id]; return f ? 1 + 2 * f.e + (f.v ? 0 : 1) : 2; }
  function tire(pool, n) {
    var p = pool.slice(), out = [], tot, w, r, i;
    while (out.length < n && p.length) {
      tot = 0; w = p.map(function (id) { var x = poids(id); tot += x; return x; }); r = Math.random() * tot;
      for (i = 0; i < p.length - 1; i++) { r -= w[i]; if (r <= 0) break; }
      out.push(p.splice(i, 1)[0]);
    }
    return out;
  }
  function autres(id, n, parmi) {
    var l = melange(parmi.filter(function (x) { return x !== id; })).slice(0, n);
    if (l.length < n) l = l.concat(melange(TH[M[id].theme].filter(function (x) { return x !== id && l.indexOf(x) < 0; })).slice(0, n - l.length));
    return l;
  }
  function anciens(i) {            // les mots des escales précédentes qui ont été ratés
    var l = [], k; for (k = 0; k < i; k++) LIEUX[k].themes.forEach(function (t) { TH[t].forEach(function (id) { var f = etat.mots[age][id]; if (f && f.e > 0) l.push(id); }); });
    return l;
  }

  // ---------- petits morceaux d'écran ----------
  var HP = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12" fill="none"/></svg>';
  var ETOILE = '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M20 3l5.200 10.800 11.800 1.600-8.600 8.300 2.100 11.700L20 29.800 9.500 35.400l2.100-11.700L3 15.400l11.800-1.600z"/></svg>';
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function titre(t, sous) { $('titre').innerHTML = t + (sous ? '<small>' + sous + '</small>' : ''); }
  function consigne(t) { $('consigne').textContent = t; }
  function aide(h) { var a = $('aide'); a.innerHTML = h || ''; a.hidden = !h; if (h && !CALME) { a.classList.remove('pop'); void a.offsetWidth; a.classList.add('pop'); } if (document.body.dataset.ecran === 'jeu') ajuste(); }
  function motHtml(id, o) {           // le mot anglais ; sans voix anglaise, sa prononciation «\u00a0à la française\u00a0»
    o = o || {}; var m = M[id], h = '';
    if (o.img) h += A.dessin(id, o.teinte);
    if (!o.cache) h += '<span class="en" lang="en">' + m.en + '</span>';
    if (!audible()) h += '<span class="pron">«\u00a0' + m.pron + '\u00a0»</span>';
    if (o.fr) h += '<span class="fr">' + m.fr + '</span>';
    return h;
  }
  function phraseHtml(en, fr) { return '<span class="en phrase" lang="en">' + en + '</span>' + (fr ? '<span class="fr">' + fr + '</span>' : ''); }
  function grande(id, teinte) { return A.dessin(id, teinte, 'grande'); }
  function bouton(k, h, label) { return '<button type="button" class="carte" data-k="' + k + '"' + (label ? ' aria-label="' + label + '"' : '') + '>' + h + '</button>'; }
  function oui() { return unParmi(['Yes!', 'Good!', 'Well done!', 'Great!']); }

  var verrou = 0;
  function verrouille(ms) { verrou = Date.now() + ms; }
  function tropTot() { return Date.now() < verrou; }
  var minuteries = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function arrete() { minuteries.forEach(clearTimeout); minuteries = []; if (synth) try { synth.cancel(); } catch (e) { } }

  function eclats(el) {               // quelques étoiles qui jaillissent de la bonne réponse
    if (CALME || !el) return;
    var b = el.getBoundingClientRect(), i, s;
    for (i = 0; i < 7; i++) {
      s = document.createElement('i'); s.className = 'eclat'; s.innerHTML = ETOILE;
      s.style.left = (b.left + b.width / 2) + 'px'; s.style.top = (b.top + b.height / 2) + 'px';
      s.style.setProperty('--dx', Math.round(Math.cos(i * 0.9) * (60 + alea(50))) + 'px'); s.style.setProperty('--dy', Math.round(Math.sin(i * 0.9) * (60 + alea(50)) - 30) + 'px');
      document.body.appendChild(s); (function (x) { setTimeout(function () { if (x.parentNode) x.parentNode.removeChild(x); }, 900); })(s);
    }
  }

  // la taille des cartes-images : la plus grande qui tient dans la zone, quel que soit l'écran
  function ajuste() {
    var g = zone.querySelector('.grille.img, .grille.memo'); if (!g) return;
    var n = [].filter.call(g.children, function (x) { return !x.hidden; }).length, W = g.clientWidth, H = g.clientHeight, trou = W < 500 ? 8 : 14, mieux = 0, cols = 1, c, l, t;
    for (c = 1; c <= n; c++) { l = Math.ceil(n / c); t = Math.min((W - trou * (c - 1)) / c, (H - trou * (l - 1)) / l); if (t > mieux + 0.5) { mieux = t; cols = c; } }
    g.style.setProperty('--t', Math.max(56, Math.min(300, Math.floor(mieux))) + 'px'); g.style.setProperty('--c', cols); g.style.setProperty('--trou', trou + 'px');
  }

  // ---------- écrans ----------
  function ecran(nom) {
    arrete(); actif = null; redire = null; verrouille(400);          // un double toucher ne doit pas agir sur l'écran qui arrive
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fin'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('reecouter').hidden = nom !== 'carte' || !parle() || !window.speechSynthesis;
    $('maison').hidden = nom === 'accueil'; $('maison').setAttribute('aria-label', nom === 'carte' ? (joueur() ? 'Accueil du jeu' : 'Changer d’âge') : 'Revenir à la carte');
    window.scrollTo(0, 0);
  }
  $('maison').addEventListener('click', function () { audio(); SON.clic(); if (document.body.dataset.ecran === 'carte') recule('carte', accueil); else recule('jeu', carte); });

  // le bouton retour du navigateur (ou le geste de la tablette) : d'une escale à la carte, de la carte au choix de l'âge, et ensuite seulement on quitte le jeu.
  // Après un rechargement, on retrouve la carte de son âge.
  var recul = false;
  function etape() { try { return history.state && history.state.voyage ? history.state : null; } catch (e) { return null; } }
  function pousse(nom) { try { history.pushState({ voyage: nom, age: age }, ''); } catch (e) { } }
  function recule(depuis, sinon) {
    if (recul) return;
    var st = etape();
    if (st && st.voyage === depuis) { try { recul = true; history.back(); setTimeout(function () { recul = false; }, 800); return; } catch (e) { recul = false; } }
    sinon();
  }
  function reprend(st) { if (age !== st.age) entre(st.age); carte(); }
  window.addEventListener('popstate', function () {
    var st = etape(); recul = false;
    if (!st) accueil(); else if (st.voyage === 'jeu') { try { history.back(); } catch (e) { reprend(st); } } else reprend(st);
  });

  function accueil() { ecran('accueil'); titre('Hello\u00a0! Le voyage en ballon'); }
  $('grandBallon').innerHTML = A.montgolfiere();
  $('vig4').innerHTML = A.dessin('lion') + '<i class="hp">' + HP + '</i>';
  $('vig7').innerHTML = '<i class="l">c</i><i class="l">a</i><i class="l">t</i>' + A.dessin('cat');
  $('kiko').innerHTML = A.kiko();
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); if (document.body.dataset.ecran !== 'accueil' || tropTot()) return; entre(choisitPorte(b.dataset.age)); pousse('carte'); carte(); }); });
  $('autrePage').addEventListener('click', function () { var q = autrePage(); if (!q || enVol || tropTot()) return; audio(); SON.clic(); entre(q[0]); try { history.replaceState({ voyage: 'carte', age: age }, ''); } catch (e) { } carte(); });

  // ---------- la carte : la ville vue du ballon ----------
  var PAYS = { W: 1180, H: 740, s: 1, cote: 250, P: [[150, 612], [405, 655], [655, 602], [915, 655], [1040, 440], [775, 418], [490, 404], [190, 414]] };
  var PORT = { W: 520, H: 900, s: 0.95, cote: 150, P: [[135, 828], [385, 772], [138, 650], [385, 590], [138, 470], [385, 408], [145, 292], [378, 226]] };
  var dernier = -1, planLarge = null, enVol = false;
  function prochain() {            // l'escale proposée : la première à faire à partir de celles que son niveau ouvre, puis celles qu'il a sautées
    var a = avance(), i; for (i = 0; i < LIEUX.length; i++) if (!etat.fait[age][LIEUX[(a + i) % LIEUX.length].id]) return (a + i) % LIEUX.length; return LIEUX.length;
  }
  function ouvertes() { return LIEUX.length; }      // la dernière escale où l'on peut aller
  function arbre(x, y, t, f) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + t + ')"><rect x="-3" y="-14" width="6" height="16" rx="2" fill="#8a5a3c"/><circle cx="0" cy="-24" r="14" fill="' + f + '"/></g>'; }
  function maisonnette(x, y, t, f) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + t + ')"><rect x="-13" y="-18" width="26" height="18" rx="2" fill="#fff3d6"/><path d="M-17-17L0-32L17-17z" fill="' + f + '"/><rect x="-4" y="-10" width="8" height="10" fill="#8a5a3c"/></g>'; }
  function nuagePlan(x, y, t, cls) { return '<svg class="nuage ' + cls + '" viewBox="-24 -38 102 62" style="left:' + (x - 24 * t) + 'px;top:' + (y - 38 * t) + 'px;width:' + (102 * t) + 'px;height:' + (62 * t) + 'px"><g fill="#fff" opacity=".92"><circle cx="0" cy="0" r="22"/><circle cx="26" cy="-10" r="26"/><circle cx="54" cy="0" r="20"/><rect x="-18" y="0" width="88" height="22" rx="11"/></g></svg>'; }
  function dessinLieu(id) { return (age === '9' ? G9 : A).lieu(id); }
  // où poser le ballon près d'une escale : jamais sur une étiquette, une pastille ou des étoiles, le moins possible sur un dessin
  function posBallon(G, i) {
    i = Math.max(0, Math.min(LIEUX.length - 1, i)); if (G.pos && G.pos[i]) return G.pos[i];
    var s = G.s, q = G.P[i], interdits = [], dessins = [], mieux = null, note, dx, dy, b;
    function croise(a, c) { return Math.max(0, Math.min(a[2], c[2]) - Math.max(a[0], c[0])) * Math.max(0, Math.min(a[3], c[3]) - Math.max(a[1], c[1])); }
    G.P.forEach(function (o, k) {
      var lw = Math.max(96, LIEUX[k].nom.length * 11 + 34) * s;
      interdits.push([o[0] - lw / 2 - 6, o[1] + 4 * s, o[0] + lw / 2 + 6, o[1] + 44 * s], [o[0] - 92 * s, o[1] - 116 * s, o[0] - 48 * s, o[1] - 72 * s], [o[0] - 42 * s, o[1] - 150 * s, o[0] + 42 * s, o[1] - 122 * s]);
      dessins.push([o[0] - 78 * s, o[1] - 124 * s, o[0] + 78 * s, o[1]]);
    });
    for (dx = -130; dx <= 130; dx += 10) for (dy = -210; dy <= 10; dy += 10) {
      b = [q[0] + dx * s - 54 * s, q[1] + dy * s - 143 * s, q[0] + dx * s + 54 * s, q[1] + dy * s + 8 * s];
      if (b[0] < 4 || b[2] > G.W - 4 || b[1] < 4) continue;
      note = Math.abs(dx) * 30 + Math.abs(dy + 100) * 30;
      interdits.forEach(function (r) { note += croise(b, r) * 1000; }); dessins.forEach(function (r) { note += croise(b, r); });
      if (!mieux || note < mieux[0]) mieux = [note, q[0] + dx * s, q[1] + dy * s];
    }
    G.pos = G.pos || []; G.pos[i] = mieux ? [mieux[1], mieux[2]] : [q[0] + 66 * s, q[1] - 70 * s];
    return G.pos[i];
  }
  function dessinePlan() {
    // Le décor (ciel, mer, route, escales) est un dessin qui ne bouge jamais ; tout ce qui bouge (nuages, vagues, bateau, ballon, appel de la prochaine escale)
    // est posé par-dessus dans un calque à part, animé seulement par transform et opacity : la tablette ne redessine pas la carte à chaque image.
    var boite = $('plan'), large = boite.clientWidth / Math.max(1, boite.clientHeight) > 1.05, G = large ? PAYS : PORT, W = G.W, H = G.H, s = G.s, x0 = -900, w = W + 1800, i, x, y, h, c, d, g = 7, np = prochain(), loin = ouvertes();
    planLarge = large;
    function hasard() { g = (g * 16807) % 2147483647; return g / 2147483647; }
    h = '<svg viewBox="0 0 ' + W + ' ' + H + '" preserveAspectRatio="xMidYMid meet" role="group" aria-label="La carte du voyage"><defs><linearGradient id="gciel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#7fc8f5"/><stop offset="1" stop-color="#d8f1ff"/></linearGradient></defs>';
    h += '<rect x="' + x0 + '" y="-700" width="' + w + '" height="' + (700 + G.cote) + '" fill="url(#gciel)"/><rect x="' + x0 + '" y="-700" width="' + w + '" height="700" fill="#7fc8f5"/>';
    h += '<circle cx="' + (W - 110) + '" cy="70" r="40" fill="#ffe27a"/><circle cx="' + (W - 110) + '" cy="70" r="56" fill="#ffe27a" opacity=".35"/>';
    h += '<rect x="' + x0 + '" y="' + (G.cote - 62) + '" width="' + w + '" height="170" fill="#55b6e6"/>';
    c = '<div id="calque" aria-hidden="true" style="width:' + W + 'px;height:' + H + 'px;transform:translate(-50%,-50%) scale(' + Math.min(boite.clientWidth / W, boite.clientHeight / H) + ')">';
    c += nuagePlan(W * 0.12, 70, 1, 'a') + nuagePlan(W * 0.5, 44, 0.8, 'b') + nuagePlan(W * 0.72, 120, 0.7, 'a');
    c += '<svg class="vague" viewBox="0 0 ' + w + ' 24" style="left:' + x0 + 'px;top:' + (G.cote - 46) + 'px;width:' + w + 'px;height:24px"><path d="M0 12q20-8 40 0t40 0 ' + new Array(60).join('40 0 ') + '" fill="none" stroke="#fff" stroke-width="3" opacity=".5" stroke-linecap="round" stroke-dasharray="46 60"/></svg>';
    c += '<svg class="bateau" viewBox="-4 -38 52 54" style="left:' + (W * 0.3 - 4) + 'px;top:' + (G.cote - 64) + 'px;width:52px;height:54px"><g stroke="' + K + '" stroke-width="2.500" stroke-linejoin="round"><path d="M0 0h44l-8 12h-28z" fill="#e8423c"/><path d="M22 0v-34l18 28z" fill="#fff"/></g></svg>';
    d = 'M' + x0 + ' ' + (G.cote + 40); for (x = x0; x <= x0 + w; x += 90) d += 'L' + x + ' ' + Math.round(G.cote + 34 + 16 * Math.sin(x / 130) + 8 * Math.sin(x / 47));
    h += '<path d="' + d + 'V' + (H + 900) + 'H' + x0 + 'z" fill="#9fd872"/>';
    h += '<ellipse cx="' + (G.P[6][0] + 10) + '" cy="' + (G.P[6][1] - 62 * s) + '" rx="' + (190 * s) + '" ry="' + (96 * s) + '" fill="#f6dc9a"/>';
    for (i = 0; i < 9; i++) h += '<ellipse cx="' + Math.round(hasard() * W) + '" cy="' + Math.round(G.cote + 120 + hasard() * (H - G.cote - 100)) + '" rx="' + Math.round(70 + hasard() * 90) + '" ry="' + Math.round(22 + hasard() * 26) + '" fill="#b4e488" opacity=".8"/>';
    d = ''; G.P.forEach(function (q, k) {            // la route qui relie les escales
      var a = G.P[k - 1]; if (!k) { d = 'M' + q[0] + ' ' + (q[1] + 6); return; }
      d += 'C' + Math.round(a[0] + (q[0] - a[0]) * 0.5) + ' ' + (a[1] + 6 + (k % 2 ? 46 : -46) * s) + ' ' + Math.round(a[0] + (q[0] - a[0]) * 0.5) + ' ' + (q[1] + 6 + (k % 2 ? 46 : -46) * s) + ' ' + q[0] + ' ' + (q[1] + 6);
    });
    h += '<path d="' + d + '" fill="none" stroke="#e9d39a" stroke-width="' + (26 * s) + '" stroke-linecap="round"/><path d="' + d + '" fill="none" stroke="#fff8e0" stroke-width="' + (4 * s) + '" stroke-dasharray="14 16" stroke-linecap="round"/>';
    h += '<g stroke="' + K + '" stroke-width="2.500" stroke-linejoin="round">';
    for (i = 0; i < 46; i++) {
      x = Math.round(hasard() * (W + 300) - 150); y = Math.round(G.cote + 90 + hasard() * (H - G.cote - 60));
      if (G.P.some(function (q) { return Math.abs(x - q[0]) < 118 * s && y > q[1] - 170 * s && y < q[1] + 62 * s; })) continue;
      if (Math.abs(x - G.P[6][0]) < 200 * s && y < G.P[6][1] + 20) continue;
      h += i % 6 === 0 ? maisonnette(x, y, 1.1 * s, ['#e8423c', '#3f8fe0', '#f08a24'][i % 3]) : arbre(x, y, (0.8 + hasard() * 0.5) * s, ['#4fb36a', '#6cc66a', '#3fa35c'][i % 3]);
    }
    h += '</g>';
    G.P.forEach(function (q, k) {
      var l = LIEUX[k], fait = etat.fait[age][l.id], cls = fait ? 'fait' : (k <= loin ? 'ouvert' : 'ferme'), lw = Math.max(96, l.nom.length * 11 + 34);
      h += '<g class="lieu ' + cls + (k === np ? ' ici' : '') + '" data-i="' + k + '" role="button" tabindex="0" aria-label="Escale ' + (k + 1) + ', ' + l.nom + '\u00a0: ' + l.sujet + (cls === 'ferme' ? ' (pas encore ouverte)' : fait ? ' (déjà visitée)' : '') + '" transform="translate(' + (q[0] - 80 * s) + ' ' + (q[1] - 124 * s) + ') scale(' + s + ')">' +
        '<ellipse cx="80" cy="125" rx="84" ry="13" fill="#3a2f52" opacity=".14"/><g class="dessin">' + dessinLieu(l.id) + '</g>' +
        '<g class="etiquette" transform="translate(80 148)"><rect x="' + (-lw / 2) + '" y="-16" width="' + lw + '" height="32" rx="16" fill="#fff" stroke="' + K + '" stroke-width="2.500"/><text x="0" y="6.500" text-anchor="middle">' + l.nom + '</text></g>' +
        '<g class="pastille" transform="translate(10 30)"><circle r="17" fill="' + (fait ? '#ffd23f' : cls === 'ferme' ? '#d5d9e2' : '#fff') + '" stroke="' + K + '" stroke-width="2.500"/>' +
        (fait ? '<path transform="translate(-13 -13.500) scale(.65)" d="M20 3l5.200 10.800 11.800 1.600-8.600 8.300 2.100 11.700L20 29.800 9.500 35.400l2.100-11.700L3 15.400l11.800-1.600z" fill="#fff" stroke="' + K + '" stroke-width="3" stroke-linejoin="round"/>' :
          cls === 'ferme' ? '<rect x="-7" y="-2" width="14" height="11" rx="2.500" fill="' + K + '"/><path d="M-4-2v-4a4 4 0 0 1 8 0v4" fill="none" stroke="' + K + '" stroke-width="2.500"/>' : '<text x="0" y="6.500" text-anchor="middle">' + (k + 1) + '</text>') + '</g>' +
        (fait && !petit() ? '<g class="score" transform="translate(80 -6)">' + [0, 1, 2].map(function (e) { return '<path transform="translate(' + (e * 24 - 36) + ' -12) scale(.6)" d="M20 3l5.200 10.800 11.800 1.600-8.600 8.300 2.100 11.700L20 29.800 9.500 35.400l2.100-11.700L3 15.400l11.800-1.600z" fill="' + (e < fait ? '#ffd23f' : '#fff') + '" stroke="' + K + '" stroke-width="3" stroke-linejoin="round"/>'; }).join('') + '</g>' : '') +
        '<rect class="touche" x="-14" y="-24" width="188" height="194" fill="transparent"/></g>';
    });
    var b = posBallon(G, dernier >= 0 ? dernier : np);
    if (np < LIEUX.length) c += '<i class="appel" style="left:' + (G.P[np][0] - 92 * s) + 'px;top:' + (G.P[np][1] - 116 * s) + 'px;width:' + (44 * s) + 'px;height:' + (44 * s) + 'px"></i>';
    c += '<div id="ballon" style="left:' + (-52 * s) + 'px;top:' + (-141 * s) + 'px;width:' + (103.2 * s) + 'px;height:' + (146.2 * s) + 'px;transform:translate(' + b[0] + 'px,' + b[1] + 'px)"><svg class="flotte" viewBox="0 0 120 170">' + A.montgolfiere() + '</svg></div></div>';
    boite.innerHTML = h + '</svg>' + c;
    return G;
  }
  function volVers(i, puis) {
    var G = planLarge ? PAYS : PORT, b = posBallon(G, i), el = $('ballon'), loin = dernier !== i;
    if (el) el.style.transform = 'translate(' + b[0] + 'px,' + b[1] + 'px)';
    if (loin && !CALME) SON.vent();
    dernier = i;
    if (puis) plusTard(puis, loin && !CALME ? 1500 : 250);
  }
  function messageCarte(t) { var p = $('motCarte'); p.textContent = t; p.hidden = !t; clearTimeout(messageCarte.t); if (t) messageCarte.t = setTimeout(function () { p.hidden = true; }, 3200); }
  var ditCarte = '';
  $('reecouter').addEventListener('click', function () { audio(); dis([FR(ditCarte)]); });
  function carte() {
    ecran('carte'); enVol = false; messageCarte('');
    var np = prochain();
    titre(np >= LIEUX.length ? 'Tout le voyage est fait\u00a0!' : 'Où va le ballon\u00a0?', joueur() ? { '3': 'Petit voyage', '4': 'Premier voyage', '7': 'Voyage en ville', '9': 'Dans la grande ville' }[age] : petit() ? '3 à 5 ans' : '6 ans et plus');
    dessinePlan();
    var q = autrePage(); $('autrePage').hidden = !q; if (q) $('autrePage').textContent = q[1];
    if (np < LIEUX.length && dernier !== np) plusTard(function () { volVers(np); }, 500);
    if (parle()) plusTard(function () { dis([FR(ditCarte = np >= LIEUX.length ? 'Tu as fait tout le voyage\u00a0! Touche un endroit pour y retourner.' : 'Touche ' + LIEUX[np].nom + ' pour y aller en ballon.')]); }, 300);
  }
  function choisitLieu(el) {
    if (enVol || !el || tropTot()) return;
    var i = +el.dataset.i, np = prochain(); audio();
    if (i > ouvertes()) {
      SON.oups(); el.classList.remove('refus'); void el.getBoundingClientRect(); el.classList.add('refus');
      messageCarte('Pas encore\u00a0! D’abord\u00a0: ' + LIEUX[np].nom + '.'); if (parle()) dis([FR('Pas encore\u00a0! D’abord, ' + LIEUX[np].nom + '.')]);
      return;
    }
    SON.clic(); enVol = true; arrete(); el.classList.add('choisi');          // l'endroit touché répond tout de suite, avant que le ballon parte
    volVers(i, function () { pousse('jeu'); demarre(i); });
  }
  $('plan').addEventListener('click', function (e) { choisitLieu(e.target.closest('.lieu')); });
  $('plan').addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { var l = e.target.closest('.lieu'); if (l) { e.preventDefault(); choisitLieu(l); } } });

  // ---------- les activités ----------
  var actif = null, redire = null;
  function fou() { if (S) S.fous++; }                    // un toucher « dans le vide » : trop tôt, ou sur une carte déjà jouée
  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b || b.disabled) return; audio();
    if (b.classList.contains('hp')) { if (redire) redire(); return; }
    if (b.id === 'suite') { if (tropTot()) return; b.disabled = true; SON.clic(); suivant(); return; }
    if (tropTot()) { fou(); return; }
    if (actif) actif(b);
  });
  $('redire').addEventListener('click', function () { audio(); SON.clic(); if (redire) redire(); });
  function perles() {
    var h = '', i; for (i = 0; i < S.tours.length; i++) h += '<i class="' + (i < S.k ? 'ok' : i === S.k ? 'ici' : '') + '"></i>';
    $('perles').innerHTML = h;
  }
  function rattrape(R) {              // le mot raté revient une fois de plus avant la fin de l'escale
    if (!R.refaire || S.rattrapes >= (age === '3' ? 1 : 2)) return;
    var r = R.refaire(); if (!r) return; r.encore = true;
    var fin = S.tours.length; if (S.tours[fin - 1].t === 'memoire') fin--;
    S.tours.splice(fin, 0, r); S.rattrapes++; perles();
  }
  function reussi(R, el, pause) {
    SON.bon(); eclats(el);
    S.notes++; if (!R.fautes) S.justes++;
    if (S.neuve && !R.encore && joueur()) try { JR.resultat(!R.fautes); } catch (e) { }      // une fois par question d'une escale jamais réussie ; la question de rattrapage ne compte pas
    if (R.retiens) S.retiens = R.retiens;
    if (R.mot) { if (R.fautes) { /* déjà noté comme raté */ } else su(R.mot); garde(); }
    if (R.apres) aide(R.apres());
    if (R.apresDire) dis(R.apresDire());
    if (R.grand) { suite(el); return; }
    plusTard(suivant, pause || (age === '3' ? 3200 : age === '4' ? 2000 : 2300));
  }
  function suite(el) {                // les grandes escales : on lit la phrase et la règle à son rythme, puis on continue
    [].forEach.call(zone.querySelectorAll('.carte:not(.oui), .tuiles'), function (x) { x.hidden = true; });
    var g = zone.querySelector('.grille.etiq'), trou = zone.querySelector('.blanc'); if (g) g.classList.add('seule'); if (trou) { trou.className = 'rempli'; trou.innerHTML = el.innerHTML; }
    var b = document.createElement('button'); b.type = 'button'; b.id = 'suite'; b.className = 'gros'; b.textContent = 'Continuer'; zone.appendChild(b); verrouille(500); ajuste();
  }
  // une erreur : on montre ce qui a été touché et son nom, puis ce qu'on cherche ; Kiko le redit
  function fautif(R, touche) {
    SON.oups(); R.fautes++; S.err++; verrouille(700);
    if (R.fautes === 1 && R.mot) { rate(R.mot); garde(); rattrape(R); }
    var h = '', suite = R.secoursDire ? R.secoursDire() : R.dire ? R.dire() : [];
    if (R.grand && jeune() && touche) suite = voix(touche.texteDit || touche.brut || '').concat(suite);
    if (touche && touche.mot) { touche.en = touche.en || M[touche.mot].en; h = '<span class="pris"><span class="fr">Tu as touché\u00a0:</span>' + (touche.img ? A.dessin(touche.mot, touche.teinte) : '') + '<span class="en" lang="en">' + touche.en + '</span>' + (audible() ? '' : '<span class="pron">«\u00a0' + (touche.pron || M[touche.mot].pron) + '\u00a0»</span>') + '<span class="fr">' + (touche.fr || M[touche.mot].fr) + '</span></span>'; }
    else if (touche && touche.texte) h = '<span class="pris"><span class="fr">' + touche.texte + '</span></span>';
    if (R.secours) h += '<span class="cherche">' + (h ? '<span class="fr">' + (R.titreSecours || 'On cherche\u00a0:') + '</span>' : '') + R.secours() + '</span>';
    if (h) aide(h);
    if (touche && touche.mot && petit()) suite = [FR('Ça, c’est'), EN(touche.en + '.'), FR('Écoute encore.')].concat(R.dire ? R.dire() : []);
    else if (touche && touche.mot && jeune()) suite = [FR('Ça, c’est'), EN(touche.en + '.'), FR('On cherche')].concat(suite);
    dis(suite);
  }

  // découvrir : on touche chaque image, Kiko dit son nom
  function jDecouvre(R) {
    var texte = petit() ? 'Touche chaque image pour l’écouter.' : 'Touche les images pour écouter leur nom en anglais.', vus = {}, n = 0, parti = false;
    consigne(texte);
    zone.innerHTML = '<div class="grille img decouvre">' + R.mots.map(function (id) { return '<button type="button" class="carte" data-id="' + id + '" aria-label="' + M[id].fr + '">' + A.dessin(id) + (!petit() ? '<b lang="en">' + M[id].en + '</b>' : '') + '</button>'; }).join('') + '</div>' +
      (!petit() ? '<button type="button" class="gros" id="parti">C’est parti\u00a0!</button>' : '');
    ajuste();
    redire = function () { dis([FR(texte)]); };
    dis([EN('Hello!')].concat(parle() ? [FR(S.lieu.dit + ' ' + texte)] : []));
    actif = function (b) {
      if (b.id === 'parti') {
        if (parti) return;
        if (n < R.mots.length && !etat.fait[age][S.lieu.id]) {       // première visite : chaque mot s'écoute une fois
          SON.oups(); aide('<span class="fr">Touche d’abord chaque image pour écouter son nom.</span>');
          [].forEach.call(zone.querySelectorAll('.carte:not(.vu)'), function (c) { c.classList.add('indice'); });
          return;
        }
        parti = true; SON.clic(); suivant(); return;
      }
      var id = b.dataset.id; if (!id || parti) return;
      SON.carte(); b.classList.remove('saute', 'indice'); void b.offsetWidth; b.classList.add('vu'); b.classList.add('saute');
      aide(motHtml(id, { fr: 1 })); dis([EN(M[id].en)].concat(age === '3' || jeune() ? [FR(M[id].fr)] : []));
      if (!vus[id]) { vus[id] = 1; n++; }
      if (n === R.mots.length) { if (petit()) { parti = true; plusTard(function () { eclats(b); SON.bon(); }, 900); plusTard(suivant, age === '3' ? 2900 : 2100); } else $('parti').classList.add('pret'); }
    };
  }

  // choisir : une question (entendue, lue ou montrée) et plusieurs réponses, en images ou en mots
  function jChoix(R) {
    var fini = false;
    consigne(typeof R.consigne === 'function' ? R.consigne() : R.consigne);
    var stim = typeof R.stim === 'function' ? R.stim() : R.stim;
    zone.innerHTML = (stim ? '<div class="stim">' + stim + '</div>' : '') + '<div class="grille ' + (R.img ? 'img' : 'etiq') + (R.long ? ' long' : '') + (R.grand && R.opts.length === 3 && !R.img && !R.long ? ' trois' : '') + '">' + R.opts.map(function (o) { return bouton(o.k, o.h, o.label); }).join('') + '</div>';
    ajuste();
    function annonce(premier) {
      var l = R.dire ? R.dire() : [];
      if (premier && R.fr4 && petit() && !S.dit[R.fr4]) { S.dit[R.fr4] = 1; l = [FR(R.fr4)].concat(l); }
      if (jeune() || R.grand && !premier) l = [FR($('consigne').textContent)].concat(l);
      dis(l);
      if (R.ecrit && !audible()) aide(R.ecrit());
    }
    $('redire').hidden = !R.dire && !R.grand && !jeune(); redire = function () { annonce(false); };
    annonce(true);
    actif = function (b) {
      var k = b.dataset.k; if (k === undefined) return;
      if (fini) { if (k !== R.bon) fou(); return; }
      if (k === R.bon) {
        fini = true; b.classList.add('oui'); [].forEach.call(zone.querySelectorAll('.carte'), function (c) { c.classList.remove('indice'); if (c !== b) c.classList.add('pale'); });
        reussi(R, b);
      } else {
        b.classList.add('non'); b.disabled = true; fautif(R, R.opts.filter(function (o) { return o.k === k; })[0]);
        if (petit() || R.fautes >= 2) { var j = zone.querySelector('.carte[data-k="' + R.bon + '"]'); if (j) j.classList.add('indice'); }
      }
    };
  }

  // remettre en ordre : les lettres d'un mot ou les mots d'une phrase
  function jOrdre(R) {
    var fini = false, pos = 0, ici = 0, tuiles = melange(R.pieces.concat(R.extras || [])), essais = 0;
    while (essais++ < 8 && tuiles.slice(0, R.pieces.length).join('|') === R.pieces.join('|')) tuiles = melange(tuiles);
    consigne(R.consigne);
    zone.innerHTML = '<div class="stim">' + R.stim + '</div><div class="cases ' + R.genre + '" aria-label="Ta réponse">' + R.pieces.map(function () { return '<span class="case"></span>'; }).join('') + '</div>' +
      '<div class="tuiles ' + R.genre + '">' + tuiles.map(function (t) { return '<button type="button" class="tuile" data-t="' + t + '" lang="en">' + t + '</button>'; }).join('') + '</div>';
    var cases = zone.querySelectorAll('.case');
    var lu = [FR(R.consigne)].concat(R.gloss ? [FR(R.gloss)] : []);
    $('redire').hidden = !(R.dire || R.secoursDire); redire = function () { dis((R.grand || jeune() ? lu : []).concat(R.dire ? R.dire() : R.secoursDire())); };
    if (R.dire || jeune()) dis((jeune() ? lu : []).concat(R.dire ? R.dire() : []));
    actif = function (b) {
      if (fini || !b.classList.contains('tuile')) return;
      if (b.dataset.t === R.pieces[pos]) {
        b.classList.add('prise'); b.disabled = true; cases[pos].textContent = b.dataset.t; cases[pos].classList.add('pleine'); SON.pose(pos); pos++; ici = 0;
        [].forEach.call(zone.querySelectorAll('.tuile'), function (t) { t.classList.remove('indice'); });
        if (pos === R.pieces.length) { fini = true; cases[0].parentNode.classList.add('oui'); [].forEach.call(zone.querySelectorAll('.tuile:not(.prise)'), function (t) { t.classList.add('pale'); t.disabled = true; }); reussi(R, cases[0].parentNode, 2600); }
      } else {
        b.classList.remove('tremble'); void b.offsetWidth; b.classList.add('tremble'); ici++;
        fautif(R, { texteDit: R.piege && b.dataset.t === R.piege[0] ? R.piege[1] : '', texte: R.piege && b.dataset.t === R.piege[0] ? riche(R.piege[1]) : (pos ? 'Après «\u00a0<b lang="en">' + R.pieces[pos - 1] + '</b>\u00a0», ce' : 'Ce') + ' n’est pas «\u00a0<b lang="en">' + b.dataset.t + '</b>\u00a0». ' + (ici >= 2 ? (R.genre === 'lettres' ? 'La bonne lettre brille.' : 'Le bon mot brille.') : audible() && !R.grand ? 'Écoute encore.' : 'Cherche encore.') });
        if (ici >= 2) { var j = [].filter.call(zone.querySelectorAll('.tuile:not(.prise)'), function (t) { return t.dataset.t === R.pieces[pos]; })[0]; if (j) j.classList.add('indice'); }
      }
    };
  }
  document.addEventListener('keydown', function (e) {       // au clavier : taper les lettres du mot
    if (document.body.dataset.ecran !== 'jeu' || !actif || e.ctrlKey || e.metaKey || e.altKey || e.key.length !== 1) return;
    var t = [].filter.call(zone.querySelectorAll('.tuiles.lettres .tuile:not(.prise)'), function (x) { return x.dataset.t === e.key.toLowerCase(); })[0];
    if (t) { audio(); actif(t); }
  });

  // mémoire : une carte montre l'image, l'autre dit le mot
  function jMemoire(R) {
    var jeu = [], ouvertes = [], trouves = 0, bloque = false, texte = 'Retourne deux cartes\u00a0: trouve l’image et le mot qui va avec.';
    R.mots.forEach(function (id) { jeu.push({ id: id, g: 'img' }, { id: id, g: 'son' }); }); jeu = R.cartes = melange(jeu);
    consigne(petit() ? 'Trouve l’image et son mot.' : texte);
    zone.innerHTML = '<div class="grille memo">' + jeu.map(function (q, j) { return '<button type="button" class="carte memo" data-j="' + j + '" aria-label="Carte ' + (j + 1) + '"><span class="dos"><svg viewBox="0 0 120 170" aria-hidden="true">' + A.montgolfiere() + '</svg></span><span class="face"></span></button>'; }).join('') + '</div>';
    ajuste();
    $('redire').hidden = false; redire = function () { dis([FR(texte)]); };
    if (parle()) dis([FR(texte)]);
    actif = function (b) {
      if (!b.classList.contains('memo') || b.classList.contains('ouverte')) return;
      if (bloque) { fou(); return; }
      var q = jeu[+b.dataset.j];
      b.querySelector('.face').innerHTML = q.g === 'img' ? A.dessin(q.id) : (audible() ? '<i class="hp">' + HP + '</i>' : '<span class="en" lang="en">' + M[q.id].en + '</span><span class="pron">«\u00a0' + M[q.id].pron + '\u00a0»</span>');
      b.classList.add('ouverte'); SON.carte(); dis([EN(M[q.id].en)]); ouvertes.push(b);
      if (ouvertes.length < 2) return;
      var a = jeu[+ouvertes[0].dataset.j], paire = ouvertes;
      ouvertes = [];
      if (a.id === q.id) {
        paire.forEach(function (x) { x.classList.add('paire'); }); trouves++; su(q.id); garde(); aide(motHtml(q.id, { img: 1, fr: 1 }));
        plusTard(function () { SON.bon(); eclats(b); }, 350);
        if (trouves === R.mots.length) plusTard(suivant, 2200);
      } else { bloque = true; plusTard(function () { paire.forEach(function (x) { x.classList.remove('ouverte'); }); bloque = false; }, 1500); }
    };
  }
  
  // la leçon d'une grande escale : quelques phrases à écouter, avec leur sens, avant les questions
  function jLecon(R) {
    var texte = 'Touche chaque phrase pour l’écouter.', vus = 0;
    consigne(texte);
    zone.innerHTML = '<div class="grille lecon">' + R.phrases.map(function (q, j) { return '<button type="button" class="carte" data-j="' + j + '"><b lang="en">' + q[0] + '</b><span>' + nb(q[1]) + '</span></button>'; }).join('') + '</div><button type="button" class="gros" id="parti">C’est parti\u00a0!</button>';
    aide('<span class="fr">' + riche(S.lieu.regle) + '</span>');
    redire = function () { dis([FR(texte)].concat(voix(S.lieu.regle))); };
    dis([EN('Hello!')].concat(jeune() ? [FR(texte)].concat(voix(S.lieu.regle)) : []));
    actif = function (b) {
      if (b.id === 'parti') {
        if (vus < R.phrases.length && !etat.fait[age][S.lieu.id]) { SON.oups(); if (jeune()) dis([FR(texte)]); [].forEach.call(zone.querySelectorAll('.carte:not(.vu)'), function (c) { c.classList.add('indice'); }); return; }
        SON.clic(); suivant(); return;
      }
      var q = R.phrases[+b.dataset.j]; if (!q) return;
      SON.carte(); if (!b.classList.contains('vu')) vus++; b.classList.remove('indice'); b.classList.add('vu'); dis([EN(q[0])].concat(jeune() ? [FR(q[1])] : []));
      if (vus === R.phrases.length) $('parti').classList.add('pret');
    };
  }
  var JEUX = { lecon: jLecon, decouvre: jDecouvre, choix: jChoix, ordre: jOrdre, memoire: jMemoire };

  // ---------- la fabrique des tours ----------
  function touche(id, parmi, n) {            // 4 ans : écouter, toucher la bonne image
    return { t: 'choix', img: true, mot: id, bon: id, opts: melange([id].concat(autres(id, n - 1, parmi))).map(function (x) { return { k: x, h: A.dessin(x), label: M[x].fr, mot: x, img: true }; }),
      consigne: function () { return audible() ? 'Écoute, et touche la bonne image.' : 'Lis le mot, et touche la bonne image.'; }, fr4: 'Écoute bien, et touche la bonne image.', dire: function () { return [EN(M[id].en)]; }, ecrit: function () { return motHtml(id); },
      secours: function () { return motHtml(id); }, secoursDire: function () { return [FR('Écoute encore.'), EN(M[id].en)]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [EN(oui() + ' ' + M[id].en + '.')]; },
      refaire: function () { return touche(id, parmi, n); } };
  }
  function toucheMini(id, autre) {           // 3 ans : deux images, tout est dit, en anglais puis en français
    var m = M[id], voici = /^(des|les) /.test(m.fr) ? 'Ce sont ' : 'C’est ';
    return { t: 'choix', img: true, mot: id, bon: id, opts: melange([id, autre]).map(function (x) { return { k: x, h: A.dessin(x), label: M[x].fr, mot: x, img: true }; }), consigne: function () { return audible() ? 'Écoute, et touche la bonne image.' : 'Lis le mot, et touche la bonne image.'; },
      fr4: 'Écoute bien, et touche la bonne image.', dire: function () { return [EN(m.en), FR('Où est-ce\u00a0?'), EN(m.en)]; }, ecrit: function () { return motHtml(id); }, secours: function () { return motHtml(id, { fr: 1 }); }, apres: function () { return motHtml(id, { fr: 1 }); },
      apresDire: function () { return [EN(oui() + ' ' + m.en + '.'), FR(voici + m.fr + '.')]; }, refaire: function () { return toucheMini(id, autre); } };
  }

  // ----- les grandes escales (grands.js) -----
  var nb = G9.nb, CONSIGNES = { trous: 'Touche le mot qui manque.', reponses: 'Kiko te parle. Que lui réponds-tu\u00a0?', questions: 'Voici la réponse. Quelle était la question\u00a0?', ordres: 'Traduis la phrase\u00a0: touche les mots dans l’ordre. Attention, un mot est en trop\u00a0!' };
  function riche(t) { return nb(t).replace(/\[([^\]]+)\]/g, '<b lang="en">$1</b>'); }
  function voix(t) { return nb(t).split(/(\[[^\]]+\])/).filter(function (x) { return /[^\s.,:;!?]/.test(x); }).map(function (x) { return x.charAt(0) === '[' ? EN(x.slice(1, -1)) : FR(x.replace(/^[\s.,:;]+/, '')); }); }
  function choix9(bon, faux) { return melange([{ k: 'a', h: bon }].concat(faux.map(function (x, j) { return { k: 'bc'.charAt(j), h: x[0], texte: riche(x[1]), brut: x[1] }; }))); }
  function hp9(en) { return function () { return audible() ? '<button type="button" class="hp" aria-label="Réécouter">' + HP + '</button>' : '<p class="replique longue" lang="en">' + en + '</p>'; }; }
  var F9 = {};
  F9.liste = function (l, id) {
    var q = G9.IDS[id], plein, opts;
    function base(o) { o.grand = true; o.mot = id; o.refaire = function () { return F9.liste(l, id); }; return o; }
    if (l === 'ordres') return base({ t: 'ordre', genre: 'mots', pieces: q[0].split(' '), extras: [q[2]], piege: [q[2], q[3]], gloss: q[1], stim: '<p class="replique longue">' + nb(q[1]) + '</p>', consigne: CONSIGNES.ordres,
      secoursDire: function () { return this.fautes >= 2 ? [EN(q[0])] : []; }, apres: function () { return phraseHtml(q[0], nb(q[1])); }, apresDire: function () { return [EN(q[0])]; }, retiens: '<b lang="en">' + q[0] + '</b> ' + nb(q[1]) });
    if (l === 'ecoutes') return base({ t: 'choix', long: true, bon: 'a', opts: choix9(nb(q[2]), q[3].map(function (x) { return [nb(x[0]), x[1]]; })), consigne: nb(q[1]), stim: hp9(q[0]), dire: function () { return [EN(q[0])]; },
      secours: function () { return '<span class="en passage" lang="en">' + q[0] + '</span>'; }, titreSecours: 'Le texte\u00a0:', apres: function () { return '<span class="fr">' + riche(q[4]) + '</span>'; }, apresDire: function () { return jeune() ? voix(q[4]) : [EN(oui())]; } });
    opts = choix9(etiquette(q[1]), q[2].map(function (x) { return [etiquette(x[0]), x[1]]; }));
    if (l === 'trous') { plein = q[0].replace('___', q[1]); return base({ t: 'choix', bon: 'a', opts: opts, consigne: CONSIGNES.trous, stim: '<p class="replique longue" lang="en">' + q[0].replace('___', '<i class="blanc"></i>') + '</p>',
      secours: function () { return '<span class="fr">«\u00a0' + nb(q[3]) + '\u00a0»</span>'; }, titreSecours: 'La phrase veut dire\u00a0:', apres: function () { return phraseHtml(plein, nb(q[3])); }, apresDire: function () { return [EN(plein.replace(/^\d+:\d+ — /, '').replace(' — ', ' '))]; }, retiens: '<b lang="en">' + plein + '</b> ' + nb(q[3]) }); }
    return base({ t: 'choix', long: true, bon: 'a', opts: opts, consigne: CONSIGNES[l], stim: '<p class="replique longue" lang="en">' + q[0] + '</p>', dire: function () { return [EN(q[0])]; },
      secours: function () { return '<span class="fr">«\u00a0' + nb(q[3].split(' — ')[0]) + '\u00a0»</span>'; }, titreSecours: 'Kiko dit\u00a0:', apres: function () { return phraseHtml(l === 'questions' ? q[1] + ' — ' + q[0] : q[0] + ' — ' + q[1], l === 'questions' ? '' : nb(q[3])); }, apresDire: function () { return l === 'questions' ? [EN(q[1]), EN(q[0])] : [EN(q[1])]; } });
  };
  // une image parmi quatre : l'horloge ou la scène que dit la phrase
  function images9(en, fr, opts, ecrit) {
    return { t: 'choix', img: true, grand: true, bon: '0', opts: melange(opts.map(function (o, j) { return { k: String(j), h: o[0], label: o[1], texte: riche(o[2]), brut: o[2] }; })), consigne: ecrit || !audible() ? 'Lis la phrase, et touche la bonne image.' : 'Écoute, et touche la bonne image.',
      stim: ecrit ? '<p class="replique longue" lang="en">' + en + '</p>' : hp9(en), dire: function () { return [EN(en)]; }, secours: function () { return '<span class="en phrase" lang="en">' + en + '</span>'; }, apres: function () { return phraseHtml(en, fr); }, apresDire: function () { return [EN(en)]; } };
  }
  F9.horloges = function (k) {
    var h = 1 + alea(10), m = k ? [15, 30, 45][(k + S9.tour) % 3] : [30, 0][S9.tour % 2], en = 'It is ' + G9.enHeure(h, m) + '.', fr = 'Il est ' + G9.frHeure(h, m) + '.';
    return images9(en, fr, [[h, m]].concat(G9.horloge(h, m)).map(function (q) { return [G9.dessinHorloge(q[0], q[1]), 'une horloge\u00a0: ' + q[0] + ' h ' + q[1], 'Cette horloge montre [' + G9.enHeure(q[0], q[1]) + '] : ' + G9.frHeure(q[0], q[1]) + '.']; }), k % 2 === 0);
  };
  F9.scenes = function (k) {
    var ou = S9.ou[k % S9.ou.length], b = melange(Object.keys(G9.BETES)), en = 'The ' + b[0] + ' is ' + G9.OU[ou][0] + '.', B = G9.BETES[b[0]];
    return images9(en, maj(B[1]) + ' est ' + G9.OU[ou][1] + '.', G9.scenes(b[0], ou, b[1]).map(function (q) { var x = G9.BETES[q[0]], t = maj(x[1]) + ' est ' + G9.OU[q[1]][1]; return [G9.dessinScene(A.dessin(q[0]), x[2], q[1]), t, t + ' : [' + G9.OU[q[1]][0] + '].']; }), k % 2 === 0);
  };
  function le(id) { return M[id].fr.replace(/^une? (?=[aeéiou])/, 'l’').replace(/^un /, 'le ').replace(/^une /, 'la '); }
  F9.rangs = function (k) {                // trois animaux à remettre à leur place, d'après deux phrases
    var t = melange(TH.zoo).slice(0, 3), droite = k % 2 === 1, en = 'The ' + M[t[1]].en + ' is between the ' + M[t[0]].en + ' and the ' + M[t[2]].en + '. The ' + (droite ? M[t[2]].en + ' is on the right.' : M[t[0]].en + ' is on the left.');
    var repere = droite ? t[2] : t[0], cote = droite ? ['right', 'à droite', 'à gauche'] : ['left', 'à gauche', 'à droite'];
    function rang(l) { return '<span class="rang">' + l.map(function (x) { return A.dessin(x); }).join('') + '</span>'; }
    function dit(l) { return l.map(le).join(', ') + ', de gauche à droite'; }
    var bons = [t, [t[2], t[1], t[0]], droite ? [t[1], t[0], t[2]] : [t[0], t[2], t[1]]], faux = ['', 'Ici, ' + le(repere) + ' est ' + cote[2] + '. [on the ' + cote[0] + '] veut dire « ' + cote[1] + ' ».', 'Ici, ' + le(droite ? t[0] : t[2]) + ' est au milieu. [between] veut dire « entre ».'];
    return { t: 'choix', long: true, grand: true, bon: '0', opts: melange(bons.map(function (l, j) { return { k: String(j), h: rang(l), label: dit(l), texte: riche(faux[j]), brut: faux[j] }; })), consigne: 'Lis, et trouve la bonne rangée d’animaux.', stim: '<p class="replique longue" lang="en">' + en + '</p>', dire: function () { return [EN(en)]; },
      apres: function () { return '<span class="fr">' + maj(le(t[1])) + ' est entre ' + le(t[0]) + ' et ' + le(t[2]) + '. ' + maj(le(repere)) + ' est ' + cote[1] + '.</span>'; }, apresDire: function () { return [EN(oui())]; } };
  };
  F9.nombres = function (k) {
    var n = S9.nombres[k], en = G9.enNombre(n);
    return { t: 'choix', grand: true, bon: String(n), opts: melange([n].concat(G9.voisins(n))).map(function (x) { var t = x + ', c’est [' + G9.enNombre(x) + '].'; return { k: String(x), h: '<span class="chiffre">' + x + '</span>', texte: riche(t), brut: t }; }), consigne: audible() ? 'Écoute, et touche le bon nombre.' : 'Lis, et touche le bon nombre.', stim: hp9(en), dire: function () { return [EN(en)]; },
      secours: function () { return '<span class="en" lang="en">' + en + '</span>'; }, apres: function () { return '<span class="chiffre">' + n + '</span><span class="en" lang="en">' + en + '</span>'; }, apresDire: function () { return [EN(oui() + ' ' + en + '.')]; } };
  };
  var S9 = {};
  function prepare9(i) {
    var x = LIEUX[i], T = [{ t: 'lecon', phrases: x.lecon }], parDix = melange(G9.NOMBRES.filter(function (n) { return n < 20 || n % 10 === 0; })), deux = melange(G9.NOMBRES.filter(function (n) { return n > 20 && n % 10; }));
    S9 = { tour: alea(6), ou: melange(Object.keys(G9.OU)), nombres: [parDix[0], deux[0], deux[1]] };
    x.plan.forEach(function (q) {
      var l = q[0], k; if (!x[l]) { for (k = 0; k < q[1]; k++) T.push(F9[l](k)); return; }
      tire(x[l].map(function (z, j) { return x.id + '.' + l + '.' + j; }), q[1]).forEach(function (id) { T.push(F9.liste(l, id)); });
    });
    return { tours: T, mots: [], encore: '' };
  }
  var F = {};
  F.lire = function (i, mot, pool) {
    var id = mot(), n = i < 2 ? 3 : 4;
    return { t: 'choix', mot: id, bon: id, stim: grande(id), opts: melange([id].concat(autres(id, n - 1, pool))).map(function (x) { return { k: x, h: '<span lang="en">' + M[x].en + '</span>', mot: x }; }), consigne: 'Regarde l’image, et touche son nom.',
      secours: function () { return motHtml(id, { cache: 1, fr: 1 }); }, secoursDire: function () { return [EN(M[id].en)]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [EN(oui() + ' ' + M[id].en + '.')]; },
      refaire: function () { return F.lire(i, function () { return id; }, pool); } };
  };
  F.ecoute = function (i, mot, pool) {
    var id = mot(), n = i < 2 ? 3 : 4;
    return { t: 'choix', mot: id, bon: id, stim: function () { return audible() ? '<button type="button" class="hp" aria-label="Réécouter">' + HP + '</button>' : grande(id); },
      opts: melange([id].concat(autres(id, n - 1, TH[M[id].theme]))).map(function (x) { return { k: x, h: '<span lang="en">' + M[x].en + '</span>', mot: x }; }),
      consigne: function () { return audible() ? 'Écoute, et touche le mot que tu entends.' : 'Lis, et touche le bon mot.'; }, dire: function () { return [EN(M[id].en)]; },
      secours: function () { return motHtml(id, { img: 1, cache: 1, fr: 1 }); }, apres: function () { return motHtml(id, { img: 1, fr: 1 }); }, apresDire: function () { return [EN(oui() + ' ' + M[id].en + '.')]; },
      refaire: function () { return F.ecoute(i, function () { return id; }, pool); } };
  };
  F.ecris = function (i, mot) {
    var max = i < 2 ? 6 : 12, id = mot(function (x) { return /^[a-z]+$/.test(M[x].en) && M[x].en.length <= max; }); if (!id) return null;
    return { t: 'ordre', genre: 'lettres', mot: id, pieces: M[id].en.split(''), stim: grande(id) + '<p class="gloss">' + M[id].fr + '</p>', consigne: 'Écris le mot\u00a0: touche les lettres dans l’ordre.',
      dire: function () { return [EN(M[id].en)]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [EN(oui() + ' ' + M[id].en + '.')]; }, refaire: function () { return F.ecris(i, function () { return id; }); } };
  };
  var SALUTS = [['How are you?', 'Comment vas-tu\u00a0?'], ['I am fine, thank you.', 'Je vais bien, merci.'], ['What is your name?', 'Comment t’appelles-tu\u00a0?'], ['My name is Kiko.', 'Je m’appelle Kiko.'], ['See you soon!', 'À bientôt\u00a0!']];
  function unePhrase(i, mot, pool, k) {
    var l = LIEUX[i].id, id, m, autre;
    if (l === 'maison') { id = mot(function (x) { return M[x].mon; }); m = M[id]; return { mot: id, en: 'This is my ' + m.en + '.', fr: 'Voici ' + m.mon + '.', img: id }; }
    if (l === 'parc') { id = mot(); m = M[id]; return { mot: id, en: 'The balloon is ' + m.en + '.', fr: 'Le ballon est ' + m.fr + '.', img: id }; }
    if (l === 'zoo' || l === 'ferme') { id = mot(); m = M[id]; autre = m.art === 'a' ? 'an' : 'a'; return l === 'zoo' ? { mot: id, en: 'It is ' + m.art + ' ' + m.en + '.', fr: 'C’est ' + m.fr + '.', img: id, extras: [autre] } : { mot: id, en: 'I have ' + m.art + ' ' + m.en + '.', fr: 'J’ai ' + m.fr + '.', img: id, extras: [autre] }; }
    if (l === 'marche') { id = mot(); m = M[id]; return { mot: id, en: 'I like ' + m.pl + '.', fr: 'J’aime ' + m.aime + '.', img: id, extras: ['am'] }; }
    if (l === 'plage') { id = unParmi(TH.meteo.filter(function (x) { return M[x].adj && (!k || x !== unePhrase.avant); })); unePhrase.avant = id; m = M[id]; return { mot: id, en: 'It is ' + m.adj + '.', fr: m.ilfait, img: id, extras: ['a'] }; }
    var s = SALUTS[(k + (unePhrase.dec || 0)) % SALUTS.length]; return { mot: null, en: s[0], fr: s[1], img: 'hello' };
  }
  F.phrase = function (i, mot, pool, k) {
    if (!k) unePhrase.dec = alea(SALUTS.length);
    var q = unePhrase(i, mot, pool, k);
    return { t: 'ordre', genre: 'mots', mot: q.mot, pieces: q.en.split(' '), extras: i >= 3 ? q.extras : null, stim: grande(q.img) + '<p class="gloss">«\u00a0' + q.fr + '\u00a0»</p>', consigne: 'Fais la phrase\u00a0: touche les mots dans l’ordre.',
      gloss: q.fr, dire: i < 3 ? function () { return [EN(q.en)]; } : null, secoursDire: function () { return [EN(q.en)]; }, apres: function () { return phraseHtml(q.en, q.fr); }, apresDire: function () { return [EN(oui() + ' ' + q.en)]; },
      retiens: '<b lang="en">' + q.en + '</b> «\u00a0' + q.fr + '\u00a0»' };
  };
  var TEINTES = ['red', 'blue', 'green', 'yellow', 'pink', 'purple', 'orange', 'black'];
  F.consigne = function (i, mot, pool) {
    var l = LIEUX[i].id, id, m, en, fr, opts, bon, sec, c, v, c2, v2, parle = i >= 6;
    if (l === 'fete') {
      v = tire(TH.vetements, 2); c = melange(TEINTES).slice(0, 2); id = v[0]; bon = v[0] + '_' + c[0]; en = 'Touch the ' + M[c[0]].en + ' ' + M[v[0]].en + '.'; fr = '';
      opts = [[v[0], c[0]], [v[0], c[1]], [v[1], c[0]], [v[1], c[1]]].map(function (o) { return { k: o[0] + '_' + o[1], h: A.dessin(o[0], M[o[1]].hex), label: A.habille(o[0], o[1]), mot: o[0], img: true, teinte: M[o[1]].hex, en: M[o[1]].en + ' ' + M[o[0]].en, pron: M[o[1]].pron + ' ' + M[o[0]].pron, fr: A.habille(o[0], o[1]) }; });
      sec = function () { return A.dessin(v[0], M[c[0]].hex) + '<span class="en" lang="en">' + M[c[0]].en + ' ' + M[v[0]].en + '</span>'; };
    } else {
      id = l === 'plage' ? mot(function (x) { return M[x].ton; }) : mot(); m = M[id]; bon = id;
      en = l === 'plage' ? 'Touch your ' + m.en + '.' : 'Touch the ' + m.en + ' balloon.'; fr = l === 'plage' ? 'Touche ' + m.ton + '.' : 'Touche le ballon ' + m.fr + '.';
      opts = [id].concat(autres(id, 3, TH[m.theme])).map(function (x) { return { k: x, h: A.dessin(x), label: M[x].fr, mot: x, img: true }; });
      sec = function () { return A.dessin(id) + '<span class="fr">«\u00a0' + fr + '\u00a0»</span>'; };
    }
    return { t: 'choix', img: true, mot: id, bon: bon, opts: melange(opts), stim: function () { return parle && audible() ? '<button type="button" class="hp" aria-label="Réécouter">' + HP + '</button>' : '<p class="replique" lang="en">' + en + '</p>'; },
      consigne: function () { return parle && audible() ? 'Écoute Kiko, et fais ce qu’il dit.' : 'Lis ce que dit Kiko, et fais-le.'; }, dire: function () { return [EN(en)]; }, secours: sec,
      apres: function () { return phraseHtml(en, fr ? '«\u00a0' + fr + '\u00a0»' : ''); }, apresDire: function () { return [EN(oui())]; } };
  };
  function etiquette(t) { return '<span lang="en">' + t + '</span>'; }
  function voisins(n) { return melange([n - 1, n + 1, n - 10, n + 10, n + 2, n - 2].filter(function (x) { return x >= 1 && x <= 20; })).slice(0, 3); }
  function etoilesN(n) { var h = '<div class="groupe etoiles n' + (n > 10 ? 'g' : 'p') + '">', j; for (j = 0; j < n; j++) h += ETOILE; return h + '</div>'; }
  F.nombre = function (i, mot, pool, k, impose) {
    var id = impose || mot(), n = M[id].n, genre = k % 3, autresN = voisins(n), base;
    base = { t: 'choix', mot: id, bon: String(n), apres: function () { return '<span class="chiffre">' + n + '</span>' + motHtml(id, { fr: 1 }); }, apresDire: function () { return [EN(oui() + ' ' + M[id].en + '.')]; },
      secoursDire: function () { return [EN(M[id].en)]; }, refaire: function () { return F.nombre(i, mot, pool, k, id); } };
    if (genre === 1) {           // entendre le nombre, toucher les chiffres
      base.stim = function () { return audible() ? '<button type="button" class="hp" aria-label="Réécouter">' + HP + '</button>' : '<p class="replique" lang="en">' + M[id].en + '</p>'; };
      base.consigne = function () { return audible() ? 'Écoute, et touche le bon nombre.' : 'Lis, et touche le bon nombre.'; }; base.dire = function () { return [EN(M[id].en)]; };
      base.opts = melange([n].concat(autresN)).map(function (x) { return { k: String(x), h: '<span class="chiffre">' + x + '</span>', mot: 'n' + x, en: x + ' = ' + M['n' + x].en }; });
      base.secours = function () { return (audible() ? '' : '<span class="pron">«\u00a0' + M[id].pron + '\u00a0»</span>') + '<span class="fr">' + M[id].fr + '</span>'; };
    } else {                     // voir le nombre (en chiffres ou en étoiles à compter), toucher le mot
      base.stim = genre === 2 && n <= 12 ? etoilesN(n) : '<p class="grosNombre">' + n + '</p>';
      base.consigne = genre === 2 && n <= 12 ? 'Compte les étoiles, et touche le bon mot.' : 'Lis le nombre, et touche le bon mot.';
      base.opts = melange([n].concat(autresN)).map(function (x) { return { k: String(x), h: etiquette(M['n' + x].en), mot: 'n' + x, en: M['n' + x].en + ' = ' + x }; });
      base.secours = function () { return (audible() ? '' : '<span class="pron">«\u00a0' + M[id].pron + '\u00a0»</span>') + '<span class="fr">' + M[id].fr + '</span>'; };
    }
    return base;
  };
  F.combien = function (i, mot) {
    var id = mot(function (x) { return M[x].les; }), m = M[id], n = 2 + alea(i >= 5 ? 7 : 5), n2 = n + (n > 2 && alea(2) ? -1 : 1), autre = M[unParmi(TH[m.theme].filter(function (x) { return x !== id && M[x].les; }))], h = '<div class="groupe n' + (n > 4 ? 'g' : 'p') + '">', j;
    for (j = 0; j < n; j++) h += A.dessin(id);
    function txt(nb, w) { return M['n' + nb].en + ' ' + w.pl; }
    function opt(k, nb, w) { return { k: k, h: etiquette(txt(nb, w)), texte: '«\u00a0<b lang="en">' + txt(nb, w) + '</b>\u00a0» veut dire\u00a0: ' + M['n' + nb].fr + ' ' + w.les + '.' }; }
    return { t: 'choix', mot: id, bon: 'a', stim: h + '</div>', consigne: 'Compte, et touche la bonne étiquette.',
      opts: melange([opt('a', n, m), opt('b', n2, m), opt('c', n, autre), opt('d', n2, autre)]),
      secours: function () { return motHtml(id, { img: 1, fr: 1 }) + '<span class="fr">' + M['n' + n].fr + ' = <b lang="en">' + M['n' + n].en + '</b></span>'; }, secoursDire: function () { return [EN(txt(n, m))]; },
      apres: function () { return phraseHtml(txt(n, m), M['n' + n].fr + ' ' + m.les); }, apresDire: function () { return [EN(oui() + ' ' + txt(n, m) + '.')]; },
      retiens: '<b lang="en">' + txt(n, m) + '</b> «\u00a0' + M['n' + n].fr + ' ' + m.les + '\u00a0»' };
  };
  var DIALOGUES = [
    { q: 'Hello!', r: 'Hello! How are you?', x: ['Goodbye!', 'Good night!'], frq: 'Bonjour\u00a0!', fr: '«\u00a0Bonjour\u00a0! — Bonjour\u00a0! Comment vas-tu\u00a0?\u00a0»' },
    { q: 'Goodbye!', r: 'See you soon!', x: ['Good morning!', 'I am seven.'], frq: 'Au revoir\u00a0!', fr: '«\u00a0Au revoir\u00a0! — À bientôt\u00a0!\u00a0»' },
    { q: 'How are you?', r: 'I am fine, thank you.', x: ['My name is Kiko.', 'It is a hat.'], frq: 'Comment vas-tu\u00a0?', fr: '«\u00a0Comment vas-tu\u00a0? — Je vais bien, merci.\u00a0»' },
    { q: 'What is your name?', r: 'My name is Sam.', x: ['I am fine, thank you.', 'I like apples.'], frq: 'Comment t’appelles-tu\u00a0?', fr: '«\u00a0Comment t’appelles-tu\u00a0? — Je m’appelle Sam.\u00a0»' },
    { q: 'How old are you?', r: 'I am seven.', x: ['I am fine, thank you.', 'It is sunny.'], frq: 'Quel âge as-tu\u00a0?', fr: '«\u00a0Quel âge as-tu\u00a0? — J’ai sept ans.\u00a0»' },
    { q: 'Here is a cake for you.', r: 'Thank you!', x: ['Goodbye!', 'I am seven.'], frq: 'Voici un gâteau pour toi.', fr: '«\u00a0Voici un gâteau pour toi. — Merci\u00a0!\u00a0»' }];
  var VEUTDIRE = { 'Goodbye!': 'Au revoir\u00a0!', 'Good night!': 'Bonne nuit\u00a0!', 'Good morning!': 'Bonjour\u00a0!', 'I am seven.': 'J’ai sept ans.', 'My name is Kiko.': 'Je m’appelle Kiko.', 'It is a hat.': 'C’est un chapeau.',
    'I am fine, thank you.': 'Je vais bien, merci.', 'I like apples.': 'J’aime les pommes.', 'It is sunny.': 'Il y a du soleil.' };
  F.dialogue = function (i, mot, pool, k) {
    if (!k) F.dialogue.ordre = i === 0 ? melange([0, 1]) : melange([2, 3, 4, 5]);
    var d = DIALOGUES[F.dialogue.ordre[k % F.dialogue.ordre.length]];
    return { t: 'choix', long: true, mot: null, bon: 'a', stim: '<p class="replique" lang="en">' + d.q + '</p>', consigne: 'Kiko te parle. Que lui réponds-tu\u00a0?', dire: function () { return [EN(d.q)]; },
      opts: melange([{ k: 'a', h: etiquette(d.r) }].concat(d.x.map(function (x, j) { return { k: 'bc'.charAt(j), h: etiquette(x), texte: '«\u00a0<b lang="en">' + x + '</b>\u00a0» veut dire\u00a0: «\u00a0' + VEUTDIRE[x] + '\u00a0»' }; }))),
      secours: function () { return '<span class="fr">Kiko dit\u00a0: «\u00a0' + d.frq + '\u00a0»</span>'; },
      apres: function () { return '<span class="en phrase" lang="en">' + d.q + ' — ' + d.r + '</span><span class="fr">' + d.fr + '</span>'; }, apresDire: function () { return [EN(d.r)]; },
      retiens: '<b lang="en">' + d.q + ' — ' + d.r + '</b> ' + d.fr };
  };

  var C4 = [{ n: 4, choix: 3, tours: 5, paires: 2 }, { n: 5, choix: 3, tours: 6, paires: 3 }, { n: 5, choix: 3, tours: 6, paires: 3 }, { n: 5, choix: 3, tours: 6, paires: 3 },
    { n: 6, choix: 3, tours: 7, paires: 4 }, { n: 6, choix: 4, tours: 7, paires: 4 }, { n: 6, choix: 4, tours: 8, paires: 4 }, { n: 6, choix: 4, tours: 8, paires: 5 }];
  var P7 = [
    [['lire', 3], ['ecoute', 3], ['ecris', 2], ['phrase', 2], ['dialogue', 1]],
    [['lire', 3], ['ecoute', 2], ['ecris', 3], ['consigne', 2], ['phrase', 2]],
    [['nombre', 8], ['ecris', 3]],
    [['lire', 2], ['ecoute', 3], ['ecris', 3], ['phrase', 3]],
    [['ecoute', 3], ['ecris', 3], ['combien', 3], ['phrase', 2]],
    [['lire', 2], ['ecoute', 2], ['ecris', 3], ['combien', 2], ['phrase', 3]],
    [['lire', 2], ['ecoute', 2], ['ecris', 3], ['consigne', 3], ['phrase', 2]],
    [['ecoute', 3], ['ecris', 3], ['consigne', 3], ['dialogue', 3], ['phrase', 2]]];
  function prepare(i) {
    if (age === '9') return prepare9(i);
    var lieu = LIEUX[i], pool = [], T = [], ms, c, file, cur = 0, k, vieux, encore = '';
    function vus(l) { return l.every(function (id) { var f = etat.mots[age][id]; return f && f.v; }); }
    lieu.themes.forEach(function (t) { pool = pool.concat(TH[t]); });
    if (age === '3') {                         // trois mots, trois questions, deux images : la première image qui trompe vient d'ailleurs
      pool = lieu.id === 'ecole' ? TH.nombres.slice(0, 3) : TH[lieu.themes[0]]; ms = tire(pool, 3); if (lieu.id === 'ecole') ms.sort(function (a, b) { return M[a].n - M[b].n; });
      T.push({ t: 'decouvre', mots: ms }); vieux = TH[lieu.id === 'zoo' ? 'nourriture' : 'zoo'];
      melange(ms).forEach(function (id, j, l) { T.push(toucheMini(id, j ? l[j - 1] : unParmi(vieux))); });
    } else if (age === '4') {
      c = C4[i];
      if (lieu.id === 'ecole') pool = vus(pool.slice(0, 5)) ? pool.slice(0, 10) : pool.slice(0, 5);          // d'abord de 1 à 5, puis jusqu'à 10
      ms = tire(pool, c.n); if (lieu.id === 'ecole') ms.sort(function (a, b) { return M[a].n - M[b].n; });
      T.push({ t: 'decouvre', mots: ms });
      file = melange(ms); for (k = 0; k < c.tours; k++) { if (k && k % file.length === 0) { vieux = file[file.length - 1]; do file = melange(ms); while (file[0] === vieux); } T.push(touche(file[k % file.length], ms, k < 2 ? Math.max(2, c.choix - 1) : c.choix)); }
      if (i >= 4) tire(anciens(i), 2).forEach(function (id) { T.splice(2 + alea(c.tours - 1), 0, touche(id, M[id].theme === 'nombres' ? TH.nombres.slice(0, 10) : TH[M[id].theme], c.choix)); });
      T.push({ t: 'memoire', mots: tire(ms, c.paires) });
    } else {
      if (lieu.id === 'ecole') {               // les nombres s'apprennent dans l'ordre : de 1 à 10, puis de 11 à 20, ensuite un mélange ; on n'interroge que ceux qu'on vient de montrer
        ms = !vus(pool.slice(0, 10)) ? pool.slice(0, 10) : !vus(pool.slice(10)) ? pool.slice(10) : tire(pool, 10).sort(function (a, b) { return M[a].n - M[b].n; });
        if (ms[9] === 'n10') encore = 'Rejoue pour découvrir les nombres de 11 à 20\u00a0!';
      } else ms = tire(pool, Math.min(8, pool.length));
      T.push({ t: 'decouvre', mots: ms });
      file = melange(ms);
      var mot = function (filtre) { var a, id, reste; for (a = 0; a < file.length; a++) { id = file[(cur + a) % file.length]; if (!filtre || filtre(id)) { cur = cur + a + 1; return id; } } reste = melange(pool).filter(filtre); return reste[0] || null; };
      vieux = tire(anciens(i), 2);
      P7[i].forEach(function (q) {
        for (k = 0; k < q[1]; k++) {
          var r = (q[0] === 'ecoute' && k === 0 && vieux.length) ? F.ecoute(i, function () { return vieux.shift(); }, pool) : F[q[0]](i, mot, pool, k);
          if (r) T.push(r);
        }
      });
    }
    return { tours: T, mots: ms, encore: encore };
  }

  // ---------- une escale ----------
  function demarre(i) {
    var lieu = LIEUX[i], p = prepare(i);
    S = { i: i, lieu: lieu, tours: p.tours, mots: p.mots, encore: p.encore, k: 0, err: 0, neuve: !etat.fait[age][lieu.id], rattrapes: 0, dit: {}, notes: 0, justes: 0, fous: 0, retiens: '' };
    ecran('jeu'); document.body.dataset.lieu = lieu.id;
    $('jeu').style.setProperty('--ciel', lieu.ciel); $('jeu').style.setProperty('--sol', lieu.sol);
    $('decor').innerHTML = dessinLieu(lieu.id);
    titre(maj(lieu.nom), lieu.sujet); tour();
  }
  function tour() {
    var R = S.tours[S.k]; R.fautes = 0; actif = null; redire = null; verrouille(450);       // un toucher parti avant la question ne compte pas
    aide(''); $('redire').hidden = false; perles();
    zone.className = 'j-' + R.t; JEUX[R.t](R);
    if (!CALME) { zone.classList.remove('arrive'); void zone.offsetWidth; zone.classList.add('arrive'); }
  }
  function suivant() { if (!S) return; S.k++; if (S.k >= S.tours.length) fin(); else tour(); }

  // L'escale est gagnée quand trois réponses sur cinq au moins sont justes du premier coup, sans taper partout :
  // un enfant qui devine ou qui tape au hasard la rejoue (les mots ratés reviennent plus souvent).
  function fin() {
    var id = S.lieu.id, valide = age === '3' || !S.notes || (S.justes / S.notes >= 0.6 && S.fous <= S.tours.length), etoiles = !valide ? 0 : petit() ? 3 : (S.err <= 1 ? 3 : S.err <= 4 ? 2 : 1), adresse = '', np, h = '', i;
    if (valide) {
      etat.fait[age][id] = Math.max(etat.fait[age][id] || 0, etoiles); garde();
      try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(petit() ? '4' : '7', 'anglais-' + age + '-' + id + '-' + jour()) || ''; } catch (e) { adresse = ''; }
    }
    np = prochain(); dernier = S.i;
    ecran('fin'); titre(valide ? 'Bravo\u00a0!' : 'Presque\u00a0!', maj(S.lieu.nom));
    $('fin').classList.toggle('presque', !valide);
    $('finSur').textContent = valide ? 'Well done!' : 'Try again!';
    $('finTitre').textContent = !valide ? age === '9' ? 'Encore un essai pour bien retenir les phrases.' : 'Encore un essai pour bien retenir les mots.' : np >= LIEUX.length ? 'Tu as fait tout le voyage\u00a0!' : 'Escale réussie\u00a0: ' + S.lieu.nom + '\u00a0!';
    for (i = 0; i < 3; i++) h += '<i class="' + (i < etoiles ? 'ok' : '') + '" style="animation-delay:' + (0.3 + i * 0.25) + 's">' + ETOILE + '</i>';
    $('finEtoiles').innerHTML = h; $('finEtoiles').hidden = !valide;
    $('finMot').textContent = !valide ? (S.fous > S.tours.length ? 'Prends ton temps\u00a0: écoute bien Kiko avant de toucher. ' : '') + (petit() ? 'Touche tes images pour les réécouter, puis rejoue.' : age === '9' ? 'Touche les phrases pour les réécouter, puis rejoue.' : 'Touche les mots pour les réécouter, puis rejoue.')
      : petit() ? 'Touche tes images pour les réécouter.'
      : (etoiles === 3 ? 'Presque sans faute\u00a0: trois étoiles\u00a0!' : etoiles === 2 ? 'Deux étoiles. Rejoue pour en gagner trois\u00a0!' : (age === '9' ? 'Une étoile. Les questions difficiles reviendront\u00a0: rejoue pour t’entraîner\u00a0!' : 'Une étoile. Les mots difficiles reviendront\u00a0: rejoue pour les apprendre\u00a0!')) + (age === '9' ? ' Touche une phrase pour la réécouter.' : ' Touche un mot pour le réécouter.') + (S.encore ? ' ' + S.encore : '');
    $('finPhrase').innerHTML = valide && !petit() && S.retiens ? '<span>À retenir\u00a0:</span> ' + S.retiens : ''; $('finPhrase').hidden = !$('finPhrase').innerHTML;
    $('finMots').innerHTML = age === '9' ? S.lieu.lecon.map(function (q) { return '<button type="button" class="vignette phrase" data-dit="' + q[0] + '" aria-label="' + nb(q[1]) + '"><b lang="en">' + q[0] + '</b></button>'; }).join('') : S.mots.map(function (m) { return '<button type="button" class="vignette" data-id="' + m + '" aria-label="' + M[m].fr + '">' + A.dessin(m) + '<b lang="en">' + M[m].en + '</b>' + (audible() ? '' : '<small>' + M[m].pron + '</small>') + '</button>'; }).join('');
    $('cadeau').hidden = !adresse; if (adresse) $('cadeau').href = adresse;
    $('continuer').textContent = !valide ? 'Revenir à la carte' : np >= LIEUX.length ? 'Revoir la carte' : 'Continuer le voyage';
    $('continuer').className = valide ? 'gros' : 'gros clair'; $('rejouer').className = valide ? 'gros clair' : 'gros';
    h = ''; if (valide && !CALME) for (i = 0; i < 28; i++) h += '<i style="left:' + (2 + alea(96)) + '%;background:' + ['#e8423c', '#ffd23f', '#3f8fe0', '#4fb04a', '#ff7fb6', '#8a4fd0'][i % 6] + ';animation-delay:' + (alea(16) / 10) + 's;animation-duration:' + (2.6 + alea(16) / 10) + 's"></i>';
    $('confettis').innerHTML = h;
    if (valide) { SON.fete(); dis([EN('Well done! Goodbye!')].concat(parle() ? [FR('Bravo\u00a0! Tu as fini l’escale. Touche le gros bouton pour continuer le voyage.')] : [])); }
    else { SON.carte(); dis([EN('Try again!')].concat(parle() ? [FR('Presque\u00a0! ' + (age === '9' ? 'Réécoute les phrases' : 'Réécoute les mots') + ', puis rejoue.')] : [])); }
    // « Vas-y, écris ! » : de temps en temps, un bouton que l’enfant touche s’il en a envie (../ecriture/ecriture.js)
    if (window.Ecriture) Ecriture.invite($('continuer').parentNode, valide && { langue: 'en', petit: petit(), mots: age === '9' ? S.lieu.lecon.map(function (q) { return { mot: q[0], sens: q[1] }; }) : S.mots.filter(function (m) { return M[m]; }).map(function (m) { return { mot: M[m].en, sens: M[m].fr, image: A.dessin(m) }; }) });
  }
  $('finMots').addEventListener('click', function (e) { var b = e.target.closest('.vignette'); if (!b) return; audio(); SON.carte(); dis([EN(b.dataset.dit || M[b.dataset.id].en)]); [].forEach.call($('finMots').children, function (x) { x.classList.toggle('lu', x === b); }); });
  $('continuer').addEventListener('click', function () { if (tropTot()) return; audio(); SON.clic(); recule('jeu', carte); });
  $('rejouer').addEventListener('click', function () { if (tropTot()) return; audio(); SON.clic(); demarre(S.i); });

  // ---------- départ ----------
  var attente = null;
  window.addEventListener('resize', function () { clearTimeout(attente); attente = setTimeout(function () { var e = document.body.dataset.ecran; if (e === 'jeu') ajuste(); else if (e === 'carte' && !enVol) dessinePlan(); }, 120); });
  if (window.ResizeObserver) new ResizeObserver(function () { if (document.body.dataset.ecran === 'jeu') ajuste(); }).observe(zone);   // la bulle grandit quand l'aide s'affiche : les cartes se resserrent
  window.addEventListener('pagehide', function () { if (synth) try { synth.cancel(); } catch (e) { } });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (synth) try { synth.cancel(); } catch (e) { } if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  if (synth) { choisirVoix(); try { if (synth.addEventListener) synth.addEventListener('voiceschanged', choisirVoix); else synth.onvoiceschanged = choisirVoix; } catch (e) { } }
  setTimeout(function () { voixSures = true; majVoix(); }, synth ? 1500 : 0);          // toujours aucune voix : on le dit
  window.VoyageBallon = { tour: function () { return S && S.tours[S.k]; }, etat: function () { return etat; } };
  majSon(); accueil();
  var st0 = etape();                 // page rechargée en cours de voyage
  if (st0) { reprend(st0); if (st0.voyage === 'jeu') try { history.back(); } catch (e) { } }
})();
