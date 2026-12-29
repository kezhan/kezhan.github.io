// Le tour de France des explorateurs : le moteur du jeu.
// Une étape est gagnée quand chaque question a été réussie du premier coup ; une question ratée déclenche une aide
// qui explique, puis revient plus tard. Rien ne tourne en boucle : les animations sont courtes et s'arrêtent seules.
(function () {
  'use strict';
  var D = window.DONNEES, M = window.MISSIONS, R = M.REPERES, EAUX = window.RIVIERES, G = window.Geo.creer(D, R, EAUX), Des = window.Dessins;
  var LG = window.Langues && Langues.active ? Langues.langue : 'fr';
  // un nom écrit sur deux lignes de la carte : traduit entier, puis recoupé (« mer / du Nord », « North / Sea »)
  function surDeux(l) { if (LG === 'fr') return l; var m = Langues.t(l.filter(Boolean).join(' ')).split(' '); return m.length < 2 ? [m[0], ''] : [m.slice(0, -1).join(' '), m[m.length - 1]]; }
  function $(id) { return document.getElementById(id); }
  var typo = M.typo;                   // espaces insécables de la typographie française, pour les textes écrits ici
  var calme = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var NS = 'http://www.w3.org/2000/svg';

  // ---------- mémoire ----------
  // Ce qu'on relit est recopié champ par champ : une sauvegarde abîmée (mauvais JSON, mauvais types) ne casse rien,
  // on ne garde que les étapes qui existent vraiment.
  var CLE = 'france-progres', SERIES = ['3', '4', '7', '9'], mem = { son: true, 3: {}, 4: {}, 7: {}, 9: {}, paquets: {} };
  function objet(o) { return !!o && typeof o === 'object' && !Array.isArray(o); }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (objet(lu)) {
      mem.son = lu.son !== false;
      SERIES.forEach(function (s) { if (objet(lu[s])) M[s].forEach(function (m) { if (lu[s][m.id]) mem[s][m.id] = 1; }); });
      if (objet(lu.paquets)) mem.paquets = lu.paquets;
    }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  // ---------- le niveau du joueur ----------
  // Avec un joueur, le jeu suit son niveau (joueurs/joueurs.js, « le niveau »). etat.serie dit quelles étapes on joue : '3' (toutes premières), '4', '7' ou '9' (grands) ;
  // etat.age ne dit plus que la présentation : '4' (tout est dit, grandes images) ou '7' (on lit). Sans joueur, rien ne change : deux séries, dans l'ordre.
  var J = window.Joueurs, AGES = { 3: [3, 3, 3, 3, 3, 3], 4: [4, 4, 4, 4.3, 4.6, 5, 5.3, 5.6], 7: [6.4, 6.6, 6.9, 7.1, 7.3, 7.5, 7.8, 8, 8.2, 8.4, 8.6], 9: [9, 9.2, 9.5, 9.8, 10.2, 10.5, 10.8, 11, 11.3, 11.6, 12] };
  function joueur() { try { return J && J.difficulte && J.actif() || null; } catch (e) { return null; } }
  function finie(s) { return M[s].every(function (m) { return mem[s][m.id]; }); }
  function commencee(s) { return Object.keys(mem[s]).length > 0; }
  function grandsOuverts() { return !!joueur() && (J.difficulte() >= 8.8 || commencee('9') || finie('7')); }
  function petitsOuverts() { return !!joueur() && (J.difficulte() < 4 || commencee('3')); }
  function choisirSerie(porte) {
    if (porte === '4') return joueur() && J.difficulte() < 4 && !finie('3') ? '3' : '4';
    return grandsOuverts() ? '9' : '7';
  }
  // La première étape qui convient. Les deux moitiés d'une même entrée (3 et 4, 7 et 9) sont comptées ensemble : le site ne garde qu'un nombre d'étapes ouvertes par entrée.
  function avance() {
    if (!joueur()) return 0;
    var s = etat.serie, bas = s === '3' || s === '4' ? '3' : '7', haut = bas === '3' ? '4' : '9', n = J.avance(AGES[bas].concat(AGES[haut])), k = AGES[bas].length;
    return s === bas ? Math.min(n, k - 1) : Math.max(0, n - k);
  }
  // Un enfant de moins de 6 ans peut avoir un niveau élevé sans savoir lire : tout lui est lu, réponses et tableaux compris.
  function neLitPas() { var j = joueur(); return etat.age === '4' || !!j && J.age(j) < 6; }
  // Une question d'une étape nouvelle compte une seule fois : juste ou non au premier essai. Ce qui est déjà réussi ne compte plus.
  var comptees = {};
  function compter(q, juste) {
    var c = etat.serie + etat.m.id + q.id; if (!joueur() || etat.dejaFaite || etat.vues[q.id] || comptees[c]) return;
    etat.vues[q.id] = 1; if (juste) comptees[c] = 1; J.resultat(juste);
  }

  // ---------- sons (WebAudio) ----------
  var ac = null;
  function audio() {
    if (!mem.son) return null;
    try { if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; ac = new A(); } if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol, f2) {
    var a = audio(); if (!a) return;
    try {
      var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* pas de son */ }
  }
  var son = {
    clic: function () { note(520, 0, 0.08, 'triangle', 0.1); },
    juste: function () { note(660, 0, 0.14, 'triangle'); note(880, 0.11, 0.16, 'triangle'); note(1320, 0.22, 0.26, 'sine', 0.12); },
    oui: function () { note(660, 0, 0.12, 'triangle', 0.1); note(784, 0.1, 0.18, 'triangle', 0.1); },
    aide: function () { note(392, 0, 0.18, 'sine', 0.12); note(330, 0.16, 0.26, 'sine', 0.12); },
    vol: function () { note(300, 0, 0.9, 'sine', 0.07, 700); },
    bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.3, 'triangle', 0.14); }); note(1568, 0.6, 0.5, 'sine', 0.1); }
  };

  // ---------- voix ----------
  var voix = null, PAYS_VOIX = LG === 'en' ? /^en[-_]GB/i : /^fr[-_]FR/i;
  function choisirVoix() {
    try { var v = window.speechSynthesis.getVoices().filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === LG; }); voix = v.filter(function (x) { return PAYS_VOIX.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; }
  }
  function parle() { return !!(mem.son && window.speechSynthesis && window.SpeechSynthesisUtterance); }
  // On sait quand la voix a fini (ou n'a rien dit du tout : pas de voix installée) : la suite n'attend pas pour rien.
  var parole = { u: null, finie: true, duree: 0, suite: null };
  function dire(texte, enSuite) {
    if (!enSuite) { etat.lecture++; Array.prototype.forEach.call(document.querySelectorAll('#choix .lu'), function (b) { b.classList.remove('lu'); }); }
    if (!parle() || !texte) return;
    try {
      window.speechSynthesis.cancel();
      var u = parole.u = nouvelleParole(texte), debut = maintenant();
      parole.finie = false; parole.suite = null;
      u.onend = u.onerror = function () { if (parole.u !== u) return; parole.finie = true; parole.duree = maintenant() - debut; var f = parole.suite; parole.suite = null; if (f) f(); };
      window.speechSynthesis.speak(u);
    } catch (e) { parole.u = null; parole.finie = true; parole.duree = 0; }
  }
  // Lance f quand la voix a fini de parler, et au plus tard dans « max » ms ; « muet » : le délai quand rien n'a été dit.
  function apresParole(f, max, muet) {
    if (!parle()) return plusTard(f, muet);
    if (parole.finie) return plusTard(f, parole.duree < 400 ? muet : 700);
    var t = plusTard(function () { parole.suite = null; f(); }, max);
    parole.suite = function () { clearTimeout(t); minuteries = minuteries.filter(function (x) { return x !== t; }); plusTard(f, parole.duree < 400 ? muet : 700); };
  }
  // ce que la voix lirait mal : 1 000 en deux nombres, les unités, les signes, les coordonnées
  function oral(t) {
    if (LG !== 'fr') return t;      // dans une autre langue, son fichier de textes sait dire les unités et les signes (lire)
    return t.replace(/(\d)[\u202f\u00a0 ](\d{3})(?!\d)/g, '$1$2').replace(/−\s?(\d+) °C/g, 'moins $1 degrés').replace(/ °C/g, ' degrés').replace(/(\d+)° N\b/g, '$1 degrés nord').replace(/(\d+)° O\b/g, '$1 degrés ouest').replace(/(\d+)° E\b/g, '$1 degrés est').replace(/(\d)°/g, '$1 degrés')
      .replace(/ (?:par )?km²/g, function (m) { return m.replace('km²', 'kilomètres carrés'); }).replace(/(\d)[\u00a0 ]km\b/g, '$1 kilomètres').replace(/(\d)[\u00a0 ]mm\b/g, '$1 millimètres').replace(/(\d)[\u00a0 ]cm\b/g, '$1 centimètres').replace(/(\d)[\u00a0 ]m(?![\wÀ-ÿ])/g, '$1 mètres').replace(/(\d)[\u00a0 ]h(?![\wÀ-ÿ])/g, '$1 heures')
      .replace(/ − /g, ' moins ').replace(/ \+ /g, ' plus ').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/ = /g, ' égale ');
  }
  function nouvelleParole(texte) {
    var u = new window.SpeechSynthesisUtterance(oral(texte).replace(/[…\u202f\u00a0«»]/g, ' ')); u.lang = 'fr-FR'; /* toujours : joueurs/langues.js traduit la phrase et prend la voix de la langue */ if (voix) u.voice = voix; u.rate = 0.92; return u;
  }
  function taire() { parole.u = null; parole.suite = null; parole.finie = true; try { if (window.speechSynthesis) window.speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  // ---------- minuteries : tout s'annule quand on quitte une étape ----------
  var minuteries = [], images = [];
  function plusTard(f, ms) { var t = setTimeout(function () { minuteries = minuteries.filter(function (x) { return x !== t; }); f(); }, ms); minuteries.push(t); return t; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; images.forEach(cancelAnimationFrame); images = []; taire(); }

  // ---------- doigts pressés ----------
  // Un double toucher ne doit pas répondre à la question qui vient d'arriver, ni ouvrir ce qui apparaît sous le doigt :
  // après chaque changement d'écran ou de question, les touchers sont ignorés un court instant.
  var gel = 0;
  function maintenant() { return window.performance && performance.now ? performance.now() : Date.now(); }
  function geler(ms) { gel = Math.max(gel, maintenant() + ms); }
  // (pas la barre du haut : le retour, le carnet, le son et « écouter » répondent toujours)
  document.addEventListener('click', function (e) { if (maintenant() < gel && !(e.target.closest && e.target.closest('#barre'))) { e.stopPropagation(); e.preventDefault(); } }, true);
  // deux doigts sur l'écran : ni zoom ni pincement (la page resterait agrandie, et l'enfant coincé)
  document.addEventListener('touchmove', function (e) { if (e.touches && e.touches.length > 1 && e.cancelable) e.preventDefault(); }, { passive: false });
  ['gesturestart', 'gesturechange'].forEach(function (n) { document.addEventListener(n, function (e) { e.preventDefault(); }); });

  // ---------- navigateurs sans unités cqw / cqh (Safari avant 16, Chrome avant 105) ----------
  // La feuille de style taille le cadre de la carte d'après sa boîte (container queries). Sans elles, on fait le même
  // calcul ici, à chaque fois que la place change : la carte garde ses proportions et remplit sa boîte.
  var sansCq = !(window.CSS && CSS.supports && CSS.supports('width', '1cqw') && CSS.supports('aspect-ratio', '1'));
  function recadrer() {
    if (!sansCq) return;
    recadrerVrai(); if (typeof grossir === 'function') grossir();
  }
  function recadrerVrai() {
    Array.prototype.forEach.call(document.querySelectorAll('.boite'), function (b) {
      var c = b.firstElementChild; if (!c || !b.getClientRects().length) return;
      c.style.width = '0px'; c.style.height = '0px';                    // la boîte reprend sa taille propre avant d'être mesurée
      var W = b.clientWidth, H = b.clientHeight, r = parseFloat(c.style.getPropertyValue('--ratio')) || 1.096, w = Math.max(0, Math.min(W, H * r));
      c.style.width = w + 'px'; c.style.height = (w / r) + 'px';
    });
  }
  window.addEventListener('resize', function () { if (!sansCq && document.body.dataset.ecran === 'jeu') grossir(); });
  if (sansCq) {
    document.documentElement.className += ' sans-cq';
    window.addEventListener('resize', recadrer); window.addEventListener('orientationchange', function () { setTimeout(recadrer, 300); });
    if (document.fonts && document.fonts.ready && document.fonts.ready.then) document.fonts.ready.then(recadrer);
    window.addEventListener('load', recadrer);
  }

  // =====================================================================
  //  La carte
  // =====================================================================
  function chemin(o) { var s = 'M' + o[0] + ' ' + o[1]; for (var i = 2; i < o.length; i += 2) s += 'L' + o[i] + ' ' + o[i + 1]; return s + 'Z'; }
  function ligne(o) { var s = 'M' + o[0] + ' ' + o[1]; for (var i = 2; i < o.length; i += 2) s += 'L' + o[i] + ' ' + o[i + 1]; return s; }
  function ech(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  var TEINTE = { hdf: 'a', nor: 'b', idf: 'c', ges: 'd', bre: 'c', pdl: 'a', cvl: 'd', bfc: 'b', naq: 'c', ara: 'a', occ: 'b', paca: 'd', cor: 'e' };
  var COUPE = { paca: ['Provence-Alpes-', 'Côte d’Azur'], ara: ['Auvergne-', 'Rhône-Alpes'], bfc: ['Bourgogne-', 'Franche-Comté'], naq: ['Nouvelle-', 'Aquitaine'], cvl: ['Centre-', 'Val de Loire'], pdl: ['Pays de', 'la Loire'], hdf: ['Hauts-de-', 'France'], idf: ['Île-de-', 'France'] };
  var NOM_PAYS = { esp: [42.0, -3.3], ita: [45.1, 8.7], che: [46.85, 8.2], deu: [50.3, 8.7], bel: [50.6, 4.7], gbr: [51.2, -1.6], lux: [49.78, 6.12], and: [42.33, 1.6], mco: [43.55, 7.75] };
  var COTE_VILLE = { marseille: 'b', clermont: 'b', brest: 'b', nice: 'h', strasbourg: 'h', lille: 'h', ajaccio: 'b' };
  var NOM_FLEUVE = { seine: [48.35, 3.75, 'la Seine'], loire: [47.62, 0.1, 'la Loire'], garonne: [44.2, 0.95, 'la Garonne'], rhone: [44.5, 5.25, 'le Rhône'],
    rhin: [48.95, 8.35, 'le Rhin'], marne: [49.12, 4.25, 'la Marne'], saone: [46.75, 5.45, 'la Saône'], allier: [46.2, 2.75, 'l’Allier'], dordogne: [45.05, 0.75, 'la Dordogne'], durance: [43.95, 6.35, 'la Durance'], tarn: [43.72, 2.35, 'le Tarn'] };
  var NOM_MASSIF = { alpes: [44.95, 7.25, 'Alpes'], pyrenees: [42.45, 0.3, 'Pyrénées'], central: [44.85, 2.8, 'Massif central'], vosges: [48.35, 6.5, 'Vosges'], jura: [46.75, 5.6, 'Jura'] };
  var COTE_LIEU = { eiffel: 'h', bretzel: 'h', camembert: 'h', msm: 'g', carnac: 'b', chambord: 'b', gard: 'b', blanc: 'b', pilat: 'd' };

  var toutesEaux = D.fleuves.concat(EAUX);

  function mont(m, id) {
    var x = m[0], y = m[1], s = m[2] * (id === 'vosges' || id === 'jura' ? 15 : 20);
    if (id === 'alpes' || id === 'pyrenees') {
      return '<path d="M' + (x - s) + ' ' + (y + s * 0.6) + 'L' + x + ' ' + (y - s) + 'L' + (x + s) + ' ' + (y + s * 0.6) + 'Z" class="roc"/>' +
        '<path d="M' + x + ' ' + (y - s) + 'L' + (x + s) + ' ' + (y + s * 0.6) + 'L' + (x + s * 0.15) + ' ' + (y + s * 0.6) + 'Z" class="rocOmbre"/>' +
        '<path d="M' + x + ' ' + (y - s) + 'L' + (x - s * 0.42) + ' ' + (y - s * 0.33) + 'L' + (x - s * 0.12) + ' ' + (y - s * 0.2) + 'L' + (x + s * 0.1) + ' ' + (y - s * 0.4) + 'L' + (x + s * 0.4) + ' ' + (y - s * 0.36) + 'Z" class="neige"/>';
    }
    if (id === 'central') {
      return '<path d="M' + (x - s) + ' ' + (y + s * 0.5) + 'Q' + (x - s * 0.45) + ' ' + (y - s * 0.7) + ' ' + (x - s * 0.25) + ' ' + (y - s * 0.6) + 'Q' + x + ' ' + (y - s * 0.4) + ' ' + (x + s * 0.25) + ' ' + (y - s * 0.6) + 'Q' + (x + s * 0.45) + ' ' + (y - s * 0.7) + ' ' + (x + s) + ' ' + (y + s * 0.5) + 'Z" class="puy"/>';
    }
    return '<path d="M' + (x - s) + ' ' + (y + s * 0.5) + 'Q' + x + ' ' + (y - s * 1.3) + ' ' + (x + s) + ' ' + (y + s * 0.5) + 'Z" class="ballonMont"/>';
  }
  function nom(x, y, lignes, classe, de, ancre) {
    var h = classe.indexOf('n-pays') > -1 ? 30 : 26, y0 = y - (lignes.length - 1) * h / 2, t = '';
    lignes.forEach(function (l, i) { t += '<tspan x="' + x + '" y="' + (y0 + i * h) + '">' + ech(l) + '</tspan>'; });
    return '<text class="nom ' + classe + '"' + (de ? ' data-de="' + de + '"' : '') + (LG !== 'fr' && classe.indexOf('n-mers') > -1 ? ' translate="no"' : '') + ' text-anchor="' + (ancre || 'middle') + '">' + t + '</text>';
  }
  // Sur un petit écran, la carte rétrécit : les points des villes, les épingles et les embouchures grossissent d'autant
  // (--gros, de 1 à 1,7) pour rester bien visibles ; les noms s'écartent du même pas.
  var gros = 1;
  function grossir() { var w = $('cadre').clientWidth; if (w) { gros = Math.max(1, Math.min(1.7, 600 / w)); svg.style.setProperty('--gros', gros.toFixed(3)); } }
  function rayonVille() { return (etat.age === '4' ? 22 : 15) * gros; }
  function nomVille(v, garde) {
    var c = COTE_VILLE[v.id] || 'd', x = v.x, y = v.y + 9, a = 'start', r = rayonVille();
    if (c === 'd') x += r + 7; else { a = 'middle'; y = c === 'b' ? v.y + r + 29 : v.y - r - 9; }
    return nom(x, y, [v.nom], 'n-villes' + (garde ? ' garde' : ''), 'ville:' + v.id, a);
  }
  // les rayons sont écrits dans le dessin (et non en CSS : d'anciens Safari ignorent la propriété « r ») ; plus gros pour les 4 ans
  function marqueVille(v) { var g = etat.age === '4'; return '<g class="ville" data-id="ville:' + v.id + '" transform="translate(' + v.x + ' ' + v.y + ')"><g class="gros"><circle r="' + (g ? 22 : 15) + '"/><circle r="' + (g ? 7 : 5) + '" class="coeur"/></g></g>'; }

  // Le fond de la carte. « vagues » : l'identifiant du motif des vagues, différent pour la carte de l'accueil
  // (deux motifs du même nom, et c'est celui de la carte cachée qui serait pris : plus de vagues en jeu).
  function carteFrance(c, vagues) {
    c = c || {}; vagues = vagues || 'vagues';
    var garde = c.garde || {}, noms = c.noms || {}, h = '', n = '';
    h += '<defs><pattern id="' + vagues + '" width="64" height="36" patternUnits="userSpaceOnUse"><path d="M4 12q7-7 14 0t14 0M36 30q7-7 14 0t14 0" fill="none" stroke="#fff" stroke-opacity=".5" stroke-width="2.6" stroke-linecap="round"/></pattern></defs>';
    h += '<rect class="mer" data-id="zone:mer" width="' + D.vue[0] + '" height="' + D.vue[1] + '"/><rect class="houle" width="' + D.vue[0] + '" height="' + D.vue[1] + '" fill="url(#' + vagues + ')"/>';
    h += '<g class="lesPays">' + D.pays.map(function (p) { return '<path class="pay" data-id="pays:' + p.id + '" d="' + p.polys.map(chemin).join('') + '"/>'; }).join('') + '</g>';
    var tout = D.regions.map(function (r) { return r.polys.map(chemin).join(''); }).join('');
    h += '<path class="rivage" d="' + tout + '"/>';
    h += '<g class="lesRegions' + (c.regions ? ' couleurs' : '') + '">' + D.regions.map(function (r) { return '<path class="reg t-' + TEINTE[r.id] + '" data-id="region:' + r.id + '" d="' + r.polys.map(chemin).join('') + '"/>'; }).join('') + '</g>';
    if (c.massifs) h += '<g class="lesMassifs">' + D.massifs.map(function (m) { return '<g class="massif m-' + m.id + '" data-id="massif:' + m.id + '"><path class="socle" d="' + chemin(m.poly) + '"/>' + m.monts.map(function (q) { return mont(q, m.id); }).join('') + '</g>'; }).join('') + '</g>';
    if (c.fleuves) h += '<g class="lesFleuves">' + toutesEaux.filter(function (f) { return c.fleuves.indexOf(f.id) > -1; }).map(function (f) { return '<g class="fleuve" data-id="fleuve:' + f.id + '"><path class="lit" d="' + ligne(f.pts) + '"/><path class="eau" d="' + ligne(f.pts) + '"/></g>'; }).join('') + '</g>';
    if (c.decor) {
      h += '<g class="decor">';
      R.decor.arbres.forEach(function (p, i) { var x = G.X(p[1]), y = G.Y(p[0]); h += i % 3 === 2 ? '<path d="M' + (x - 12) + ' ' + (y + 12) + 'L' + x + ' ' + (y - 20) + 'L' + (x + 12) + ' ' + (y + 12) + 'Z" class="sapin"/>' : '<path d="M' + x + ' ' + (y + 14) + 'v-10" class="tronc"/><circle cx="' + x + '" cy="' + (y - 4) + '" r="12" class="feuille"/>'; });
      R.decor.voiliers.forEach(function (p) { var x = G.X(p[1]), y = G.Y(p[0]); h += '<g transform="translate(' + (x - 22) + ' ' + (y - 24) + ') scale(.4)">' + Des.g('bateau') + '</g>'; });
      R.decor.poissons.forEach(function (p) { var x = G.X(p[1]), y = G.Y(p[0]); h += '<g transform="translate(' + (x - 18) + ' ' + (y - 18) + ') scale(.3)">' + Des.g('poisson') + '</g>'; });
      h += '</g>';
    }
    if (c.rose) {
      var rx = G.X(-4.5), ry = G.Y(44.4);
      h += '<g class="rose" transform="translate(' + rx + ' ' + ry + ')"><g transform="translate(-78 -78) scale(1.3)">' + Des.g('rose') + '</g>' +
        '<text y="-84">N</text><text y="112">S</text><text x="98" y="12">E</text><text x="-98" y="12">O</text></g>';
    }
    if (c.echelle) {                   // 200 km : 1° de latitude fait 111,2 km et 100 unités de la carte
      var ex = 60, ey = 1010, el200 = 200 / 111.2 * D.proj.k;
      h += '<g class="echelle"><rect x="' + (ex - 30) + '" y="' + (ey - 58) + '" width="' + (el200 + 84).toFixed(0) + '" height="96" rx="18"/><path d="M' + ex + ' ' + ey + 'h' + el200.toFixed(1) + 'M' + ex + ' ' + (ey - 13) + 'v26M' + (ex + el200 / 2).toFixed(1) + ' ' + (ey - 9) + 'v18M' + (ex + el200).toFixed(1) + ' ' + (ey - 13) + 'v26"/><text x="' + ex + '" y="' + (ey - 22) + '">0</text><text x="' + (ex + el200).toFixed(1) + '" y="' + (ey - 22) + '">200 km</text></g>';
    }
    if (c.grille) {                    // les lignes de latitude et de longitude, chiffrées au bord de la carte
      h += '<g class="grille">';
      for (var gl = 42; gl <= 51; gl++) h += '<path class="' + (gl % 2 ? 'fine' : '') + '" d="M0 ' + G.Y(gl) + 'H' + D.vue[0] + '"/>' + (gl % 2 ? '' : '<text x="12" y="' + (G.Y(gl) - 8) + '">' + gl + '° N</text>');
      for (var gm = -6; gm <= 10; gm++) h += '<path class="' + (gm === 0 ? 'zero' : gm % 2 ? 'fine' : '') + '" d="M' + G.X(gm).toFixed(1) + ' 0V' + D.vue[1] + '"/>' + (gm % 2 || gm === -6 ? '' : '<text text-anchor="middle" x="' + Math.min(D.vue[0] - 34, G.X(gm)).toFixed(1) + '" y="' + (D.vue[1] - 14) + '">' + (gm === 0 ? '0°' : Math.abs(gm) + '° ' + (gm < 0 ? (LG === 'en' ? 'W' : 'O') : 'E')) + '</text>');
      h += '</g>';
    }
    if (c.bouches) h += '<g class="lesBouches">' + Object.keys(R.bouches).map(function (k) { var b = R.bouches[k]; return '<g class="bouche" data-id="bouche:' + k + '" transform="translate(' + b.x + ' ' + b.y + ')"><g class="gros"><circle r="24"/><path d="M-13 2q6.500-7 13 0t13 0"/></g></g>'; }).join('') + '</g>';
    h += '<g id="lesVilles"></g>';
    if (c.lieux) h += '<g class="lesLieux">' + c.lieux.map(function (k) { var l = R.lieux[k]; return '<g class="lieu" data-id="lieu:' + k + '" transform="translate(' + l.x + ' ' + l.y + ')"><g class="gros"><path d="M0 0C-16 -22 -20 -30 -20 -40a20 20 0 0 1 40 0c0 10-4 18-20 40z"/><circle cy="-40" r="8"/></g></g>'; }).join('') + '</g>';
    // les noms : cachés pendant les questions, sauf ceux que l'étape garde (classe « garde »)
    D.pays.forEach(function (p) { var q = NOM_PAYS[p.id]; if (q) n += nom(G.X(q[1]), G.Y(q[0]), [p.nom], 'n-pays' + (p.id === 'lux' || p.id === 'and' || p.id === 'mco' ? ' petit' : '') + (noms.pays ? '' : ' jamais') + (garde.pays ? ' garde' : ''), 'pays:' + p.id); });
    Object.keys(R.mers).forEach(function (k) { var m = R.mers[k]; n += nom(m.x, m.y + (LG !== 'fr' && k === 'mediterranee' ? 26 : 0), surDeux(m.mot), 'n-mers' + (noms.mers ? '' : ' jamais') + (garde.mers ? ' garde' : ''), 'mer:' + k); });
    n += nom(G.X(2.45), G.Y(51.33), surDeux(['mer', 'du Nord']), 'n-mers menue' + (noms.mers ? '' : ' jamais') + (garde.mers ? ' garde' : ''), 'mer:nord');
    D.regions.forEach(function (r) { n += nom(r.centre[0], r.centre[1] + 8, COUPE[r.id] || [r.nom], 'n-regions' + (noms.regions ? '' : ' jamais'), 'region:' + r.id); });
    if (c.massifs) D.massifs.forEach(function (m) { var q = NOM_MASSIF[m.id]; n += nom(G.X(q[1]), G.Y(q[0]), [q[2]], 'n-massifs' + (noms.massifs ? '' : ' jamais'), 'massif:' + m.id); });
    if (c.fleuves) toutesEaux.forEach(function (f) { if (c.fleuves.indexOf(f.id) < 0) return; var q = NOM_FLEUVE[f.id]; n += nom(G.X(q[1]), G.Y(q[0]), [q[2]], 'n-fleuves' + (noms.fleuves ? '' : ' jamais'), 'fleuve:' + f.id); });
    if (c.lieux) c.lieux.forEach(function (k) {
      var l = R.lieux[k], co = COTE_LIEU[k], x = l.x, y = l.y - 60 * gros - 10, a = 'middle';
      if (co === 'b') y = l.y + 30; else if (co === 'd') { x = l.x + 26 * gros; y = l.y - 30 * gros; a = 'start'; } else if (co === 'g') { x = l.x - 26 * gros; y = l.y - 30 * gros; a = 'end'; }
      n += nom(x, y, [l.nom], 'n-lieux', 'lieu:' + k, a);
    });
    return h + '<g id="lesNoms">' + n + '</g><g id="nomsVilles"></g>';
  }
  // Ce qui bouge (ballon, petit bateau, jetons, halos, éclats) est dessiné à part, dans #dessus, posé sur la carte :
  // une animation ne fait repeindre que ce calque léger, jamais le fond avec ses côtes et ses centaines de sommets.
  function calqueMobile() { return '<g id="jetons"></g><g id="ballon" hidden><g transform="translate(-45 -112) scale(.75)">' + Des.g('ballon') + '</g></g><g id="effets"></g>'; }

  var COUL_OM = { guadeloupe: '#ff6b5a', martinique: '#f0a81e', guyane: '#2fa888', mayotte: '#a06fd6', reunion: '#2e9dbd' };
  var BULLE_OM = { guadeloupe: [-44, -44], martinique: [56, -18], guyane: [52, 34], mayotte: [-40, -44], reunion: [42, 34] };
  function carteMonde(c) {
    var W = D.monde, P = W.proj, h = '';
    function x(lon) { return (lon - P.ouest) * P.k; } function y(lat) { return (P.nord - lat) * P.k; }
    h += '<defs><pattern id="vagues" width="64" height="36" patternUnits="userSpaceOnUse"><path d="M4 12q7-7 14 0t14 0M36 30q7-7 14 0t14 0" fill="none" stroke="#fff" stroke-opacity=".45" stroke-width="2.2" stroke-linecap="round"/></pattern></defs>';
    h += '<rect class="mer" width="' + W.vue[0] + '" height="' + W.vue[1] + '"/><rect class="houle" width="' + W.vue[0] + '" height="' + W.vue[1] + '" fill="url(#vagues)"/>';
    h += '<path class="terre" d="' + W.terres.map(chemin).join('') + '"/><path class="metropole" d="' + W.france.map(chemin).join('') + '"/>';
    if (c && c.equateur) h += '<path class="equateur" d="M0 ' + y(0) + 'H' + W.vue[0] + '"/><text class="equateurMot" x="' + (x(-35)) + '" y="' + (y(0) - 8) + '" text-anchor="middle">équateur</text>';
    [['Amérique', 'du Nord', 48, -98, 'start'], ['Amérique', 'du Sud', -12, -57, 'middle'], ['Afrique', '', 12, 20, 'middle'], ['Europe', '', 52, 30, 'middle']].forEach(function (c) { c = surDeux(c.slice(0, 2)).concat(c.slice(2)); h += '<text' + (LG !== 'fr' ? ' translate="no"' : '') + ' class="continent" text-anchor="' + c[4] + '"><tspan x="' + (x(c[3]) + (c[4] === 'start' ? 10 : 0)) + '" y="' + y(c[2]) + '">' + c[0] + '</tspan>' + (c[1] ? '<tspan x="' + (x(c[3]) + (c[4] === 'start' ? 10 : 0)) + '" dy="24">' + c[1] + '</tspan>' : '') + '</text>'; });
    [['océan', 'Atlantique', 30, -42], ['océan', 'Indien', -30, 72]].forEach(function (c) { c = surDeux(c.slice(0, 2)).concat(c.slice(2)); h += '<text' + (LG !== 'fr' ? ' translate="no"' : '') + ' class="ocean" text-anchor="middle"><tspan x="' + x(c[3]) + '" y="' + y(c[2]) + '">' + c[0] + '</tspan><tspan x="' + x(c[3]) + '" dy="24">' + c[1] + '</tspan></text>'; });
    h += '<text class="laFrance" x="' + (x(2) + 34) + '" y="' + (y(47) - 22) + '">France</text><path class="trait" d="M' + (x(2) + 30) + ' ' + (y(47) - 20) + 'L' + (x(2.5) + 4) + ' ' + (y(47) - 4) + '"/>';
    D.outremer.forEach(function (o) {
      var b = BULLE_OM[o.id];
      h += '<g class="om" data-id="om:' + o.id + '"><path class="trait" d="M' + o.x + ' ' + o.y + 'l' + b[0] + ' ' + b[1] + '"/><circle cx="' + o.x + '" cy="' + o.y + '" r="5" fill="' + COUL_OM[o.id] + '"/><circle class="bulle" cx="' + (o.x + b[0]) + '" cy="' + (o.y + b[1]) + '" r="20" fill="' + COUL_OM[o.id] + '"/></g>';
    });
    return h;
  }

  // =====================================================================
  //  État du jeu
  // =====================================================================
  var etat = { age: null, serie: null, pas: 0, debut: 0, vues: {}, dejaFaite: false, lecture: 0, m: null, q: null, phase: 'accueil', file: [], maitrise: {}, premiere: true, carteDe: null, ballon: null };
  var svg = $('carte'), dessus = $('dessus');

  function ecran(nom) {
    document.body.dataset.ecran = nom; geler(350);
    ['accueil', 'carnet', 'jeu'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('bravo').hidden = true; $('voile').hidden = true; $('confettis').innerHTML = '';
    $('versCarnet').hidden = nom !== 'jeu'; $('progres').hidden = nom !== 'jeu'; $('redire').hidden = nom !== 'jeu' && !(nom === 'carnet' && etat.serie && neLitPas()) || !(window.speechSynthesis && window.SpeechSynthesisUtterance);
    recadrer();
  }
  function missions() { return M[etat.serie]; }
  function faite(m) { return !!mem[etat.serie][m.id]; }
  function ouverte() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  // ---------- accueil ----------
  function accueil() {
    toutArreter(); etat.phase = 'accueil'; delete document.body.dataset.age; delete document.body.dataset.serie; ecran('accueil');
    var v = $('vitrine');
    if (!v.firstChild) {
      v.setAttribute('viewBox', '0 0 ' + D.vue[0] + ' ' + D.vue[1]);
      v.innerHTML = carteFrance({ decor: 1, massifs: 1, fleuves: ['seine', 'loire', 'garonne', 'rhone'] }, 'vagues-accueil') + calqueMobile();
      var paris = G.index['ville:paris'], b = v.querySelector('#ballon'); b.removeAttribute('hidden'); b.setAttribute('transform', 'translate(' + paris.x + ' ' + (paris.y - 6) + ') scale(1.5)');
      v.querySelector('#lesVilles').innerHTML = marqueVille(paris);
      Array.prototype.forEach.call(v.querySelectorAll('[id]'), function (e) { if (e.id !== 'vagues-accueil') e.removeAttribute('id'); });
    }
  }
  Array.prototype.forEach.call(document.querySelectorAll('[data-dessin]'), function (e) { e.innerHTML = Des.svg(e.dataset.dessin); });

  // ---------- carnet ----------
  var ditCarnet = '';
  function carnet() {
    toutArreter(); etat.phase = 'carnet'; etat.m = null; document.body.dataset.serie = etat.serie; ecran('carnet');
    var liste = missions(), nb = liste.filter(faite).length, tout = nb === liste.length;
    $('carnetAge').textContent = typo({ 3: 'Les premiers pas', 4: 'Le petit tour', 7: 'Le grand tour', 9: 'Le tour des grands' }[joueur() ? etat.serie : etat.age] || 'Le tour');
    majAutreSerie();
    $('carnetTexte').textContent = typo(tout ? 'Tous les tampons sont gagnés. Tu peux rejouer les étapes que tu veux !' : (etat.age === '4' ? 'Gagne un tampon à chaque étape.' : 'Gagne un tampon à chaque étape : ' + nb + ' sur ' + liste.length + '.'));
    var prochaine = -1, debut = etat.debut = avance(); liste.forEach(function (m, i) { if (prochaine < 0 && i >= debut && !faite(m)) prochaine = i; }); liste.forEach(function (m, i) { if (prochaine < 0 && !faite(m)) prochaine = i; });
    $('tampons').innerHTML = liste.map(function (m, i) {
      var ok = ouverte(i);
      return '<li><button type="button" class="tampon' + (faite(m) ? ' fait' : '') + (i === prochaine ? ' ici' : '') + '" data-i="' + i + '"' + (ok ? '' : ' disabled') + ' aria-label="Étape ' + (i + 1) + '\u00a0: ' + ech(m.titre) + (faite(m) ? ' (réussie)' : ok ? '' : ' (fermée)') + '">' +
        '<span class="rond">' + Des.svg(m.icone) + '<i>' + (i + 1) + '</i></span><b>' + ech(m.titre) + '</b></button></li>';
    }).join('');
    ditCarnet = tout ? 'Bravo ! Tu as tous les tampons.' : 'Choisis une étape.' + (joueur() ? ' Celle qui brille, c’est : ' + liste[prochaine].titre + (/[?!]$/.test(liste[prochaine].titre) ? '' : '.') : '');
    if (neLitPas()) dire(ditCarnet);
  }
  // le bouton discret : revenir à la série d'avant, ou repasser à la suivante
  function voisineSerie() { var s = etat.serie; return !joueur() ? '' : s === '9' ? '7' : s === '7' && grandsOuverts() ? '9' : s === '3' ? '4' : s === '4' && petitsOuverts() ? '3' : ''; }
  function majAutreSerie() { var b = $('autreSerie'), v = voisineSerie(); b.hidden = !v; b.textContent = v ? { 3: 'Étapes plus faciles', 4: 'Étapes suivantes', 7: 'Étapes précédentes', 9: 'Étapes des grands' }[v] : ''; }
  $('autreSerie').addEventListener('click', function () { var v = voisineSerie(); if (!v) return; son.clic(); etat.serie = v; carnet(); });
  $('tampons').addEventListener('click', function (e) { var b = e.target.closest('button'); if (!b || b.disabled) return; son.clic(); ouvrir(missions()[+b.dataset.i]); });

  // ---------- une étape ----------
  function melanger(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var k = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[k]; t[k] = x; } return t; }
  // Les questions de cette partie : tirées au sort dans les lots de l'étape, posées dans un ordre nouveau, avec de nouveaux leurres.
  function composer(m) {
    var qs = m.questions.slice();
    Object.keys(m.tire || {}).forEach(function (lot) {
      var enTrop = melanger(qs.filter(function (q) { return q.lot === lot; })).slice(m.tire[lot]);
      qs = qs.filter(function (q) { return enTrop.indexOf(q) < 0; });
    });
    if (!m.ordre) { var m2 = melanger(qs); qs = []; [0, 1, 2].forEach(function (r) { m2.forEach(function (q) { if ((q.rang || 0) === r) qs.push(q); }); }); }
    return qs.map(function (q) {
      if (!q.leurres) return q;
      var c = {}; Object.keys(q).forEach(function (k) { c[k] = q[k]; });
      c.cibles = melanger([q.bon].concat(melanger(q.leurres.parmi).slice(0, q.leurres.n)));
      return c;
    });
  }
  function ouvrir(m) {
    toutArreter(); ecran('jeu');
    etat.m = m; etat.dejaFaite = faite(m); etat.vues = {}; etat.questions = composer(m); etat.melanges = []; etat.maitrise = {}; etat.file = etat.questions.slice(); etat.q = null; etat.premiere = true; etat.carteDe = null; etat.revision = false;
    $('etape').textContent = (missions().indexOf(m) + 1) + '. ' + m.titre;
    $('tampon').innerHTML = '<span class="rond">' + Des.svg(m.icone) + '</span><b id="compte"></b>';
    progres();
    if (m.observe) observer(); else if (m.demo) demo(); else suivante();
  }
  function progres() {
    var m = etat.m, n = 0;
    var qs = etat.questions;
    $('progres').innerHTML = qs.map(function (q) { var ok = etat.maitrise[q.id]; if (ok) n++; return '<li class="' + (ok ? 'ok' : '') + (etat.q === q && etat.phase !== 'observe' ? ' ici' : '') + '"></li>'; }).join('');
    var c = $('compte'); if (c) c.textContent = n + ' / ' + qs.length;
    $('tampon').style.setProperty('--plein', (n / qs.length * 100) + '%');
  }

  function poserCarte(q) {
    var m = etat.m, c = (q && q.calques) || m.calques || {}, monde = q ? (q.calques ? q.monde : m.monde) : m.monde, sans = !!(q && q.sans) || !!m.sansCarte && !(q && q.calques);
    document.body.dataset.mode = sans ? 'sans' : monde ? 'monde' : 'carte';
    if (sans) return;
    var cle = monde ? c.equateur ? 'monde0' : 'monde' : c;
    grossir();
    if (etat.carteDe !== cle) {
      etat.carteDe = cle; etat.ballon = null;
      var vue = monde ? D.monde.vue : D.vue;
      svg.setAttribute('viewBox', '0 0 ' + vue[0] + ' ' + vue[1]); dessus.setAttribute('viewBox', '0 0 ' + vue[0] + ' ' + vue[1]);
      $('cadre').style.setProperty('--ratio', vue[0] / vue[1]); $('carteBoite').style.setProperty('--ratio', vue[0] / vue[1]);
      svg.setAttribute('class', monde ? 'monde' : 'france');
      svg.innerHTML = monde ? carteMonde(c) : carteFrance(c); dessus.innerHTML = calqueMobile();
      etat.calques = c; etat.monde = !!monde;
      if (!monde && c.ballon) placerBallon(G.index['ville:' + c.ballon]);
    }
  }
  function villesDe(q, c) {
    var ids = (c.villes || []).slice();
    if (q && q.cibles) q.cibles.forEach(function (id) { if (id.indexOf('ville:') === 0 && ids.indexOf(id.slice(6)) < 0) ids.push(id.slice(6)); });
    if (q && q.seules) ids = (q.cibles || []).map(function (id) { return id.slice(6); }).concat(q.depart || [], q.voisine || []);
    return ids.map(function (id) { return G.index['ville:' + id]; });
  }
  function poserVilles(q) {
    if (etat.monde || document.body.dataset.mode === 'sans') return;
    var c = etat.calques, v = villesDe(q, c), garde = c.garde && c.garde.villes;
    svg.querySelector('#lesVilles').innerHTML = v.map(marqueVille).join('');
    svg.querySelector('#nomsVilles').innerHTML = v.map(function (x) { return nomVille(x, garde); }).join('');
  }
  function nettoyer() {
    Array.prototype.forEach.call(svg.querySelectorAll('.aide,.montre,.brille,.non'), function (e) { e.classList.remove('aide', 'montre', 'brille', 'non'); });
    var e = dessus.querySelector('#effets'); if (e) e.innerHTML = '';
    var j = dessus.querySelector('#jetons'); if (j) j.innerHTML = '';
    var b = dessus.querySelector('#ballon'); if (b && !(etat.calques && etat.calques.ballon)) b.setAttribute('hidden', '');
  }
  function panneau(o) {
    $('consigne').textContent = o.consigne || '';
    $('intro').hidden = !o.intro; $('intro').textContent = o.intro || '';
    var v = $('vignette'); v.hidden = !o.montre; v.innerHTML = o.montre ? Des.svg(o.montre) + (o.legende ? '<b>' + ech(o.legende) + '</b>' : '') : '';
    var a = $('aide'); a.hidden = true; a.className = ''; a.textContent = '';
    dessinerFigure(o.figure); $('pret').hidden = !o.pret; $('suite').hidden = true;
    var ch = $('choix'); ch.hidden = !o.choix; ch.innerHTML = ''; ch.className = '';
    if (o.choix) {
      // l'ordre des réponses : tiré à chaque question (les images des 4 ans), une fois par étape (mots, îles), jamais pour la rose des vents
      var liste = o.croix || !o.melange ? o.choix.slice() : o.melange === 'etape' ? ordreEtape(o.choix) : melanger(o.choix);
      ch.className = liste[0].dessin ? 'scenes n' + liste.length : liste[0].om ? 'om' : o.croix ? 'mots croix' : 'mots';
      ch.innerHTML = liste.map(function (c) {
        if (c.om) { var t = G.index['om:' + c.id]; return '<button type="button" data-id="' + c.id + '" style="--c:' + COUL_OM[c.id] + '"><svg viewBox="-6 -6 112 112" aria-hidden="true"><path d="' + t.polys.map(chemin).join('') + '"/></svg><i></i><b>' + ech(M.NOM_OM[c.id].replace(/^la /, '')) + '</b></button>'; }
        if (c.dessin) return '<button type="button" data-id="' + c.id + '" aria-label="' + ech(c.mot) + '">' + Des.svg(c.dessin) + '</button>';
        return '<button type="button" data-id="' + c.id + '" class="c-' + c.id + '">' + ech(c.mot) + '</button>';
      }).join('') + (o.croix ? '<span class="milieu" aria-hidden="true">' + Des.svg('rose') + '</span>' : '');
    }
    recadrer();
  }
  // Les figures des étapes « grands » : un tableau, des barres, ou une coupe du relief.
  function dessinerFigure(f) {
    var d = $('figure'), h = ''; d.hidden = !f; if (!f) { d.innerHTML = ''; return; }
    h = '<b>' + ech(f.titre) + '</b>';
    if (f.type === 'tableau') h += '<table><tr>' + f.tete.map(function (t) { return t ? '<th scope="col">' + ech(t) + '</th>' : '<td></td>'; }).join('') + '</tr>' + f.lignes.map(function (l) { return '<tr>' + l.map(function (t, i) { return i ? '<td>' + ech(t) + '</td>' : '<th scope="row">' + ech(t) + '</th>'; }).join('') + '</tr>'; }).join('') + '</table>';
    if (f.type === 'barres') { var max = Math.max.apply(null, f.lignes.map(function (l) { return l[1]; })); h += '<div class="barres">' + f.lignes.map(function (l) { return '<span>' + ech(l[0]) + '</span><i><u style="width:' + (l[1] / max * 100).toFixed(1) + '%"></u></i><em>' + typo(milliers(l[1]) + ' ' + f.unite) + '</em>'; }).join('') + '</div>'; }
    if (f.type === 'coupe') h += '<svg viewBox="0 0 640 210" role="img" aria-label="' + ech(f.titre) + '"><path class="c-eau" d="M0 168h92v32H0z"/><path class="c-sol" d="M60 200Q84 166 100 162Q150 158 196 156Q226 140 250 118Q268 98 284 106Q300 88 318 100Q344 112 366 138Q384 158 404 160Q420 160 432 148L456 104L470 114L500 58L516 74L540 22L560 60L574 50L604 116L640 138V200z"/><path class="c-neige" d="M489 78L500 58L516 74L540 22L560 60L548 56L540 66L530 58L516 84L504 76z"/>' +
      [['A', 150, 146], ['B', 300, 78], ['C', 404, 146], ['D', 470, 62]].map(function (p) { return '<circle cx="' + p[1] + '" cy="' + (p[2] - 8) + '" r="17"/><text class="c-lettre" x="' + p[1] + '" y="' + p[2] + '">' + p[0] + '</text>'; }).join('') + '<text x="6" y="192">océan</text><text x="634" y="192" text-anchor="end">Italie</text><text x="320" y="192" text-anchor="middle">ouest ➜ est</text></svg>';
    d.innerHTML = h;
  }
  function milliers(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, ' '); }
  function direFigure(f) {
    if (!f) return ''; if (f.type === 'barres') return f.titre + '. ' + f.lignes.map(function (l) { return l[0] + ' : ' + l[1]; }).join('. ') + '. ';
    if (f.type === 'tableau') return f.titre + '. ' + f.lignes.map(function (l) { return l[0] + ' : ' + l.slice(1).map(function (v, i) { return f.tete[i + 1] + ', ' + v; }).join(' ; '); }).join('. ') + '. ';
    return f.titre + '. ';
  }
  function ordreEtape(choix) {
    var deja = etat.melanges.filter(function (x) { return x[0] === choix; })[0];
    if (!deja) { deja = [choix, melanger(choix)]; etat.melanges.push(deja); }
    return deja[1].slice();
  }
  function message(texte, genre) { var a = $('aide'); a.hidden = !texte; a.className = genre || ''; a.textContent = typo(texte || ''); $('panneau').classList.toggle('dit', !!texte && etat.phase !== 'observe'); recadrer(); }

  // ---------- observer (7 ans) : la carte avec ses noms, avant les questions ----------
  function observer() {
    var m = etat.m; etat.phase = 'observe'; etat.q = null;
    poserCarte(null); poserVilles(null); nettoyer(); svg.classList.add('observe');
    panneau({ consigne: m.intro, pret: true, choix: m.monde ? m.questions[0].choix : null, melange: m.melange });
    if (m.monde) $('choix').classList.add('observe');
    message(m.monde ? 'Touche une carte pour en savoir plus.' : 'Touche la carte pour en savoir plus, puis lance-toi !', 'info');
    progres(); if (neLitPas()) dire(m.intro);
  }
  function info(id) {
    var k = id.split(':')[1], t = id.split(':')[0];
    if (etat.m.infos && etat.m.infos[id]) return etat.m.infos[id];
    if (t === 'ville') return M.AIDE_VILLE[k] || G.index[id].nom;
    if (t === 'fleuve') return M.AIDE_FLEUVE[k] || M.AIDE_EAU[k];
    if (t === 'massif') return M.AIDE_MASSIF[k];
    if (t === 'region') return M.AIDE_REGION[k];
    if (t === 'lieu') return M.TRESORS[k][1];
    if (t === 'om') return M.AIDE_OM[k];
    return M.AIDE_VOISIN[id] ? M.AIDE_VOISIN[id][1] : '';
  }
  function decouvrables() { var s = []; etat.m.questions.forEach(function (q) { (q.cibles || []).forEach(function (c) { if (s.indexOf(c) < 0) s.push(c); }); }); return s; }
  $('pret').addEventListener('click', function () { son.clic(); svg.classList.remove('observe'); suivante(); });

  // ---------- démonstration (4 ans) ----------
  function demo() {
    var m = etat.m; etat.phase = 'demo';
    poserCarte(null); nettoyer();
    var v = G.index[m.demo];
    svg.querySelector('#lesVilles').innerHTML = marqueVille(v);
    panneau({ consigne: m.intro, montre: 'eiffel' }); progres();
    halo(m.demo); jeton('eiffel', v.x, v.y - 20, 0.8);
    dire(m.intro);
    apresParole(function () { etat.premiere = false; suivante(); }, 6500, 3200);
  }

  // ---------- les questions ----------
  function suivante() {
    var m = etat.m;
    if (!etat.file.length) return gagner();
    var q = etat.file.shift();
    etat.q = q; etat.phase = 'quiz'; etat.touche = null; etat.pas = 0; geler(350);
    poserCarte(q); nettoyer(); svg.classList.remove('observe'); poserVilles(q);
    panneau({ consigne: q.t, montre: q.montre || (etat.age === '4' && !m.sansCarte ? (q.fleuve ? 'bateau' : m.icone) : null), legende: q.legende, choix: q.choix, melange: q.fixe ? null : m.melange, croix: q.croix, figure: q.figure, intro: etat.premiere && !m.observe && etat.age === '7' ? m.intro : '' });
    if (q.fleuve) { var f = svg.querySelector('[data-id="fleuve:' + q.fleuve + '"]'); if (f) f.classList.add('brille'); var p = G.surLigne(G.index['fleuve:' + q.fleuve].pts, 0.03); jeton('bateau', p[0], p[1] - 10, 0.5, 'barque'); }
    if (q.regle && !(etat.monde || document.body.dataset.mode === 'sans')) tracer(q.regle);
    if (q.depart && !etat.monde && document.body.dataset.mode !== 'sans') placerBallon(G.index['ville:' + q.depart]);
    progres();
    if (etat.age === '4') dire((etat.premiere && m.intro ? m.intro + ' ' : '') + ((etat.premiere && q.dit1) || q.dit || q.t));
    else if (neLitPas()) lireQuestion((etat.premiere && !m.observe && m.intro ? m.intro + ' ' : '') + direFigure(q.figure) + q.t);
    etat.premiere = false;
  }
  function relire() { var q = etat.q; if (etat.phase === 'carnet') return dire(ditCarnet); if (etat.phase === 'observe' || etat.phase === 'demo') return dire(etat.m.intro); if (!q) return; if (etat.age === '4') dire(etat.phase === 'aide' ? q.aide : (q.dit || q.t)); else if (etat.phase === 'quiz') lireQuestion(direFigure(q.figure) + q.t); else dire(q.aide); }
  // La consigne, puis chaque réponse écrite, une à une : celle que la voix dit s'éclaire. Un nouveau texte dit arrête la lecture.
  function lireQuestion(texte) {
    var q = etat.q, tour = ++etat.lecture, l = q && q.choix && !q.choix[0].om ? Array.prototype.slice.call($('choix').querySelectorAll('button')) : [];
    dire(texte); tour = etat.lecture;
    (function suite(i) {
      if (!parle()) return;
      parole.suite = function () {
        l.forEach(function (b) { b.classList.remove('lu'); });
        if (etat.lecture !== tour || etat.q !== q || !l[i]) return;
        l[i].classList.add('lu'); dire(l[i].textContent, true); suite(i + 1);
      };
    })(0);
  }
  function tracer(v) { var f = dessus.querySelector('#jetons'), a = G.index['ville:' + v[0]], b = G.index['ville:' + v[1]]; if (f) f.appendChild(el('path', { 'class': 'regle', d: 'M' + a.x + ' ' + a.y + 'L' + b.x + ' ' + b.y })); }
  // la réponse attendue maintenant : la bonne, ou la prochaine quand il faut en toucher plusieurs dans l'ordre
  function attendue(q) { return q.suite ? q.suite[Math.min(etat.pas, q.suite.length - 1)] : q.bon; }

  function repondre(id, x, y, bouton) {
    var q = etat.q;
    if (!q || (etat.phase !== 'quiz' && etat.phase !== 'aide')) return;
    geler(300);
    var bon = attendue(q);
    if (id === bon && q.suite && etat.pas < q.suite.length - 1) {      // une étape de plus dans l'ordre : on pose son numéro et on attend la suivante
      if (etat.phase === 'quiz') son.juste(); else son.oui();
      Array.prototype.forEach.call(document.querySelectorAll('#carte .aide, #choix .aide, #choix .non'), function (e) { e.classList.remove('aide', 'non'); });
      var halos = dessus.querySelector('#effets'); if (halos) halos.innerHTML = '';
      numero(id, etat.pas + 1, bouton); etat.pas++; if (q.nomme) nommer(id);
      message('Oui ! Et ensuite ?', 'info'); if (neLitPas()) dire('Oui ! Et ensuite ?'); return;
    }
    if (id === bon) {
      var premier = etat.phase === 'quiz'; compter(q, premier);
      if (q.suite) numero(id, etat.pas + 1, bouton);
      etat.phase = 'anim';
      if (premier) { etat.maitrise[q.id] = true; son.juste(); } else { son.oui(); etat.file.push(q); reviser(); }
      if (bouton) bouton.classList.add('juste');
      var but = cibleXY(bon), px = x == null ? (but ? but[0] : null) : x, py = y == null ? (but ? but[1] : null) : y;
      if (px != null && !etat.monde && document.body.dataset.mode !== 'sans') { eclat(px, py); if (q.montre && etat.age === '4') jeton(q.montre, px, py, 0.7); }
      if (q.revele && but) jeton(q.revele, but[0], but[1] - 34, 0.7);
      if (q.nomme || q.choix) nommer(bon);
      if (q.survol) tracer(q.survol);
      Array.prototype.forEach.call(svg.querySelectorAll('.aide'), function (e) { e.classList.remove('aide'); });
      progres();
      var texte = etat.age === '4' ? (premier ? q.bravo || 'Bravo !' : 'Oui, c’est là !') : (premier ? 'Bravo ! ' : 'Oui. ') + q.aide;
      message(texte, premier ? 'bien' : 'info');
      if (neLitPas()) dire(texte);
      var apres = function () {
        if (etat.age === '7' && etat.file.length) montrerSuite();
        else if (etat.age === '7') { if (etat.serie === '9' || neLitPas()) montrerSuite(); else plusTard(suivante, 1700); }
        else apresParole(suivante, 1300 + texte.length * 62, 1500);
      };
      if (q.vol && !etat.monde) voler(q.arrivee ? cibleXY('ville:' + q.arrivee) : [px, py], apres);
      else if (q.fleuve) descendre(q.fleuve, apres);
      else apres();
    } else {
      son.aide();
      if (bouton) { bouton.classList.add('non'); if (!q.suite) bouton.disabled = true; }
      if (x != null) rond(x, y);
      etat.phase = 'aide'; compter(q, false);
      var explique = (touche(id, q) + ' ' + q.aide).trim();
      message(explique, 'aide'); montrer(bon); if (q.nomme) nommer(bon);
      if (neLitPas()) dire(explique + ' À toi : touche ce qui clignote.');
    }
  }
  // « Tu as touché Lyon. » : nommer ce que l'enfant vient de désigner, avant d'expliquer la bonne réponse
  var NOM_ZONE = { mer: 'la mer', terre: 'la terre', montagne: 'la montagne', campagne: 'les champs' };
  function touche(id, q) {
    var t = id.split(':')[0], k = id.split(':')[1], n = '';
    if (q.suite && q.suite.indexOf(id) >= 0) return q.suite.indexOf(id) < etat.pas ? 'Celle-là est déjà faite.' : 'Oui, mais pas tout de suite.';
    if (q.choix) {
      var c = q.choix.filter(function (x) { return x.id === id; })[0];
      n = !c ? '' : c.om ? M.NOM_OM[id] : c.dessin ? c.mot : etat.serie === '9' ? '« ' + c.mot + ' »' : '';
      return n ? 'Tu as choisi ' + n + '.' : '';
    }
    if (t === 'ville') n = G.index[id].nom; else if (t === 'region') n = M.NOM_REGION[k]; else if (t === 'massif') n = M.NOM_MASSIF[k]; else if (t === 'fleuve') n = G.index[id].nom;
    else if (t === 'lieu') n = R.lieux[k].nom; else if (t === 'zone') n = NOM_ZONE[k]; else if (M.AIDE_VOISIN[id]) n = M.AIDE_VOISIN[id][0];
    return n ? 'Tu as touché ' + n + '.' : '';
  }
  // quand il ne reste que la question ratée, une question déjà réussie passe avant : on ne redemande pas tout de suite ce qu'on vient de montrer
  function reviser() {
    if (etat.file.length !== 1) return;
    var faites = etat.questions.filter(function (x) { return etat.maitrise[x.id] && x !== etat.q; });
    if (faites.length) etat.file.unshift(faites[Math.floor(Math.random() * faites.length)]);
  }
  $('suite').addEventListener('click', function () { if (etat.phase !== 'lu') return; son.clic(); suivante(); });
  function montrerSuite() { etat.phase = 'lu'; $('suite').hidden = false; recadrer(); $('suite').focus({ preventScroll: true }); }

  // le numéro d'une réponse donnée dans l'ordre : sur la carte, et sur le bouton
  function numero(id, n, bouton) {
    var p = centreAide(id), f = dessus.querySelector('#jetons');
    if (p && f) { var g = el('g', { 'class': 'numero', transform: 'translate(' + p[0] + ' ' + p[1] + ')' }); g.innerHTML = '<g class="gros"><circle r="24"/><text y="10">' + n + '</text></g>'; f.appendChild(g); }
    var b = bouton || $('choix').querySelector('[data-id="' + id + '"]'); if (b) { b.classList.add('pris'); b.dataset.n = n; b.disabled = true; }
  }
  function cibleXY(id) { if (etat.monde || document.body.dataset.mode === 'sans' || !/:/.test(id)) return null; return G.centre(id); }
  function nommer(id) {
    Array.prototype.forEach.call(svg.querySelectorAll('.nom'), function (e) { if (e.dataset.de === id || e.dataset.de === 'fleuve:' + id) e.classList.add('montre'); });
    var b = $('choix').querySelector('[data-id="' + id + '"]'); if (b) b.classList.add('nomme');
  }
  function montrer(id) {
    var b = $('choix').querySelector('[data-id="' + id + '"]');
    if (b) {
      b.classList.add('aide');
      if (etat.monde) { var o = svg.querySelector('[data-id="om:' + id + '"]'); if (o) o.classList.add('aide'); halo(id); }
      return;
    }
    if (id.indexOf('zone:') === 0) {
      var sel = { 'zone:mer': '.mer', 'zone:terre': '.lesRegions,.lesPays', 'zone:montagne': '.lesMassifs', 'zone:campagne': '.lesRegions' }[id];
      Array.prototype.forEach.call(svg.querySelectorAll(sel), function (e) { e.classList.add('aide'); });
    } else { var e = svg.querySelector('[data-id="' + id + '"]'); if (e) e.classList.add('aide'); }
    halo(id);
  }
  // où faire clignoter le halo : le repère de la cible ; sur la carte du monde, la bulle de couleur
  function centreAide(id) {
    if (!etat.monde) return G.centre(id);
    var o = G.index['om:' + id.replace(/^om:/, '')], b = o && BULLE_OM[o.id]; return o ? [o.x + b[0], o.y + b[1]] : null;
  }
  function bulleIci(x, y) {            // la terre d'outre-mer désignée sur la carte du monde : sa bulle, ou son point
    var best = null, bd = 1e9;
    D.outremer.forEach(function (o) {
      var b = BULLE_OM[o.id], d = Math.min(Math.hypot(x - o.x - b[0], y - o.y - b[1]) - 20, Math.hypot(x - o.x, y - o.y));
      if (d < 16 && d < bd) { bd = d; best = o.id; }
    });
    return best;
  }
  function el(nom, attrs) { var e = document.createElementNS(NS, nom); Object.keys(attrs).forEach(function (k) { e.setAttribute(k, attrs[k]); }); return e; }
  function halo(id) { var p = centreAide(id), f = dessus.querySelector('#effets'); if (!p || !f) return; f.appendChild(el('circle', { 'class': 'halo', cx: p[0], cy: p[1], r: /^(region|pays|massif|mer|zone)/.test(id) ? 60 : 38 })); }
  function rond(x, y) { var f = dessus.querySelector('#effets'); if (!f) return; var c = el('circle', { 'class': 'rate', cx: x, cy: y, r: 26 }); f.appendChild(c); plusTard(function () { if (c.parentNode) c.parentNode.removeChild(c); }, 900); }
  function eclat(x, y) {
    var f = dessus.querySelector('#effets'); if (!f) return;
    var g = el('g', { 'class': 'eclat', transform: 'translate(' + x + ' ' + y + ')' }), h = '';
    for (var i = 0; i < 8; i++) h += '<path style="--a:' + (i * 45) + 'deg" d="M0 -9l2.6 6 6.4.600-4.800 4.300 1.500 6.300L0 4l-5.700 3.200 1.500-6.300-4.800-4.300 6.400-.600z"/>';
    g.innerHTML = h; f.appendChild(g);
    plusTard(function () { if (g.parentNode) g.parentNode.removeChild(g); }, 1000);
  }
  function jeton(dessin, x, y, e, classe) {
    var j = dessus.querySelector('#jetons'); if (!j) return null;
    var g = el('g', { 'class': 'jeton ' + (classe || ''), transform: 'translate(' + x + ' ' + y + ')' });
    g.innerHTML = '<g class="pop"><g transform="translate(' + (-60 * e) + ' ' + (-60 * e) + ') scale(' + e + ')">' + Des.g(dessin) + '</g></g>';
    j.appendChild(g); return g;
  }

  // ---------- le ballon et le petit bateau : des trajets courts, qui s'arrêtent seuls ----------
  function placerBallon(p) { var b = dessus.querySelector('#ballon'); if (!b || !p) return; b.removeAttribute('hidden'); var x = p.x == null ? p[0] : p.x, y = p.y == null ? p[1] : p.y; etat.ballon = [x, y]; b.setAttribute('transform', 'translate(' + x + ' ' + y + ')'); }
  function anime(duree, pas, fin) {
    if (calme.matches || document.hidden) { pas(1); fin(); return; }
    var t0 = null, id;
    function image(t) {
      images = images.filter(function (x) { return x !== id; });
      if (t0 === null) t0 = t;
      var k = Math.min(1, (t - t0) / duree); pas(k);
      if (k < 1) { id = requestAnimationFrame(image); images.push(id); } else fin();
    }
    id = requestAnimationFrame(image); images.push(id);
  }
  function voler(vers, fin) {
    var b = dessus.querySelector('#ballon'); if (!b || !vers || !etat.ballon) return fin();
    var de = etat.ballon.slice(), d = Math.hypot(vers[0] - de[0], vers[1] - de[1]);
    son.vol();
    anime(900 + d * 1.6, function (k) {
      var e = k < 0.5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2, x = de[0] + (vers[0] - de[0]) * e, y = de[1] + (vers[1] - de[1]) * e - Math.sin(Math.PI * e) * Math.min(70, d * 0.18);
      b.setAttribute('transform', 'translate(' + x.toFixed(1) + ' ' + y.toFixed(1) + ') scale(' + (1 + Math.sin(Math.PI * e) * 0.18).toFixed(3) + ')');
    }, function () { placerBallon(vers); fin(); });
  }
  function descendre(f, fin) {
    var barque = dessus.querySelector('.barque'), pts = G.index['fleuve:' + f].pts, bouche = G.index['bouche:' + f], L = G.longueur(pts);
    if (!barque) return fin();
    var reste = Math.hypot(bouche.x - pts[pts.length - 2], bouche.y - pts[pts.length - 1]), tot = L + reste;
    anime(2600, function (k) {
      var s = k * tot, p = s <= L ? G.surLigne(pts, s / L) : [pts[pts.length - 2] + (bouche.x - pts[pts.length - 2]) * (s - L) / (reste || 1), pts[pts.length - 1] + (bouche.y - pts[pts.length - 1]) * (s - L) / (reste || 1)];
      barque.setAttribute('transform', 'translate(' + p[0].toFixed(1) + ' ' + (p[1] - 10).toFixed(1) + ')');
    }, fin);
  }

  // ---------- gagner une étape ----------
  function gagner() {
    var m = etat.m, liste = missions(), i = liste.indexOf(m), neuf = !faite(m);
    etat.phase = 'fin'; etat.q = null; progres();
    mem[etat.serie][m.id] = 1;
    var adresse = '';
    if (neuf) {                       // un seul paquet par étape réussie : la raison porte le nom de l'étape
      try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(etat.age, 'france-' + m.id) || ''; } catch (e) { adresse = ''; }
    }
    garder();
    var tout = liste.every(faite), derniere = i === liste.length - 1, plusLoin = derniere && joueur() && (etat.serie === '3' ? '4' : etat.serie === '7' && grandsOuverts() ? '9' : '');
    $('bravoTampon').innerHTML = '<span class="rond">' + Des.svg(m.icone) + '</span>';
    $('bravoTitre').textContent = typo(tout && derniere ? 'Tour de France terminé !' : 'Tampon gagné !');
    $('bravoTexte').textContent = typo(tout && derniere ? (etat.age === '4' ? 'Tu connais la mer, la montagne' + (etat.serie === '3' ? ', la ville et la campagne' : ', les fleuves et Paris') + '. Bravo, explorateur !' : 'Villes, fleuves, montagnes, régions, outre-mer : tu connais la France comme un vrai explorateur.')
      : 'Étape ' + (i + 1) + ' réussie : « ' + m.titre + ' »');
    var ret = $('bravoRetiens'); ret.hidden = !m.retiens; ret.innerHTML = m.retiens ? '<b>À retenir</b> ' + ech(m.retiens) : '';
    var p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    $('bravoSuite').hidden = derniere && !plusLoin; $('bravoJeux').hidden = !derniere || !!plusLoin; etat.plusLoin = plusLoin || '';
    $('voile').hidden = false; $('bravo').hidden = false; document.body.dataset.ecran = 'bravo'; geler(600); recadrer();
    confettis();
    son.bravo();
    if (neLitPas()) dire((tout && derniere ? 'Bravo ! Tu as fini le tour de France !' : 'Bravo ! Tu as gagné un tampon !') + (m.retiens ? ' ' + m.retiens : '') + (derniere && !plusLoin ? '' : ' Touche la flèche pour continuer.'));
    (derniere && !plusLoin ? $('bravoCarnet') : $('bravoSuite')).focus({ preventScroll: true });
  }
  // Une pluie de confettis, une seule fois. Les papiers sont posés sur trois feuilles transparentes qui tombent à des vitesses
  // différentes : trois animations de transform en tout (et non une par papier), aucune mise en page, puis tout est retiré.
  function confettis() {
    var c = $('confettis'), COUL = ['#ff6b5a', '#ffc93c', '#3fbf9f', '#2e9dbd', '#a06fd6'], h = '', n = 0;
    c.innerHTML = '';
    if (calme.matches) return;
    for (var f = 0; f < 3; f++) {
      h += '<b>';
      for (var i = 0; i < 7; i++, n++) h += '<i style="left:' + (2 + Math.random() * 95).toFixed(1) + '%;top:' + (4 + Math.random() * 88).toFixed(1) + '%;background:' + COUL[n % COUL.length] + ';transform:rotate(' + Math.round(Math.random() * 360) + 'deg)' + (n % 3 ? '' : ';border-radius:50%') + '"></i>';
      h += '</b>';
    }
    c.innerHTML = h;
    plusTard(function () { c.innerHTML = ''; }, 2900);
  }
  $('bravoCarnet').addEventListener('click', function () { son.clic(); carnet(); });
  $('bravoSuite').addEventListener('click', function () { son.clic(); var l = missions(), i = l.indexOf(etat.m); if (i + 1 < l.length) return ouvrir(l[i + 1]); if (etat.plusLoin) etat.serie = etat.plusLoin; carnet(); });

  // ---------- toucher la carte ----------
  function pointCarte(e) {
    var m = svg.getScreenCTM(); if (!m) return null;
    var p = svg.createSVGPoint(); p.x = e.clientX; p.y = e.clientY; p = p.matrixTransform(m.inverse()); return [p.x, p.y];
  }
  svg.addEventListener('click', function (e) {
    var p = pointCarte(e); if (!p) return;
    if (etat.monde) {                  // la carte du monde : toucher une bulle, c'est choisir la carte de cette terre
      var om = bulleIci(p[0], p[1]), carte = om && $('choix').querySelector('[data-id="' + om + '"]');
      if (carte) carte.click();
      return;
    }
    if (etat.phase === 'observe') {
      var id = G.cible(p[0], p[1], decouvrables());
      nettoyer(); if (!id) return;
      son.clic(); montrer(id); if (etat.serie === '9') nommer(id); message(info(id), 'info'); if (neLitPas()) dire(info(id)); return;
    }
    var q = etat.q; if (!q || !q.cibles) return;
    if (etat.phase !== 'quiz' && etat.phase !== 'aide') return;
    var c = G.cible(p[0], p[1], q.cibles);
    if (!c) return;                    // ni juste ni faux : un endroit qui n'est pas une réponse
    repondre(c, p[0], p[1], null);
  });
  $('choix').addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b || b.disabled) return;
    if (etat.phase === 'observe') { son.clic(); nettoyer(); Array.prototype.forEach.call($('choix').children, function (x) { x.classList.remove('aide'); }); montrer(b.dataset.id); message(info('om:' + b.dataset.id), 'info'); if (neLitPas()) dire(info('om:' + b.dataset.id)); return; }
    repondre(b.dataset.id, null, null, b);
  });

  // ---------- boutons ----------
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { etat.age = b.dataset.age; etat.serie = choisirSerie(etat.age); document.body.dataset.age = etat.age; son.clic(); carnet(); });
  });
  $('changer').addEventListener('click', function () { son.clic(); accueil(); });
  $('versCarnet').addEventListener('click', function () { son.clic(); carnet(); });
  $('redire').addEventListener('click', relire);
  function majSon() { $('son').setAttribute('aria-pressed', mem.son ? 'false' : 'true'); $('son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { mem.son = !mem.son; garder(); majSon(); if (!mem.son) taire(); else son.clic(); });
  majSon();
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', taire);
  if (window.speechSynthesis) { choisirVoix(); if (window.speechSynthesis.addEventListener) window.speechSynthesis.addEventListener('voiceschanged', choisirVoix); }

  // Pour les essais automatiques (outils/jouer.js) : où en est le jeu, et où toucher pour désigner une cible.
  window.JeuFrance = {
    etat: function () { var q = etat.q; return { age: etat.age, serie: etat.serie, attendue: q && attendue(q), etape: etat.m && etat.m.id, phase: etat.phase, question: q && q.id, bon: q && q.bon, cibles: q && (q.cibles || q.choix.map(function (c) { return c.id; })), carte: !!(q && q.cibles), reste: etat.file.length, reussies: Object.keys(etat.maitrise).length,
      ordre: (etat.questions || []).map(function (x) { return x.id; }) }; },
    viser: function (id) { var p = G.centre(id), m = svg.getScreenCTM(); if (!p || !m) return null; var s = svg.createSVGPoint(); s.x = p[0]; s.y = p[1]; s = s.matrixTransform(m); return { x: s.x, y: s.y }; }
  };

  accueil();
})();
