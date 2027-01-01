// La tirelire et la petite épicerie : l'écran. Les règles sont dans monnaie.js, les dessins dans dessins.js.
(function () {
  'use strict';
  var M = window.Monnaie, D = window.Dessins;
  function $(s, r) { return (r || document).querySelector(s); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var CLE = 'jeu-monnaie';
  // l'âge exact du joueur, quand il y en a un : son cran choisit la marche de départ et l'aide des tout-petits
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }

  /* ───────────── mémoire ───────────── */
  var mem = { son: true, fait: { 4: [], 7: [] } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && lu.fait) { mem.son = lu.son !== false; [4, 7].forEach(function (a) { if (Array.isArray(lu.fait[a])) mem.fait[a] = lu.fait[a].slice(0, 10 + M.GRANDS.length).map(Boolean); }); }
  } catch (e) { /* navigation privée : on joue sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }
  var TOUT_OUVERT = /[?&]tout\b/.test(location.search);

  /* ───────────── sons et voix ───────────── */
  var ac = null;
  function note(f, quand, duree, forme, vol, glisse) {
    if (!mem.son) return;
    try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    if (!ac) return;
    var t = ac.currentTime + (quand || 0), o = ac.createOscillator(), g = ac.createGain();
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(ac.destination); o.start(t); o.stop(t + duree + 0.03);
  }
  var son = {
    clic: function () { note(660, 0, 0.07, 'triangle', 0.1); },
    piece: function () { note(1760, 0, 0.22, 'sine', 0.13); note(2640, 0.02, 0.3, 'sine', 0.07); },
    retire: function () { note(880, 0, 0.14, 'sine', 0.1, 600); },
    touche: function (n) { note(440 + n * 44, 0, 0.09, 'triangle', 0.1); },
    oups: function () { note(392, 0, 0.18, 'triangle', 0.12); note(330, 0.16, 0.28, 'triangle', 0.12); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 'triangle', 0.16); }); note(2093, 0.4, 0.45, 'sine', 0.06); },
    caisse: function () { note(1319, 0, 0.12, 'square', 0.05); note(1976, 0.1, 0.5, 'sine', 0.12); note(2637, 0.12, 0.6, 'sine', 0.07); },
    fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.17); }); }
  };
  var voix = null, dernierDit = '';
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function pourVoix(t) {
    return String(t).replace(/<[^>]+>/g, ' ').replace(/[\u00a0\u202f]/g, ' ').replace(/(\d) (\d{3})\b/g, '$1$2').replace(/&lt;/g, 'plus petit que').replace(/(\d+),(\d\d) €/g, function (x, e, c) { return e + (+e > 1 ? ' euros ' : ' euro ') + +c; }).replace(/(\d+) €/g, function (x, e) { return e + (+e > 1 ? ' euros' : ' euro'); })
      .replace(/\b1 (?=(pièce|pomme|poire|tomate|carotte|cerise|fraise)\b)/g, 'une ').replace(/(\d+) c\b/g, '$1 centimes').replace(/−/g, ' moins ').replace(/=/g, ' égale ');
  }
  function dire(txt, garde) {
    if (!garde) dernierDit = txt;
    if (!mem.son || !window.speechSynthesis) return;
    try {
      speechSynthesis.cancel();
      var L = window.Langues, u = new SpeechSynthesisUtterance(L && L.dit ? L.dit(String(txt).replace(/<[^>]+>/g, '').replace(/&lt;/g, '<'), pourVoix(txt)) : pourVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────────── pluie de pièces (canvas) ───────────── */
  var fete = (function () {
    var c = $('#fete'), x = c.getContext('2d'), ps = [], tourne = false, ratio = 1;
    function taille() { if (!tourne) return; ratio = Math.min(window.devicePixelRatio || 1, 2); c.width = innerWidth * ratio; c.height = innerHeight * ratio; }
    function fin() { ps = []; tourne = false; c.hidden = true; }      // le canvas ne coûte rien quand il ne pleut pas
    function pas() {
      if (!tourne) return;
      x.clearRect(0, 0, c.width, c.height);
      ps = ps.filter(function (p) { return p.y < innerHeight + 40 && p.vie > 0; });
      ps.forEach(function (p) {
        p.vy += 0.32; p.x += p.vx; p.y += p.vy; p.a += p.va; p.vie--;
        var l = Math.cos(p.a);
        x.save(); x.translate(p.x * ratio, p.y * ratio); x.scale(l * ratio, ratio); x.globalAlpha = Math.min(1, p.vie / 20);
        x.beginPath(); x.arc(0, 0, p.r, 0, 6.3); x.fillStyle = p.c; x.fill(); x.lineWidth = 2.5; x.strokeStyle = '#2b2140'; x.stroke();
        x.beginPath(); x.arc(0, 0, p.r * 0.55, 0, 6.3); x.strokeStyle = 'rgba(43,33,64,.35)'; x.lineWidth = 1.5; x.stroke();
        x.restore();
      });
      if (ps.length) requestAnimationFrame(pas); else fin();
    }
    function lance() { if (document.hidden) { ps = []; return; } if (!tourne) { tourne = true; c.hidden = false; taille(); requestAnimationFrame(pas); } }
    var TEINTES = [D.METAL.or[0], D.METAL.or[0], D.METAL.cuivre[0], D.METAL.argent[0]];
    c.hidden = true;
    return {
      gerbe: function (px, py, n) {
        if (CALME.matches) return;
        for (var i = 0; i < n; i++) ps.push({ x: px, y: py, vx: (Math.random() - 0.5) * 11, vy: -5 - Math.random() * 8, a: Math.random() * 6, va: 0.2 + Math.random() * 0.3, r: 7 + Math.random() * 7, c: TEINTES[i % 4], vie: 90 });
        lance();
      },
      pluie: function (n) {
        if (CALME.matches) return;
        for (var i = 0; i < n; i++) ps.push({ x: Math.random() * innerWidth, y: -20 - Math.random() * innerHeight * 0.6, vx: (Math.random() - 0.5) * 2, vy: 1 + Math.random() * 3, a: Math.random() * 6, va: 0.15 + Math.random() * 0.3, r: 8 + Math.random() * 8, c: TEINTES[i % 4], vie: 260 });
        lance();
      },
      taille: taille, stop: fin
    };
  })();

  /* ───────────── écrans ───────────── */
  // dette : le nombre de réussites à faire avant de regagner des étoiles, après des erreurs (on ne gagne pas en tapant au hasard)
  var etat = { ecran: 'accueil', age: 4, k: 0, i: 0, ex: null, dette: 0, fautif: false, occupe: false, dernier: '', nb: 0, avance: 0, m: 0, voulue: -1 };   // nb : exercices de l'étape ; avance : étapes ouvertes d'avance ; m : la marche (★ puis 1 à 5) ; voulue : celle que l'enfant a choisie
  var DETTE_MAX = { 4: 2, 7: 3 };   // jamais plus : un enfant qui s'est trompé souvent doit voir l'étoile de près
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; etat.occupe = false; if (window.speechSynthesis) speechSynthesis.cancel(); $('#bravo').hidden = true; fete.stop(); }
  function montrer(ecran) {
    etat.ecran = ecran; document.body.dataset.ecran = ecran;
    ['accueil', 'carte', 'jeu'].forEach(function (id) { $('#' + id).hidden = id !== ecran; });
    $('#maison').hidden = ecran === 'accueil'; $('#etoiles').hidden = ecran !== 'jeu'; $('#redire').hidden = ecran !== 'jeu' && !(ecran === 'carte' && dite());
    $('#maison').setAttribute('aria-label', ecran === 'jeu' ? 'Revenir aux étapes' : 'Revenir à l’accueil');
  }
  function icone(nom) {
    if (/^p\d+$/.test(nom)) return D.sou(+nom.slice(1));
    if (/^b\d+$/.test(nom)) return D.sou(+nom.slice(1) * 100);
    if (nom === 'tirelire') return D.tirelire();
    return D.objet(nom);
  }
  // les six marches (M.MARCHES) : ★ sans lecture, puis une par année d'école. Toutes sont ouvertes : on commence où le joueur en est, et il va plus haut ou plus bas quand il veut.
  function dite() { return etat.m < 3; }      // jusqu'à la marche 2, tout est dit à voix haute
  function finie(m) { var a = M.ageDe(m); return M.MARCHES[m].every(function (k) { return mem.fait[a][M.memo(a, k)]; }); }
  function versMarche(age) {      // en entrant par une porte : la marche choisie tout à l'heure, sinon celle du joueur
    var v = etat.voulue; versCarte(v >= 0 && M.ageDe(v) === age && !finie(v) ? v : M.marche0(age, cran(), finie));
  }
  function nomMarche(m) { return m ? 'Marche ' + m : 'Première marche'; }
  function versCarte(m) {
    toutArreter();
    var age = M.ageDe(m), l = M.MARCHES[m], prochain = -1, h = '', faits = 0;
    etat.m = m; etat.age = age; document.body.dataset.age = age;
    etat.avance = !m && joueur() ? JR.avance(M.DES[4]) : 0;
    l.forEach(function (k, i) { var f = mem.fait[age][M.memo(age, k)]; if (f) faits++; else if (prochain < 0 || prochain < etat.avance && i >= etat.avance) prochain = i; });
    $('#carteTitre').innerHTML = 'Choisis une étape' + (m ? ' <small>' + faits + ' sur ' + l.length + '</small>' : '');
    $('#marches').innerHTML = M.MARCHES.map(function (_, x) {
      var f = finie(x); return '<button type="button" class="marche' + (f ? ' faite' : '') + (x === m ? ' ici' : '') + '" data-m="' + x + '" aria-pressed="' + (x === m) + '" aria-label="' + nomMarche(x) + (f ? ', réussie' : '') + '">' + (x || '★') + '</button>';
    }).join('');
    l.forEach(function (k, i) {
      var e = M.etape(age, k), fait = !!mem.fait[age][M.memo(age, k)];
      h += '<li><button type="button" class="etape' + (fait ? ' fait' : '') + (i === prochain ? ' ici' : '') + '" data-k="' + k + '" aria-label="Étape ' + (i + 1) + '\u00a0: ' + e.titre + (fait ? ', réussie' : '') + '" style="--i:' + i + '">' +
        '<span class="no">' + (i + 1) + '</span><span class="ico">' + icone(e.icone) + '</span><span class="nom">' + e.titre + '</span><span class="etat">' + (fait ? D.etoile : '') + '</span></button></li>';
    });
    $('#etapes').innerHTML = h; $('#etapes').dataset.n = l.length;
    montrer('carte');
    var la = $('#etapes .ici'); if (la && la.scrollIntoView) la.scrollIntoView({ block: 'nearest' });
    if (dite()) dire(prochain < 0 ? 'Tout est réussi ! Choisis une étape pour rejouer.' : 'Touche l’étape entourée de jaune.');
  }
  function ouvrirEtape(k) {
    toutArreter();
    etat.k = k; etat.i = 0; etat.dette = 0; etat.dernier = '';
    gele = Date.now() + 400;      // un double toucher sur « Étape suivante » ou sur l'étape ne doit pas répondre à la place de l'enfant
    var nb = etat.nb = M.nombre(etat.age, k, cran()), h = '';
    for (var i = 0; i < nb; i++) h += '<li>' + D.etoile + '</li>';
    $('#etoiles').innerHTML = h;
    montrer('jeu');
    poser();
  }

  /* ───────────── petits morceaux de scène ───────────── */
  function etiquette(prix, points) {
    var p = '';
    if (points) { for (var i = 0; i < prix / 100; i++) p += '<i></i>'; p = '<span class="points">' + p + '</span>'; }
    return '<span class="etiq' + (prix < 100 ? ' long' : '') + '"><b>' + (prix < 100 ? prix + '<i>\u00a0' + (prix > 1 ? 'centimes' : 'centime') + '</i>' : M.fmt(prix)) + '</b>' + p + '</span>';
  }
  function plusieurs(id, n, cl) { var h = ''; for (var i = 0; i < n; i++) h += '<span class="o ' + (cl || '') + '" style="--r:' + ((i * 37) % 21 - 10) + 'deg">' + D.objet(id) + '</span>'; return h; }
  function bande(n) { var h = ''; for (var i = 1; i <= n; i++) h += '<button type="button" class="num" data-n="' + i + '">' + i + '</button>'; return '<div class="bande" data-n="' + n + '">' + h + '</div>'; }
  function clavier(unite) {
    var h = '', v = unite === 'v', ok = '<button type="button" data-n="ok" class="ok" aria-label="Valider">' + D.coche + '</button>';
    [1, 2, 3, 4, 5, 6, 7, 8, 9].forEach(function (n) { h += '<button type="button" data-n="' + n + '">' + n + '</button>'; });
    h += '<button type="button" data-n="x" class="eff" aria-label="Effacer">⌫</button><button type="button" data-n="0">0</button>' + (v ? '<button type="button" data-n="," aria-label="Virgule">,</button>' : ok);
    // avec la virgule, le pavé est plein : la coche se met à côté de l'écran
    var ecran = '<div class="ecran"><b id="saisie" aria-live="polite">?</b><span' + (unite === 'c' ? ' class="mot">centimes' : ({ '%': 1, n: 1 }[unite] ? '>' : ' class="eu">') + ({ '%': '%', n: '' }[unite] === undefined ? '€' : { '%': '%', n: '' }[unite])) + '</span></div>';
    return '<div class="clavier">' + (v ? '<div class="avec-ok">' + ecran + ok + '</div>' : ecran) + '<div class="touches">' + h + '</div></div>';
  }
  var RAYONS = [['confiture', 'miel', 'lait', 'jus', 'confiture', 'miel', 'lait', 'jus'], ['pain', 'fromage', 'gateau', 'panier', 'pain', 'fromage', 'gateau', 'panier']];
  function rayons() { return '<div class="rayons" aria-hidden="true">' + RAYONS.map(function (r) { return '<div class="rayon">' + r.map(D.objet).join('') + '</div>'; }).join('') + '</div>'; }
  function comptoir(contenu, sansMarcel) { return '<div class="comptoir">' + rayons() + (sansMarcel ? '' : '<div class="marcel">' + D.marchand() + '</div>') + (contenu || '') + '</div>'; }

  /* ───────────── poser un exercice ───────────── */
  var mo = null, saisie = '', file = null;
  var RENDU = {
    compte: function (ex) { return [comptoir('<div class="cagette n' + ex.n + '">' + plusieurs(ex.objet, ex.n) + '</div>'), bande(ex.bande)]; },
    un: function (ex) {
      var h = '';
      for (var i = 1; i <= 10; i++) h += '<span class="case' + (i <= ex.n ? ' pleine' : '') + (ex.sens > 0 && i === ex.n + 1 ? ' arrive' : '') + (ex.sens < 0 && i === ex.n ? ' part' : '') + '">' + (i <= ex.n || (ex.sens > 0 && i === ex.n + 1) ? D.sou(100) : '') + '</span>';
      return [comptoir('<div class="coffre"><div class="pepite">' + D.tirelire() + '<b class="signe">' + (ex.sens > 0 ? '+\u00a01' : '−\u00a01') + '</b></div><div class="dix">' + h + '</div></div>', true), bande(10)];
    },
    plus: function (ex) {
      return [comptoir(''), '<div class="cartes">' + ex.paniers.map(function (n, i) { return '<button type="button" class="carte panier" data-i="' + i + '" aria-label="Panier ' + (i + 1) + '"><span class="cagette n' + n + '">' + plusieurs(ex.objet, n) + '</span></button>'; }).join('') + '</div>'];
    },
    bourses: function (ex) {
      return [comptoir(''), '<div class="cartes bourses">' + ex.bourses.map(function (t, i) { return '<button type="button" class="carte" data-i="' + i + '" aria-label="Bourse ' + (i + 1) + '\u00a0: ' + t.map(M.nomDe).join(', ') + '"><span class="contenu">' + t.map(function (v) { return D.sou(v); }).join('') + '</span></button>'; }).join('') + '</div>'];
    },
    apeupres: function (ex) { return [RENDU.calcul(ex)[0], '<div class="cartes mots">' + ex.prix.map(function (p, i) { return '<button type="button" class="carte" data-i="' + i + '"><b>' + M.fmt(p) + '</b></button>'; }).join('') + '</div>']; },
    touche: function (ex) {
      return [comptoir(''), '<div class="cartes sous">' + ex.valeurs.map(function (v, i) { return '<button type="button" class="carte" data-i="' + i + '" aria-label="' + M.nomDe(v) + '">' + D.sou(v) + '</button>'; }).join('') + '</div>'];
    },
    compare: function (ex) {
      return [comptoir(''), '<div class="cartes">' + ex.prix.map(function (p, i) { return '<button type="button" class="carte article" data-i="' + i + '" aria-label="' + M.OBJETS[ex.objets[i]].un + ', ' + M.parle(p) + '">' + D.objet(ex.objets[i]) + etiquette(p) + '</button>'; }).join('') + '</div>'];
    },
    lots: function (ex) {
      return [comptoir(''), '<div class="cartes">' + ex.prix.map(function (p, i) { return '<button type="button" class="carte panier lot" data-i="' + i + '" aria-label="' + ex.tailles[i] + ' ' + M.OBJETS[ex.objet].des + ' pour ' + M.parle(p) + '"><span class="cagette n' + ex.tailles[i] + '">' + plusieurs(ex.objet, ex.tailles[i]) + '</span>' + etiquette(p) + '</button>'; }).join('') + '</div>'];
    },
    tri: function (ex) {
      file = ex.pieces.slice();
      var coul = ex.critere === 'couleur';
      return [comptoir('<div class="file"></div>', true), '<div class="boites ' + ex.critere + '">' + ex.boites.map(function (b, i) {
        return '<button type="button" class="boite ' + b.cat + '" data-i="' + i + '" aria-label="Tirelire ' + b.mot + '">' + (coul ? D.tirelire(D.METAL[b.cat][0], D.METAL[b.cat][1]) : D.tirelire()) + '<i class="compte"></i></button>';
      }).join('') + '</div>'];
    },
    donne: function (ex) { return [comptoir('<div class="article">' + D.objet(ex.objet) + etiquette(ex.prix, true) + '</div>'), monnaie(ex)]; },
    paye: function (ex) { return [comptoir('<div class="article">' + D.objet(ex.objet) + etiquette(ex.prix) + '</div>'), monnaie(ex)]; },
    rends: function (ex) { return [comptoir('<div class="article">' + D.objet(ex.objet) + etiquette(ex.prix) + '</div><div class="client"><small>Le client donne</small>' + D.sou(ex.paye) + '</div>'), monnaie(ex)]; },
    facons: function (ex) { return [comptoir('<div class="article seul">' + etiquette(ex.cible) + '</div>'), monnaie(ex)]; },
    partage: function (ex) { return [comptoir('<div class="tas-commun"></div>', true), monnaie(ex)]; },
    total: function (ex) { return [comptoir('<div class="tapis">' + ex.pieces.map(function (v) { return D.sou(v); }).join('') + '</div>', true), clavier(ex.unite)]; },
    calcul: function (ex) {
      var h = '';
      if (ex.porte) h += '<div class="bourse-vue"><small>Tu as</small>' + (ex.porte >= 500 && M.BILLETS.indexOf(ex.porte) >= 0 ? D.sou(ex.porte) : '<b>' + M.fmt(ex.porte) + '</b>') + '</div>';
      h += ex.etals.map(function (e) { return '<div class="article' + (e.promo ? ' promo' : '') + '">' + D.objet(e.objet) + etiquette(e.prix) + (e.fois ? '<i class="fois">' + (e.tout ? 'les\u00a0' : '×\u00a0') + e.fois + '</i>' : '') + (e.kilo ? '<i class="fois">1 kilo</i>' : '') + (e.promo ? '<i class="ruban">' + (e.promo === true ? 'moitié prix' : e.promo) + '</i>' : '') + '</div>'; }).join('');
      return [comptoir('<div class="pile"><div class="etals">' + h + '</div>' + (ex.operation ? '<p class="operation">' + ex.operation + ' =\u00a0?</p>' : '') + '</div>', true), clavier(ex.unite)];
    }
  };
  RENDU.vaut = RENDU.touche; RENDU.addition = RENDU.soustraction = RENDU.double = RENDU.moitie = RENDU.probleme = RENDU.prix = RENDU.calcul;

  function monnaie(ex) {
    mo = { bourse: {}, zones: [], actif: 0 };
    for (var v in ex.bourse) mo.bourse[v] = ex.bourse[v];
    for (var z = 0; z < ex.zones; z++) mo.zones.push([]);
    var h = '<div class="plateaux' + (ex.tirer ? ' amis' : '') + (ex.zones > 1 ? ' deux' : '') + '">';
    for (z = 0; z < ex.zones; z++) {
      h += '<div class="plateau" data-z="' + z + '"' + (ex.zones > 1 ? ' role="button" tabindex="0" aria-label="' + (ex.tirer ? 'Donner à l’ami ' : 'Plateau ') + (z + 1) + '"' : '') + '>' +
        (ex.tirer ? '<span class="ami">' + D.marchand(z ? '#e8743b' : '#4a8fd9') + '</span>' : ex.zones > 1 ? '<span class="lab">' + (z + 1) + '</span>' : '') +
        '<div class="pose"></div>' + (ex.compteur ? '<b class="compteur"></b>' : '') + '</div>';
    }
    h += '</div><div class="bas">' + (ex.tirer ? '' : '<div class="bourse' + (ex.etale ? ' etale' + (ex.bourse[100] > 9 ? ' beaucoup' : '') : '') + '"></div>') +
      '<button type="button" id="valider" class="gros">' + (ex.age === 4 ? D.coche + '<span>Voilà\u00a0!</span>' : 'Voilà\u00a0!') + '</button></div>';
    return h;
  }
  function jeton(v, ex) { return v === 'obj' ? '<span class="o">' + D.objet(ex.objet) + '</span>' : D.sou(+v); }
  function nomJeton(v, ex) { return v === 'obj' ? M.OBJETS[ex.objet].un : M.nomDe(+v); }
  function majMonnaie() {
    var ex = etat.ex, h = '', v, i;
    var vs = Object.keys(ex.bourse).sort(function (a, b) { return a - b; });
    if (ex.tirer) {
      for (i = 0; i < mo.bourse.obj; i++) h += '<span class="o" style="--r:' + ((i * 37) % 21 - 10) + 'deg">' + D.objet(ex.objet) + '</span>';
      $('.tas-commun').innerHTML = h || '<em class="vide">' + D.coche + '</em>';
    } else if (ex.etale) {
      for (i = 0; i < ex.bourse[100]; i++) h += '<button type="button" class="tas seul' + (i < mo.bourse[100] ? '' : ' pris') + '" data-v="100"' + (i < mo.bourse[100] ? '' : ' disabled') + ' aria-label="' + M.nomDe(100) + '">' + D.sou(100) + '</button>';
      $('.bourse').innerHTML = h;
    } else {
      vs.forEach(function (v) {
        h += '<button type="button" class="tas' + (mo.bourse[v] ? '' : ' pris') + '" data-v="' + v + '"' + (mo.bourse[v] ? '' : ' disabled') + ' aria-label="' + M.nomDe(+v) + ', il en reste ' + mo.bourse[v] + '">' + D.sou(+v) + '<i class="nbr">×\u00a0' + mo.bourse[v] + '</i></button>';
      });
      $('.bourse').innerHTML = h;
    }
    $$('.plateau').forEach(function (p, z) {
      p.classList.toggle('actif', ex.zones > 1 && !ex.tirer && z === mo.actif);
      $('.pose', p).innerHTML = mo.zones[z].map(function (v, i) { return '<button type="button" class="pris-b" data-i="' + i + '" aria-label="Reprendre\u00a0: ' + nomJeton(v, ex) + '">' + jeton(v, ex) + '</button>'; }).join('');
      var c = $('.compteur', p); if (c) { var s = mo.zones[z].reduce(function (a, b) { return a + (+b); }, 0); c.textContent = s ? M.fmt(s) : '0'; c.classList.toggle('bon', s === ex.cible && ex.t === 'facons'); }
    });
  }
  function tas(z) { var m = {}; mo.zones[z].forEach(function (v) { m[v] = (m[v] || 0) + 1; }); return m; }

  // une pièce vole d'un rectangle à un élément
  function voler(html, de, vers) {
    if (CALME.matches || !de || !vers || !vers.animate) return;
    var a = vers.getBoundingClientRect();
    if (!a.width || !de.width) return;
    var g = document.createElement('div');
    g.className = 'vol'; g.innerHTML = html;
    g.style.cssText = 'left:' + a.left + 'px;top:' + a.top + 'px;width:' + a.width + 'px;height:' + a.height + 'px';
    document.body.appendChild(g);
    vers.style.visibility = 'hidden';
    var dx = de.left + de.width / 2 - (a.left + a.width / 2), dy = de.top + de.height / 2 - (a.top + a.height / 2);
    var an = g.animate([{ transform: 'translate(' + dx + 'px,' + dy + 'px) scale(' + Math.max(0.4, Math.min(2.2, de.width / a.width)) + ')' }, { transform: 'translate(' + dx * 0.4 + 'px,' + (dy * 0.4 - 26) + 'px) scale(1.12)', offset: 0.6 }, { transform: 'none' }], { duration: 330, easing: 'cubic-bezier(.3,.7,.4,1)' });
    var fin = function () { g.remove(); vers.style.visibility = ''; };
    an.onfinish = fin; an.oncancel = fin;
  }

  var ECHELLE = { petit: 0.85, grand: 1.12 };   // au tri par taille, l'écart est un peu grossi ; l'ordre des vraies pièces est gardé
  function majFile() {
    var f = $('.file');
    f.innerHTML = file.map(function (p, i) { return '<span class="f' + (i === 0 ? ' devant' : '') + '">' + D.sou(p.v, ECHELLE[p.g]) + '</span>'; }).join('');
  }

  function poser() {
    var ex = etat.ex = M.tirer(etat.age, etat.k, etat.dette > 1 && etat.i ? etat.i - 1 : etat.i, etat.dernier, cran());   // après deux erreurs, un exercice du cran d'avant
    etat.dernier = ex.cle; etat.occupe = false; etat.fautif = false; saisie = ''; mo = null; file = null;
    $('#aide').hidden = true; $('#mot').hidden = true;
    var j = $('#jeu'); j.dataset.mode = ex.mode; j.dataset.t = ex.t;
    $('#consigne').innerHTML = ex.consigne;
    var r = RENDU[ex.t](ex);
    $('#scene').innerHTML = r[0]; $('#reponse').innerHTML = r[1];
    if (ex.mode === 'monnaie') majMonnaie();
    if (ex.t === 'tri') majFile();
    j.classList.remove('entre'); void j.offsetWidth; j.classList.add('entre');
    $$('#etoiles li').forEach(function (li, i) { li.classList.toggle('pleine', i < etat.i); li.classList.toggle('ici', i === etat.i); });
    dernierDit = ex.dit || ex.consigne;
    if (dite()) dire(dernierDit);
  }

  /* ───────────── répondre ───────────── */
  var BRAVOS = ['Bravo !', 'Super !', 'Oui !', 'Très bien !'].map(M.typo);
  function marcel(cl) { var m = $('#scene .marchand'); if (m) { m.classList.remove('content', 'oh'); void m.getBoundingClientRect(); if (cl) m.classList.add(cl); } }
  function reussi(el) {
    var ex = etat.ex, nb = etat.nb, mot;
    etat.occupe = true; if (joueur() && !etat.fautif) JR.resultat(true);
    if (el) el.classList.add('juste');
    marcel('content');
    if (ex.t === 'un') montrerUn();
    if (ex.t === 'paye' || ex.t === 'rends' || ex.t === 'donne') son.caisse(); else son.bravo();
    var r = (el || $('#reponse')).getBoundingClientRect();
    fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, 14);
    var long = false;
    if (etat.dette > 0) { etat.dette--; mot = M.typo(etat.dette ? 'Oui ! Encore ' + (etat.dette + 1) + ' pour gagner l’étoile.' : 'Oui ! Encore un pour gagner l’étoile.'); }
    else {
      // à 4 ans : un bravo, puis ce qu'il faut retenir, dit à voix haute ; à 7 ans : le calcul juste
      etat.i++; long = etat.age === 4 && !!ex.succes;
      mot = etat.age === 4 ? BRAVOS[Math.floor(Math.random() * BRAVOS.length)] + (ex.succes ? ' ' + ex.succes : '') : (ex.succes || M.typo('Bravo !'));
      var li = $$('#etoiles li')[etat.i - 1]; if (li) { li.classList.remove('ici'); li.classList.add('pleine', 'pop'); }
    }
    var m = $('#mot'); m.innerHTML = mot; m.hidden = false;
    if (dite()) dire(mot, true);
    plusTard(etat.i >= nb ? finEtape : poser, long ? 2900 : etat.age === 4 ? 1800 : dite() ? 2600 : 1900);
  }
  function rate(rep, el) {
    var ex = etat.ex, e = M.explique(ex, rep, ex.rates = (ex.rates || 0) + 1), reste = ex.mode === 'monnaie' || ex.mode === 'tri';
    etat.occupe = true; son.oups(); marcel('oh');
    // une erreur : cet exercice ne donnera pas d'étoile, et il faudra une réussite de plus avant la prochaine.
    // Là où l'on peut tomber juste par hasard (choisir, compter, trier, donner, partager), chaque erreur compte ;
    // payer, rendre la monnaie : une seule fois par exercice ; au clavier on ne devine pas : pas de dette.
    var hasard = ex.mode === 'choix' || ex.mode === 'bande' || ex.mode === 'tri' || ex.t === 'donne' || ex.t === 'partage';
    if (ex.mode !== 'clavier' && (hasard || !etat.fautif)) etat.dette = Math.min(etat.dette + 1, joueur() && cran() < 4 ? 1 : DETTE_MAX[etat.age]);
    if (joueur() && !etat.fautif) JR.resultat(false);
    etat.fautif = true;
    if (el) { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); if (!reste) el.classList.add('faux'); }
    if (!reste) {
      if (ex.mode === 'choix') { var b = $('#reponse [data-i="' + ex.solution + '"]'); if (b) b.classList.add('juste'); }
      if (ex.mode === 'bande') { var n = $('#reponse .num[data-n="' + ex.solution + '"]'); if (n) n.classList.add('juste'); }
      if (ex.mode === 'clavier') { $('#saisie').textContent = ex.unite === 'v' ? M.eu(ex.solution) : ex.solution; $('.ecran').classList.add('corrige'); }
    }
    var parole = e.dit || e.lignes.join(' ');
    if (ex.t === 'compte') parole = compter($$('#scene .cagette .o'), M.OBJETS[ex.objet].des);
    if (ex.t === 'un') montrerUn();
    if (ex.t === 'bourses') $$('#reponse .carte').forEach(function (p, i) { p.insertAdjacentHTML('beforeend', '<b class="combien">' + M.fmt(ex.prix[i]) + '</b>'); });
    if (ex.t === 'plus') { $$('#reponse .panier').forEach(function (p, i) { p.insertAdjacentHTML('beforeend', '<b class="combien">' + ex.paniers[i] + '</b>'); }); }
    if (ex.t === 'tri') { var bo = $('#reponse .boite.' + rep.piece.cat); if (bo) bo.classList.add('montre'); }
    $('#aideTexte').innerHTML = e.lignes.map(function (l) { return '<p>' + l + '</p>'; }).join('');
    $('#aide').dataset.reste = reste ? '1' : '';
    $('#aide').hidden = false;
    if (dite()) dire(parole, true);
  }
  // compter à voix haute en montrant chaque objet
  function compter(els, mot) {
    var nums = [];
    els.forEach(function (o, i) { nums.push(i + 1); o.dataset.n = i + 1; plusTard(function () { o.classList.add('compte'); son.touche(i); }, CALME.matches ? 0 : 250 + i * 420); });
    return 'Comptons ensemble. ' + nums.join(', ') + '. Il y a ' + els.length + ' ' + (els.length > 1 ? mot : mot.replace(/s\b/g, '')) + '.';
  }
  function montrerUn() {
    var ex = etat.ex, c = $('#scene .coffre'); if (!c) return;
    c.classList.add('fait');
    $$('.case', c).forEach(function (k, i) { if (i < ex.n + ex.sens) k.dataset.n = i + 1; });
  }
  function fermerAide() {
    var reste = $('#aide').dataset.reste === '1';
    $('#aide').hidden = true; marcel('');
    $$('.montre').forEach(function (x) { x.classList.remove('montre'); });
    if (reste) { etat.occupe = false; if (dite() && window.speechSynthesis) speechSynthesis.cancel(); } else poser();
  }

  var gele = 0;
  function clicReponse(ev) {
    if (etat.occupe || etat.ecran !== 'jeu' || Date.now() < gele) return;
    var ex = etat.ex, c = ev.target.closest('button, .plateau'), el;
    if (!c || !$('#jeu').contains(c)) return;
    if (c.classList.contains('num')) { var n = +c.dataset.n; son.clic(); if (M.verifie(ex, n)) reussi(c); else rate(n, c); return; }
    if (c.classList.contains('carte')) { var i = +c.dataset.i; son.clic(); if (M.verifie(ex, i)) reussi(c); else rate(i, c); return; }
    if (c.classList.contains('boite')) { trier(+c.dataset.i, c); return; }
    if (c.closest('.clavier')) { taper(c.dataset.n); return; }
    if (c.id === 'valider') {
      var rep = mo.zones.map(function (_, z) { return tas(z); });
      son.clic();
      if (M.verifie(ex, rep)) reussi($('.plateaux')); else rate(rep, $('.plateaux'));
      return;
    }
    if (!mo) return;
    if (c.classList.contains('tas')) {
      var v = c.dataset.v, z = mo.actif;
      if (!mo.bourse[v]) return;
      if (mo.zones[z].length >= 12) { secoue($$('.plateau')[z]); return; }
      var de = $('.sou', c).getBoundingClientRect();
      mo.bourse[v]--; mo.zones[z].push(v); son.piece(); majMonnaie();
      el = $$('.plateau')[z].querySelector('.pose').lastElementChild;
      voler(jeton(v, ex), de, el.firstElementChild);
      return;
    }
    if (c.classList.contains('pris-b')) {
      var p = c.closest('.plateau'), zz = +p.dataset.z, k = +c.dataset.i, vv = mo.zones[zz][k], d2 = c.firstElementChild.getBoundingClientRect();
      mo.zones[zz].splice(k, 1); mo.bourse[vv]++; son.retire(); majMonnaie();
      el = ex.tirer ? $('.tas-commun').lastElementChild : ex.etale ? $$('.bourse .tas:not(.pris)').pop() : $('.bourse .tas[data-v="' + vv + '"] .sou');
      voler(jeton(vv, ex), d2, ex.etale ? el.firstElementChild : el);
      return;
    }
    if (c.classList.contains('plateau') && ex.zones > 1) {
      var za = +c.dataset.z;
      if (!ex.tirer) { if (mo.actif !== za) { mo.actif = za; son.clic(); majMonnaie(); } return; }
      if (!mo.bourse.obj) { secoue(c); return; }
      if (mo.zones[za].length >= 12) { secoue(c); return; }
      var src = $('.tas-commun').lastElementChild.getBoundingClientRect();
      mo.bourse.obj--; mo.zones[za].push('obj'); son.piece(); majMonnaie();
      el = $('.pose', c).lastElementChild;
      voler(jeton('obj', ex), src, el.firstElementChild);
    }
  }
  function secoue(el) { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); son.retire(); }
  function taper(n) {
    var ex = etat.ex;
    if (n === 'ok') { if (!saisie) { secoue($('.ecran')); return; } var m = saisie.split(','), r = ex.unite === 'v' ? 100 * +m[0] + (m[1] ? +(m[1] + '0').slice(0, 2) : 0) : parseInt(saisie, 10); if (M.verifie(ex, r)) reussi($('.ecran')); else rate(r, $('.ecran')); return; }
    if (n === 'x') saisie = saisie.slice(0, -1);
    else if (n === ',') { if (ex.unite !== 'v' || saisie.indexOf(',') >= 0) return; saisie = (saisie || '0') + ','; }      // 2,7 vaut 2,70 ; deux chiffres au plus après la virgule
    else if (saisie.indexOf(',') >= 0 ? saisie.length - saisie.indexOf(',') < 3 : saisie.length < 3) saisie = (saisie === '0' ? '' : saisie) + n;
    son.touche(+n || 0);
    $('#saisie').textContent = saisie || '?';
  }
  function trier(i, bouton) {
    var ex = etat.ex, p = file[0];
    if (!p) return;
    if (ex.boites[i].cat === p.cat) {
      var de = $('.file .devant .sou').getBoundingClientRect();
      file.shift(); son.piece(); majFile();
      var cpt = $('.compte', bouton); cpt.textContent = (+cpt.textContent || 0) + 1;
      voler(D.sou(p.v, ECHELLE[p.g]), de, cpt);
      bouton.classList.remove('avale'); void bouton.offsetWidth; bouton.classList.add('avale');
      if (!file.length) plusTard(function () { reussi($('.boites')); }, 350);
    } else {
      rate({ piece: p }, bouton);
    }
  }

  /* ───────────── fin d'étape : une étoile, un paquet de cartes ───────────── */
  function finEtape() {
    var age = etat.age, k = etat.k, ici = M.memo(age, k), e = M.etape(age, k), adresse = '', l = M.MARCHES[etat.m], rang = l.indexOf(k), avant = finie(etat.m);
    mem.fait[age][ici] = true; noter();
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(String(age), 'monnaie-' + age + '-etape-' + (ici + 1)) || ''; } catch (err) { adresse = ''; }
    var fini = finie(etat.m), reste = l.filter(function (x) { return !mem.fait[age][M.memo(age, x)]; }), suite = rang < l.length - 1 ? l[rang + 1] : reste.length ? reste[0] : -1;
    // la marche est finie : on propose la suivante ; après la dernière, on rejoue
    var monte = suite < 0 && etat.m < 5, dernier = suite < 0 && !monte;
    $('#bravoDessin').innerHTML = D.tirelire() + '<i>' + D.sou(100) + '</i><i>' + D.sou(20) + '</i><i>' + D.sou(200) + '</i>';
    $('#bravoSur').textContent = M.typo(fini && !avant ? 'Toutes les étapes sont réussies !' : 'Étape ' + (rang + 1) + ' réussie !');
    $('#bravoTitre').textContent = M.typo(fini && !avant ? 'Bravo, tu sais tenir l’épicerie !' : e.titre);
    $('#bravoRetiens').textContent = e.retiens;
    $('#bravoTexte').textContent = adresse ? 'Tu gagnes un paquet de cartes.' : 'Une étoile de plus dans ta tirelire.';
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    var s = $('#suite'); s.textContent = dernier ? 'Rejouer cette étape' : monte ? 'Un cran plus loin' : 'Étape suivante'; s.dataset.k = suite < 0 ? k : suite; s.dataset.m = monte ? etat.m + 1 : '';
    $('#bravo').hidden = false;
    son.fanfare(); fete.pluie(fini && !avant ? 70 : 36);
    dire('Bravo ! Étape réussie. ' + e.retiens + (adresse ? ' Tu gagnes un paquet de cartes.' : '') + (dite() && !dernier ? ' Touche le gros bouton pour continuer.' : ''), true);
    s.focus();
  }

  /* ───────────── départ ───────────── */
  function majSon() { $('#son').setAttribute('aria-pressed', String(!mem.son)); $('#son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  function accueil() {
    toutArreter(); montrer('accueil');
  }
  $('#heros').innerHTML = D.devanture() + '<div class="h-marcel">' + D.marchand() + '</div><div class="h-tirelire">' + D.tirelire() + '<i>' + D.sou(100) + '</i><i>' + D.sou(50) + '</i><i>' + D.sou(200) + '</i></div>';
  $$('.age').forEach(function (b) { b.addEventListener('click', function () { son.clic(); versMarche(+b.dataset.age); carteDes = Date.now() + 350; }); });
  var carteDes = 0;      // un double toucher sur l'âge ne doit pas entrer dans l'étape qui apparaît dessous
  $('#etapes').addEventListener('click', function (ev) {
    var b = ev.target.closest('.etape'); if (!b || Date.now() < carteDes) return;
    son.clic(); ouvrirEtape(+b.dataset.k);
  });
  $('#jeu').addEventListener('click', clicReponse);
  $('#jeu').addEventListener('keydown', function (ev) { if ((ev.key === 'Enter' || ev.key === ' ') && ev.target.classList.contains('plateau')) { ev.preventDefault(); clicReponse(ev); } });
  document.addEventListener('keydown', function (ev) {
    if (etat.ecran !== 'jeu' || etat.occupe || !etat.ex || etat.ex.mode !== 'clavier' || ev.ctrlKey || ev.metaKey || ev.altKey) return;
    if (/^\d$/.test(ev.key)) taper(ev.key); else if (ev.key === ',' || ev.key === '.') taper(','); else if (ev.key === 'Backspace') taper('x'); else if (ev.key === 'Enter' && document.activeElement.tagName !== 'BUTTON') taper('ok');
  });
  $('#compris').addEventListener('click', function () { son.clic(); fermerAide(); });
  $('#maison').addEventListener('click', function () { son.clic(); if (etat.ecran === 'jeu') versCarte(etat.m); else accueil(); });
  $('#redire').addEventListener('click', function () { if (!mem.son) { mem.son = true; noter(); majSon(); } dire(dernierDit); });
  $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son && window.speechSynthesis) speechSynthesis.cancel(); else son.clic(); });
  $('#suite').addEventListener('click', function () { son.clic(); if (this.dataset.m) { etat.voulue = +this.dataset.m; versCarte(etat.voulue); carteDes = Date.now() + 350; } else ouvrirEtape(+this.dataset.k); });
  $('#marches').addEventListener('click', function (ev) { var b = ev.target.closest('.marche'); if (!b || Date.now() < carteDes) return; son.clic(); etat.voulue = +b.dataset.m; versCarte(etat.voulue); });
  $('#versCarte').addEventListener('click', function () { son.clic(); versCarte(etat.m); });
  window.addEventListener('resize', fete.taille);
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  // onglet caché ou tablette en veille : plus de pluie, plus de voix, plus de clin d'œil
  document.addEventListener('visibilitychange', function () { if (document.hidden) { fete.stop(); if (window.speechSynthesis) speechSynthesis.cancel(); } });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  // Marcel et Pépite clignent des yeux de temps en temps : une classe posée un instant, pas une animation qui tourne sans fin
  setInterval(function () {
    if (document.hidden || CALME.matches) return;
    document.body.classList.add('cligne'); setTimeout(function () { document.body.classList.remove('cligne'); }, 150);
  }, 4300);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  if (joueur() && cran() >= 8.8) $('.age[data-age="7"] span').textContent = 'Prix à virgule, soldes et bonnes affaires';
  majSon(); montrer('accueil');

  // pour les essais automatiques : l'exercice affiché et l'état de la partie
  window.JeuMonnaie = { exercice: function () { return etat.ex; }, etat: function () { return { ecran: etat.ecran, age: etat.age, marche: etat.m, etape: etat.k, etoiles: etat.i, nb: etat.nb, occupe: etat.occupe, dette: etat.dette, file: file ? file.slice() : null }; } };
})();
