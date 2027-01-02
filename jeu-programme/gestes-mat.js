/* Les gestes de la petite et de la moyenne section : toucher, trier, poser, taper, refaire, écouter, suivre du doigt. Même contrat que gestes.js : Gestes.nom(z, vue, question, g).
 * Rien à lire, rien à écrire. Une erreur ne ferme rien : la bonne place s'éclaire (classe « guide »), et l'enfant refait le geste avec elle.
 *   trier      boites [{ v, n }], items [{ v, n, b, dit }] : un objet à la fois, on touche sa boite ou on l'y glisse
 *   encastrer  l, h, fond, arriere (derrière le décor), trous [{ x, y, w, h, c, n, vide, d, arriere }], items [{ c, n, d }], tas [x, y] : poser chaque pièce sur le trou de la même sorte c
 *   tourelle   bon (cubes), max, modele (dessin, le pied en 0 0), ami (en haut du modèle), but (en haut de la tour de l'enfant) : bâtir aussi haut. Une planche se pose entre les deux tours : droite, l'ami traverse ; penchée, il attend
 *   frapper    image, nom, bon, compte [ce que dit chaque coup], max : taper le bon nombre de fois
 *   enfiler    perles [{ v (centrée en 0 0), n }], suite [rangs], depart (déjà enfilées), ami : continuer un collier. Après une erreur la perle tombe, et celles qui étaient à la même place dans la suite s'éclairent
 *   rejouer    touches [{ v, n, f (hauteur) ou cri }], suite [rangs] : regarder, écouter, puis refaire dans le même ordre
 *   ecouter    son (un bruit) ou cri (un mot dit), options, bon : qu'est-ce qu'on entend ?
 *   suivre     l, h, pts [[x, y]…], fond, mobile, but : faire avancer un dessin le long d'un chemin, avec le doigt */
(function (monde) {
  'use strict';
  var G = monde.Gestes;
  function $(s, d) { return d.querySelector(s); }
  function $$(s, d) { return [].slice.call(d.querySelectorAll(s)); }
  function pret(oui) { var b = document.getElementById('ok'); if (b) b.disabled = !oui; }

  // glisser l'objet du moment vers une place [data-depot] ; un simple toucher sur la place marche aussi. Le mouvement suit le doigt, à toutes les tailles
  function tirable(z, g, lacher) {
    var o = null; if (z.tirable) return; z.tirable = true;
    z.addEventListener('pointerdown', function (e) { var b = e.target.closest('[data-g]'); if (!b || !g.actif()) return; o = { b: b, x: e.clientX, y: e.clientY, bouge: false }; try { b.setPointerCapture(e.pointerId); } catch (x) { /* tant pis */ } });
    z.addEventListener('pointermove', function (e) { if (!o) return; var x = e.clientX - o.x, y = e.clientY - o.y, k = 1, s = o.b.ownerSVGElement; if (Math.abs(x) + Math.abs(y) > 8) o.bouge = true; if (!o.bouge) return; if (s) k = s.getScreenCTM().a; o.b.style.transform = 'translate(' + x / k + 'px,' + y / k + 'px)'; });
    z.addEventListener('pointerup', function (e) { if (!o) return; var b = o.b, vite = o.bouge, t; o = null; b.style.pointerEvents = 'none'; t = document.elementFromPoint(e.clientX, e.clientY); b.style.pointerEvents = ''; b.style.transform = ''; t = t && t.closest('[data-depot]'); if (vite && t && z.contains(t)) lacher(t.dataset.depot); });
    z.addEventListener('pointercancel', function () { if (o) o.b.style.transform = ''; o = null; });
  }

  G.trier = function (z, vue, q, g) {
    var i = 0, mis = q.boites.map(function () { return []; }), aidee = false;
    function m(entre) {
      var o = q.items[i]; z.innerHTML = '<div class="aranger">' + (o ? '<span data-g="' + i + '">' + o.v + '</span>' : '') + '</div><div class="paniers n' + q.boites.length + '">' + q.boites.map(function (b, j) { return '<button type="button" data-k="' + j + '" data-depot="' + j + '" aria-label="' + b.n + '"' + (aidee && o && o.b === j ? ' class="guide"' : '') + '><i>' + b.v + '</i><span>' + mis[j].map(function (x, a) { return '<em' + (entre === j && a === mis[j].length - 1 ? ' class="entre"' : '') + '>' + q.items[x].v + '</em>'; }).join('') + '</span></button>'; }).join('') + '</div>';
    }
    function finir() { mis = q.boites.map(function (b, j) { return q.items.map(function (o, a) { return a; }).filter(function (a) { return q.items[a].b === j; }); }); i = q.items.length; m(); }
    function poser(j) {
      if (!g.actif() || !q.items[i]) return; if (q.items[i].b !== j) { aidee = true; m(); g.juger(false, finir); return; }
      aidee = false; mis[j].push(i++); g.tic(); m(j); if (i === q.items.length) g.juger(true); else if (q.items[i].dit) g.dire(q.items[i].dit);
    }
    m(); g.toucher(z, function (k) { poser(+k); }); tirable(z, g, function (k) { poser(+k); });
  };

  // le panier des petits (type panier, petits: true) : dessin, bon, reserve ; invites : un convive au-dessus de chaque place ; compagnon : le même, montré seulement après une erreur : ceux de l'image viennent se mettre à table ; vues [n] : ce que devient l'image quand on y met n objets. Après une erreur, les places à remplir se dessinent
  G.servir = function (z, vue, q, g) {
    var mis = [], aidee = false, fini = false, tous = function (n) { var t = []; for (var i = 0; i < n; i++) t.push(i); return t; };
    function im(i, dedans) { return '<button type="button" data-k="' + i + '"' + (dedans ? '' : ' data-g="' + i + '"') + ' aria-label="' + (dedans ? 'Reprendre' : 'Poser') + '">' + q.dessin + '</button>'; }
    function m() {
      var inv = q.invites || aidee && q.compagnon, n = Math.max(mis.length, inv || aidee ? q.bon : 0), h = tous(n).map(function (i) { return '<span class="part' + (i >= q.bon && aidee ? ' trop' : '') + '">' + (inv && i < q.bon ? '<i class="invite">' + inv + '</i>' : '') + (mis[i] === undefined ? '<i class="rond"></i>' : im(mis[i], true)) + '</span>'; }).join('');
      if (q.vues && (aidee || fini)) vue.innerHTML = q.vues[mis.length]; if (q.compagnon && aidee && !fini) vue.hidden = true; z.innerHTML = '<div class="corbeille' + (inv ? ' convives' : '') + (inv && !q.invites ? ' venus' : '') + (q.vues && (aidee || fini) ? ' portes' : '') + '" data-depot="c">' + h + '</div><div class="reserve" role="group" aria-label="Les objets à poser">' + tous(q.reserve).map(function (i) { return mis.indexOf(i) < 0 ? im(i) : '<span class="parti"></span>'; }).join('') + '</div>'; pret(mis.length > 0);
    }
    function mettre(k) { var j = mis.indexOf(k); if (j < 0) mis.push(k); else mis.splice(j, 1); g.tic(); m(); }
    g.verifier(function () { var n = mis.length, bien = n === q.bon; aidee = true; fini = bien; if (!bien || q.vues) m(); g.juger(bien, function () { mis = tous(q.bon); m(); }); if (!bien) g.conseil(n < q.bon ? 'Regarde avec moi. Il reste ' + (q.bon - n > 1 ? 'des ronds vides.' : 'un rond vide.') + ' Remplis-les.'.replace('les', q.bon - n > 1 ? 'les' : 'le') : 'Regarde avec moi. Il y en a trop. Reprends ce qui dépasse.'); });
    var pris = -1, vientDeGlisser = false; z.addEventListener('pointerdown', function (e) { var b = e.target.closest('[data-g]'); if (b) pris = +b.dataset.g; }); tirable(z, g, function () { if (mis.indexOf(pris) >= 0) return; mettre(pris); vientDeGlisser = true; setTimeout(function () { vientDeGlisser = false; }, 40); }); g.toucher(z, function (k) { if (!vientDeGlisser) mettre(+k); }); m();
  };

  G.encastrer = function (z, vue, q, g) {
    var i = 0, pris = q.trous.map(function () { return -1; }), aidee = false;
    function trou(t, j) { var ici = aidee && q.items[i] && q.items[i].c === t.c && pris[j] < 0; return '<g class="cible trou' + (pris[j] < 0 ? '' : ' plein') + (ici ? ' guide' : '') + '" data-k="' + j + '" data-depot="' + j + '" role="button" tabindex="0" aria-label="' + t.n + '"><rect class="fond" x="' + (t.x - t.w / 2) + '" y="' + (t.y - t.h / 2) + '" width="' + t.w + '" height="' + t.h + '" rx="12"/>' + (pris[j] < 0 ? t.vide : '<g transform="translate(' + t.x + ' ' + t.y + ')">' + q.items[pris[j]].d + '</g>') + '</g>'; }
    function m() {
      var o = q.items[i], pl = function (a) { return q.trous.map(function (t, j) { return !!t.arriere === a ? trou(t, j) : ''; }).join(''); };
      z.innerHTML = '<div class="puzzle' + (q.haut ? ' dresse' : '') + '">' + monde.Exos.svg(q.l, q.h, pl(true) + '<g class="decor">' + (q.fond || '') + '</g>' + pl(false) + '<rect class="tas" x="' + (q.tas[0] - 52) + '" y="' + (q.tas[1] - 56) + '" width="104" height="112" rx="20"/>' + (o ? '<g transform="translate(' + q.tas[0] + ' ' + q.tas[1] + ')"><g class="piece" data-g="' + i + '" aria-label="' + o.n + '"><rect class="prise" x="-52" y="-56" width="104" height="112"/>' + (o.l ? '<g transform="scale(' + Math.min(1, 96 / o.l, 104 / o.h).toFixed(3) + ')">' + o.d + '</g>' : o.d) + '</g></g>' : '')) + '</div>';
    }
    function libre(c) { for (var j = 0; j < pris.length; j++) if (pris[j] < 0 && q.trous[j].c === c) return j; return -1; }
    function finir() { for (; i < q.items.length; i++) pris[libre(q.items[i].c)] = i; m(); }
    function poser(j) { if (!g.actif() || !q.items[i] || pris[j] >= 0) return; if (q.trous[j].c !== q.items[i].c) { aidee = true; m(); g.juger(false, finir); return; } aidee = false; pris[j] = i++; g.tic(); m(); if (i === q.items.length) g.juger(true); }
    m(); g.toucher(z, function (k) { poser(+k); }); tirable(z, g, function (k) { poser(+k); });
  };

  // une tour aussi haute : c'est la planche qui juge. Après une erreur elle reste là et bouge avec la tour, et les cubes qui manquent se dessinent en pointillé
  G.tourelle = function (z, vue, q, g) {
    var n = 0, aidee = false, glisse = false, SOL = 214, H = 28, CUBE = ['#e2543b', '#ffc93c', '#2f8fd0', '#3fa66a', '#8f7ae0', '#ff9a3d'], BORD = ' stroke="#4a3526" stroke-width="3" stroke-linejoin="round"';
    function cube(i, x, y) { return '<rect x="' + (x - 31) + '" y="' + y + '" width="62" height="' + H + '" rx="5" fill="' + CUBE[i % 6] + '"' + BORD + '/>'; }
    function m(passe) {
      var h = SOL - q.bon * H, t = SOL - n * H, s = '', i; for (i = 0; i < n; i++) s += '<g class="cube' + (aidee && i >= q.bon ? ' trop' : '') + (i === n - 1 && !passe ? ' pose' : '') + '">' + cube(i, 182, SOL - (i + 1) * H) + '</g>'; if (aidee) for (i = n; i < q.bon; i++) s += '<rect class="vide" x="151" y="' + (SOL - (i + 1) * H) + '" width="62" height="' + H + '" rx="5"/>';
      z.innerHTML = '<div class="puzzle batir' + (passe ? ' franchi' : '') + (q.haut ? ' dresse' : '') + '">' + monde.Exos.svg(q.haut ? 236 : 340, q.haut ? 344 : 226, '<path d="M8 ' + SOL + 'H226" stroke="#b98a4a" stroke-width="5" stroke-linecap="round"/><g class="modele" transform="translate(56 ' + SOL + ')">' + q.modele + '</g>' +
        '<g class="cible' + (aidee && n > q.bon ? ' guide' : '') + '" data-k="-" data-depot="t" role="button" tabindex="0" aria-label="Enlever un cube"><rect class="fond" x="134" y="4" width="94" height="' + (SOL - 2) + '" rx="12"/>' + s + '</g>' +
        (aidee || passe ? '<path class="planche" d="M84 ' + (h - 4) + 'L154 ' + (t - 4) + '"/>' : '') + '<g class="but" transform="translate(180 ' + (t - 42) + ')">' + q.but + '</g><g class="ami" transform="translate(34 ' + (h - 45) + ')"><g>' + q.ami + '</g></g>' +
        '<rect class="tas" x="' + (q.tas[0] - 52) + '" y="' + (q.tas[1] - 56) + '" width="104" height="112" rx="20"/>' + [2, 1].map(function (j) { return n + j < q.max ? cube(n + j, q.tas[0], q.tas[1] - H / 2 + (j - 0.5) * H) : ''; }).join('') + (n < q.max ? '<g class="prochain' + (aidee && n < q.bon ? ' guide' : '') + '" data-g="c" data-k="+" role="button" tabindex="0" aria-label="Poser un cube"><rect class="prise" x="' + (q.tas[0] - 52) + '" y="' + (q.tas[1] - 56) + '" width="104" height="112"/>' + cube(n, q.tas[0], q.tas[1] - H) + '</g>' : '')) + '</div>'; pret(n > 0);
    }
    function mettre(p) { var v = Math.max(0, Math.min(q.max, n + p)); if (v === n || !g.actif()) return; n = v; if (p > 0) g.note(300 + 50 * n, 0, 0.14, 0.1); else g.tic(); m(); }
    g.verifier(function () { var bien = n === q.bon; if (!bien) aidee = true; m(bien); g.juger(bien, function () { n = q.bon; aidee = false; m(true); }); if (!bien) g.conseil('Regarde avec moi. La planche penche. ' + (n < q.bon ? 'Ta tour est trop petite : ajoute.' : 'Ta tour est trop haute : enlève.')); });
    m(); tirable(z, g, function () { mettre(1); glisse = true; setTimeout(function () { glisse = false; }, 40); }); g.toucher(z, function (k) { if (!glisse) mettre(k === '+' ? 1 : -1); });
  };

  G.frapper = function (z, vue, q, g) {
    var n = 0, aidee = false, MAX = q.max || 6;
    function m() { var t = ''; for (var i = 0; i < Math.max(n, aidee ? q.bon : 0); i++) t += '<i class="' + (i < n ? 'ok' : 'vide') + '"></i>'; $('.coups', z).innerHTML = t; $('.gomme', z).disabled = !n; pret(n > 0); }
    z.innerHTML = '<button type="button" class="tape" data-k="+" aria-label="' + q.nom + '">' + q.image + '</button><div class="compteur"><div class="coups" aria-live="polite"></div><button type="button" class="gomme" data-k="-" aria-label="Recommencer"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12a7 7 0 1 0 2.500-5.300M5 4v4h4"/></svg></button></div>';
    g.verifier(function () { aidee = true; g.juger(n === q.bon, function () { n = q.bon; m(); }, function () { n = 0; m(); }); }); m();
    g.toucher(z, function (k, b) { if (k === '-') { n = 0; g.tic(); m(); return; } if (n >= MAX) return; n++; if (q.clair) G.bruit(q.clair, g); else g.coup(); b.classList.remove('frappe'); void b.offsetWidth; b.classList.add('frappe'); if (q.compte && q.compte[n - 1]) g.dire(q.compte[n - 1]); m(); });
  };

  // le collier : les perles déjà enfilées pendent au cou de l'ami, et l'enfant continue
  G.enfiler = function (z, vue, q, g) {
    var i = q.depart, N = q.suite.length, tombe = -1, glisse = false;
    function ou(j) { var a = Math.PI * (0.94 - 0.88 * j / (N - 1)); return (170 + 138 * Math.cos(a)).toFixed(1) + ' ' + (34 + 136 * Math.sin(a)).toFixed(1); }
    function m(neuve) {
      var t = '', j; for (j = 0; j < N; j++) t += '<g transform="translate(' + ou(j) + ')">' + (j < i ? (tombe >= 0 && j % q.pas === i % q.pas ? '<circle class="meme" r="25"/>' : '') + '<g class="perle' + (neuve && j === i - 1 ? ' neuve' : '') + '">' + q.perles[q.suite[j]].v + '</g>' : '<circle class="libre' + (j === i ? ' ici' : '') + '" r="15"/>' + (j === i && tombe >= 0 ? '<g class="chute">' + q.perles[tombe].v + '</g>' : '')) + '</g>';
      z.innerHTML = '<div class="parure" data-depot="c">' + monde.Exos.svg(340, 200, '<path class="ficelle" d="M34 28Q28 170 170 170T306 28"/>' + '<g transform="translate(118 8)">' + q.ami + '</g>' + t) + '</div><div class="perles" role="group" aria-label="Les perles">' + q.perles.map(function (x, k) { return '<button type="button" data-g="' + k + '" data-k="' + k + '" aria-label="' + x.n + '"' + (tombe >= 0 && i < N && k === q.suite[i] ? ' class="guide"' : '') + '>' + monde.Exos.svg(60, 60, '<g transform="translate(30 30) scale(1.3)">' + x.v + '</g>') + '</button>'; }).join('') + '</div>';
    }
    function mettre(k) {
      if (!g.actif() || i >= N) return; if (k !== q.suite[i]) { tombe = k; m(); g.juger(false, function () { i = N; tombe = -1; m(); }); return; }
      tombe = -1; i++; g.note([392, 523, 659][k], 0, 0.3, 0.12); m(true); if (i === N) g.juger(true);
    }
    var pris = 0; z.addEventListener('pointerdown', function (e) { var b = e.target.closest('[data-g]'); if (b) pris = +b.dataset.g; }); m(); tirable(z, g, function () { mettre(pris); glisse = true; setTimeout(function () { glisse = false; }, 40); }); g.toucher(z, function (k) { if (!glisse) mettre(+k); });
  };

  var OREILLE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path class="plein" d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12"/></svg>';

  G.rejouer = function (z, vue, q, g) {
    var i = 0, tour = 0, ecoute = true, trace = false, D = 760;
    z.innerHTML = '<div class="trace"></div><div class="pads n' + q.touches.length + '">' + q.touches.map(function (t, j) { return '<button type="button" class="pad p' + j + '" data-k="' + j + '" aria-label="' + t.n + '">' + t.v + '</button>'; }).join('') + '</div><button type="button" class="encore" data-k="r" aria-label="Encore une fois">' + OREILLE + '</button>';
    function chanter(j) { var t = q.touches[j], b = $('.p' + j, z); if (t.cri) g.dire(t.cri); else g.note(t.f, 0, 0.5, 0.16); b.classList.remove('sonne'); void b.offsetWidth; b.classList.add('sonne'); }
    // la trace : les dessins de la suite ; cachée au premier essai, montrée comme aide ensuite
    function m() { $('.trace', z).innerHTML = q.suite.map(function (j, a) { return '<i class="' + (a < i ? 'ok' : trace && a === i ? 'ici' : '') + '">' + (a < i || trace ? q.touches[j].v : '') + '</i>'; }).join(''); $$('.pad', z).forEach(function (b, j) { b.classList.toggle('guide', trace && !ecoute && q.suite[i] === j); }); z.classList.toggle('atoi', !ecoute); }
    function jouer(dans) { var moi = ++tour; ecoute = true; i = 0; m(); q.suite.forEach(function (j, a) { g.plusTard(function () { if (moi === tour && z.contains($('.pad', z))) chanter(j); }, dans + a * D * (q.lent || 1)); }); g.plusTard(function () { if (moi !== tour) return; ecoute = false; m(); }, dans + q.suite.length * D * (q.lent || 1)); }
    jouer(2300);
    g.toucher(z, function (k) {
      if (k === 'r') { jouer(150); return; } if (ecoute) return; k = +k; chanter(k);
      if (k === q.suite[i]) { i++; m(); if (i === q.suite.length) g.juger(true); return; }
      trace = true; i = 0; m(); g.juger(false, function () { i = q.suite.length; m(); });
    });
  };

  /* ---------- des bruits faits ici, sans fichier : chacun dure moins de deux secondes ---------- */
  var ctx = null;
  G.bruit = function (nom, g) {
    if (g.muet()) return; try {
      ctx = ctx || new (monde.AudioContext || monde.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); var T = ctx.currentTime + 0.03;
      var ton = function (f, t, d, v, forme, vers) { var o = ctx.createOscillator(), a = ctx.createGain(); o.type = forme || 'sine'; o.frequency.setValueAtTime(f, T + t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, T + t + d); a.gain.setValueAtTime(0.0001, T + t); a.gain.exponentialRampToValueAtTime(v, T + t + 0.012); if (forme) a.gain.setValueAtTime(v, T + t + d * 0.75); a.gain.exponentialRampToValueAtTime(0.0001, T + t + d); o.connect(a); a.connect(ctx.destination); o.start(T + t); o.stop(T + t + d + 0.05); };
      var souffle = function (t, d, v, f) { var n = Math.floor(ctx.sampleRate * d), b = ctx.createBuffer(1, n, ctx.sampleRate), x = b.getChannelData(0), s = ctx.createBufferSource(), a = ctx.createGain(), l = ctx.createBiquadFilter(); for (var i = 0; i < n; i++) x[i] = Math.random() * 2 - 1; l.type = 'bandpass'; l.frequency.value = f; l.Q.value = 0.6; s.buffer = b; a.gain.setValueAtTime(0.0001, T + t); a.gain.linearRampToValueAtTime(v, T + t + Math.min(0.2, d / 4)); a.gain.linearRampToValueAtTime(0.0001, T + t + d); s.connect(l); l.connect(a); a.connect(ctx.destination); s.start(T + t); };
      ({
        cloche: function () { [0, 0.8].forEach(function (t, i) { [1, 2, 2.4, 3, 4.2].forEach(function (p, j) { ton((i ? 520 : 660) * p, t, 1.1 - j * 0.15, 0.14 / (j + 1)); }); }); }, coup: function () { [1, 2, 2.4, 3].forEach(function (p, j) { ton(660 * p, 0, 0.8 - j * 0.12, 0.13 / (j + 1)); }); },
        boum: function () { ton(170, 0, 0.26, 0.4, '', 70); souffle(0, 0.07, 0.25, 900); },
        tambour: function () { [0, 0.3, 0.6, 0.75, 0.9].forEach(function (t) { ton(170, t, 0.24, 0.4, '', 70); souffle(t, 0.07, 0.25, 900); }); },
        horloge: function () { [0, 1, 2, 3, 4, 5].forEach(function (i) { ton(i % 2 ? 1500 : 2100, i * 0.32, 0.045, 0.2, 'triangle'); }); },
        voiture: function () { [0, 0.38].forEach(function (t) { ton(415, t, 0.28, 0.06, 'sawtooth'); ton(523, t, 0.28, 0.06, 'sawtooth'); }); },
        trompette: function () { [392, 523, 659, 784].forEach(function (f, i) { ton(f, i * 0.2, i > 2 ? 0.7 : 0.19, 0.08, 'sawtooth'); }); },
        pluie: function () { souffle(0, 1.9, 0.16, 3200); for (var i = 0; i < 16; i++) ton(1800 + Math.random() * 1800, 0.1 + Math.random() * 1.6, 0.04, 0.03); }
      })[nom]();
    } catch (e) { /* pas de son */ }
  };

  G.ecouter = function (z, vue, q, g) {
    z.innerHTML = '<button type="button" class="encore grande" data-k="r" aria-label="Écouter encore">' + OREILLE + '</button><div class="choix n' + q.options.length + '">' + q.options.map(function (o, i) { return '<button type="button" data-k="' + i + '" class="img" aria-label="' + o.n + '">' + o.v + '</button>'; }).join('') + '</div>';
    function jouer() { var b = $('.encore', z); if (!b) return; b.classList.remove('sonne'); void b.offsetWidth; b.classList.add('sonne'); if (q.cri) g.dire(q.cri); else G.bruit(q.son, g); }
    if (q.son) g.plusTard(jouer, 1900);
    g.toucher(z, function (k, b) { if (k === 'r') { jouer(); return; } if (b.disabled) return; var ok = +k === q.bon, montrer = function () { $('.choix [data-k="' + q.bon + '"]', z).classList.add('bon'); }; b.classList.add(ok ? 'bon' : 'faux'); if (!ok) { b.disabled = true; $('.choix [data-k="' + q.bon + '"]', z).classList.add('guide'); } g.juger(ok, montrer); });
  };

  // le doigt n'a pas à être précis : le dessin suit le chemin tant que le doigt reste autour. S'arrêter, lever le doigt, repartir : tout est permis, il n'y a pas d'erreur
  G.suivre = function (z, vue, q, g) {
    var i = 0, tenu = false, N = q.pts.length - 1, L = function (a, b) { return 'M' + q.pts.slice(a, b + 1).map(function (p) { return p.join(' '); }).join('L'); };
    z.innerHTML = '<div class="sentier" role="button" tabindex="0" aria-label="Avancer sur le chemin">' + monde.Exos.svg(q.l, q.h, (q.fond || '') + '<path class="voie" d="' + L(0, N) + '"/><path class="tirets" d="' + L(0, N) + '"/><path class="passe"/><g class="but" transform="translate(' + q.pts[N].join(' ') + ')">' + q.but + '</g><g class="mobile">' + q.mobile + '</g>') + '</div>';
    var s = $('svg', z), boite = $('.sentier', z);
    function m() { $('.mobile', z).setAttribute('transform', 'translate(' + q.pts[i].join(' ') + ')'); $('.passe', z).setAttribute('d', i ? L(0, i) : ''); }
    function aller(j) { if (j <= i) return; var a = i; i = Math.min(N, j); m(); if (Math.floor(i / 12) > Math.floor(a / 12)) g.note(330 + 330 * i / N, 0, 0.12, 0.06); if (i === N) { tenu = false; g.juger(true); } }
    function ou(e) { var p = new DOMPoint(e.clientX, e.clientY).matrixTransform(s.getScreenCTM().inverse()), mieux = -1, d = 40; for (var j = i; j <= Math.min(N, i + 14); j++) { var x = Math.hypot(q.pts[j][0] - p.x, q.pts[j][1] - p.y); if (x <= d) { d = x; mieux = j; } } if (mieux >= N - 8 && Math.hypot(q.pts[N][0] - p.x, q.pts[N][1] - p.y) < 34) mieux = N; if (mieux > i) aller(mieux); }
    boite.addEventListener('pointerdown', function (e) { if (!g.actif()) return; tenu = true; try { boite.setPointerCapture(e.pointerId); } catch (x) { /* tant pis */ } ou(e); });
    boite.addEventListener('pointermove', function (e) { if (tenu && g.actif()) ou(e); }); ['pointerup', 'pointercancel'].forEach(function (n) { boite.addEventListener(n, function () { tenu = false; }); });
    boite.addEventListener('keydown', function (e) { if (g.actif() && /^(Enter| |Arrow(Right|Left|Up|Down))$/.test(e.key)) { e.preventDefault(); aller(i + 8); } }); m();
  };
  G.outils = (G.outils || []).concat(['bruit', 'servir']);
})(typeof window === 'undefined' ? global : window);
