/* « Le temps » : une rivière qu'on descend, du Big Bang jusqu'à l'enfant. Les étapes sont dans epoques.js, les personnes dans geants.js.
 * Une horloge range toute l'histoire dans une seule journée ; « Qui est arrivé d'abord ? » fait comparer, puis ranger. */
(function () {
  'use strict';
  var $ = function (q) { return document.querySelector(q); }, T = window.EPOQUES, G = window.GEANTS, J = window.Joueurs, AN = 2026, UNIVERS = 13.8e9, piste = $('#piste'), riviere = $('#riviere');
  var L = [], parCle = {}, choisie = null, ici = 0;
  function ech(t) { return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }).replace(/ ([;:!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function epoqueDe(age) { var a = AN - age; return a < 500 ? 'cites' : a < 1470 ? 'milieu' : a < 1900 ? 'savants' : 'hier'; }
  Object.keys(T.etapes).forEach(function (k) { var e = T.etapes[k]; L.push({ k: k, ep: e[0], age: e[1], quand: e[2], nom: e[3], texte: e[4], plus: e[5], jeu: e[6], source: e[7] }); });
  Object.keys(G.gens).forEach(function (k) { var g = G.gens[k], j = (g[4] || []).filter(function (x) { return x.indexOf('j:') === 0; })[0]; L.push({ k: 'g:' + k, gens: k, ep: epoqueDe(AN - g[1]), age: AN - g[1], quand: g[2], nom: g[0], texte: g[3], jeu: j && j.slice(2) }); });
  var rang = {}; T.epoques.forEach(function (e, i) { rang[e[0]] = i; });
  L.sort(function (a, b) { return rang[a.ep] - rang[b.ep] || b.age - a.age; }); L.forEach(function (x, i) { x.i = i; parCle[x.k] = x; });
  function image(x) { if (x.gens) return '<img src="visages/' + x.gens + '.webp" alt="" loading="lazy">'; return window.DESSINS_TEMPS(x.k) || '<img src="' + (T.images[x.k] ? '../cartes/images/' + T.images[x.k] : 'temps/' + x.k) + '.webp" alt="" loading="lazy">'; }

  // ---- l'horloge : l'univers entier en vingt-quatre heures
  function heure(age) { return 86400 * (1 - age / UNIVERS); }
  function dire(age) {
    var r = 86400 - heure(age), s = Math.floor(heure(age)), h = Math.floor(s / 3600), m = Math.floor(s % 3600 / 60);
    if (r > 60) return h ? h + ' h ' + (m < 10 ? '0' : '') + m : m ? 'minuit et ' + m + ' minutes' : 'minuit pile'; if (r >= 1.5) return Math.round(r) + ' secondes avant minuit';
    return r > 0.1 ? 'moins d’une demi-seconde avant minuit' : 'le dernier clin d’œil avant minuit';
  }
  function horloge(age) { var s = heure(age), a = s / 43200 * 360, b = s % 3600 / 10, i, t = ''; for (i = 0; i < 12; i++) t += '<path d="M50 8v7" transform="rotate(' + i * 30 + ' 50 50)"/>'; return '<svg class="horloge" viewBox="0 0 100 100" aria-hidden="true"><circle cx="50" cy="50" r="46"/>' + t + '<path class="h" d="M50 50V28" transform="rotate(' + a + ' 50 50)"/><path class="m" d="M50 50V16" transform="rotate(' + b + ' 50 50)"/><circle class="o" cx="50" cy="50" r="4"/></svg>'; }

  // ---- la rivière
  function dureeDite(n) { return n >= 1e9 ? String(Math.round(n / 1e8) / 10).replace('.', ',') + ' milliards d’années' : n >= 1e6 ? Math.round(n / 1e6) + ' millions d’années' : n >= 1000 ? (Math.round(n / 1000)).toLocaleString('fr-FR') + ' 000 ans' : Math.max(1, Math.round(n / 10) * 10) + ' ans'; }
  function poser() {
    var garde = L[0].x && L[ici].k, H = innerHeight, bas = H < 460, grand = innerWidth >= 700 && H >= 700, l = bas ? 132 : innerWidth < 600 ? 150 : grand ? 212 : 172, x = bas ? 20 : 30, h = '', fonds = '', pts = [], haut = bas ? 62 : 118, place = H - haut - (bas ? 58 : 84), carte = bas ? 172 : grand ? 262 : 214, jeu = Math.max(0, place - carte);
    T.epoques.forEach(function (e, n) {
      var l0 = L.filter(function (y) { return y.ep === e[0]; }), debut = x, plaque = bas ? 196 : 236;
      h += '<section class="plaque" data-ep="' + e[0] + '" style="left:' + (x + 8) + 'px;width:' + plaque + 'px"><h2>' + ech(e[1]) + '</h2><p>' + ech(e[4]) + '</p><small>' + ech('Ici, on traverse ' + dureeDite(l0[0].age - (n < 6 ? L.filter(function (y) { return y.ep === T.epoques[n + 1][0]; })[0].age : 0)) + '.') + '</small></section>'; pts.push([x + plaque / 2, haut + place * 0.62]); x += plaque + 30;
      l0.forEach(function (y, k) { var dy = (k % 2 ? 1 : 0) * Math.min(jeu, carte - 24) + (jeu > carte - 24 ? (jeu - carte + 24) / 2 : 0), t = haut + dy; y.x = x + l / 2; h += '<button type="button" class="etape' + (y.gens ? ' gens' : '') + '" data-k="' + y.k + '" style="left:' + x + 'px;top:' + t + 'px;width:' + (l - 10) + 'px;height:' + (carte - 10) + 'px"><span class="vue">' + image(y) + '</span><b>' + ech(y.nom) + '</b><small>' + ech(y.quand) + '</small></button>'; pts.push([x + l / 2, t + carte * 0.45]); x += l * (jeu > 150 ? 0.86 : 1); });
      x += l * 0.3 + 14; fonds += '<div class="fond" style="left:' + debut + 'px;width:' + (x - debut + (n === 6 ? 330 : 0)) + 'px;background:linear-gradient(' + e[2] + ',' + e[3] + ')"></div>';
    });
    var j = J && J.courant && J.courant(); h += '<section class="moi" style="left:' + x + 'px"><b>Et maintenant, ' + ech(j && j.nom || 'toi') + '</b><p>Des milliards d’années ont coulé jusqu’à toi. Que vas-tu ajouter à la rivière ?</p><a class="gros or" href="../cartes/evolution.html">Ce que je sais déjà</a></section>'; pts.push([x + 140, haut + place * 0.5]); x += 330;
    var d = 'M-40 ' + pts[0][1], i, a, b; for (i = 0; i < pts.length; i++) { a = pts[i - 1] || [-40, pts[0][1]]; b = pts[i]; var m = (a[0] + b[0]) / 2; d += ' C' + m + ' ' + a[1] + ' ' + m + ' ' + b[1] + ' ' + b[0] + ' ' + b[1]; }
    riviere.style.width = x + 'px'; riviere.innerHTML = fonds + '<svg class="eau" width="' + x + '" height="' + H + '" aria-hidden="true"><path class="bord" d="' + d + '"/><path class="fil" d="' + d + '"/><path class="flot" d="' + d + '"/></svg>' + h;
    if (garde && parCle[garde].x) piste.scrollLeft = parCle[garde].x - innerWidth / 2; suivre();
  }
  function suivre() { var m = piste.scrollLeft + innerWidth / 2, p = 0; L.forEach(function (x, i) { if (Math.abs(x.x - m) < Math.abs(L[p].x - m)) p = i; }); if (piste.scrollLeft < 40) p = 0; ici = p; var x = L[p]; $('#cadran').innerHTML = horloge(x.age) + '<span><small>Si tout tenait en un jour</small><b>' + ech(dire(x.age)) + '</b></span>'; document.querySelectorAll('#epoques button').forEach(function (b) { var o = b.dataset.ep === x.ep; if (o && b.getAttribute('aria-pressed') !== 'true') b.parentNode.scrollTo({ left: b.offsetLeft - innerWidth / 2 + b.offsetWidth / 2, behavior: 'smooth' }); b.setAttribute('aria-pressed', o); }); }
  var calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
  function aller(x) { piste.scrollTo({ left: x, behavior: calme ? 'auto' : 'smooth' }); }
  $('#epoques').innerHTML = T.epoques.map(function (e) { return '<button type="button" data-ep="' + e[0] + '" aria-pressed="false">' + ech(e[1]) + '</button>'; }).join('');
  $('#epoques').onclick = function (e) { var b = e.target.closest('button'); if (b) aller(document.querySelector('.plaque[data-ep="' + b.dataset.ep + '"]').offsetLeft - 14); };
  var bat = 0; piste.addEventListener('scroll', function () { if (!bat) { bat = 1; requestAnimationFrame(function () { bat = 0; suivre(); }); } }, { passive: true });
  piste.addEventListener('wheel', function (e) { if (Math.abs(e.deltaY) > Math.abs(e.deltaX)) { piste.scrollLeft += e.deltaY; e.preventDefault(); } }, { passive: false });
  var pris = null, bouge = 0; piste.addEventListener('pointerdown', function (e) { if (e.pointerType === 'mouse') { pris = [e.clientX, piste.scrollLeft]; bouge = 0; } }); addEventListener('pointermove', function (e) { if (pris) { bouge = Math.max(bouge, Math.abs(e.clientX - pris[0])); piste.scrollLeft = pris[1] - e.clientX + pris[0]; } }); addEventListener('pointerup', function () { pris = null; });
  riviere.onclick = function (e) { var b = e.target.closest('.etape'); if (b && bouge < 8) ouvrir(b.dataset.k); bouge = 0; };

  // ---- une étape de près
  var parler = window.VOIX.dire, taire = window.VOIX.taire, RIVIERE = 'La rivière du temps. Glisse pour avancer, et touche une étape.'; window.VOIX.suite(RIVIERE);
  function ditEtape(x) { return x.nom + '. ' + x.quand + '. ' + x.texte + ' ' + (x.plus || '') + ' Si toute l’histoire tenait en un jour, il serait ' + dire(x.age).replace(' h ', ' heures ').replace(/^1 heures/, '1 heure').replace(/heures 0(\d)/, 'heures $1').replace(/ 0$| 00$/, '') + '.'; }
  function ouvrir(k) {
    var x = parCle[k], f = $('#fiche'), fils = ''; choisie = k; if (x.gens) G.suites.forEach(function (s) { var a = s[0] === x.gens, b = s[1] === x.gens, o = a ? s[1] : s[0]; if (a || b) fils += '<li><button type="button" data-va="g:' + o + '"><img src="visages/' + o + '.webp" alt=""><span><b>' + (a ? 'Après : ' : 'Avant : ') + ech(G.gens[o][0]) + '</b><small>' + ech(s[2]) + '</small></span></button></li>'; });
    f.innerHTML = '<div class="grande">' + image(x) + '</div><div class="dit"><p class="quand">' + ech(x.quand) + '</p><h1>' + ech(x.nom) + '</h1><p>' + ech(x.texte) + '</p>' + (x.plus ? '<p class="plus">' + ech(x.plus) + '</p>' : '') + '<p class="jour">' + horloge(x.age) + '<span>Si toute l’histoire tenait en un jour&nbsp;: <b>' + ech(dire(x.age)) + '</b></span></p>' + (fils ? '<ul class="fils">' + fils + '</ul>' : '') +
      '<div class="boutons"><button type="button" class="gros" data-fait="avant" aria-label="Étape d’avant"' + (x.i ? '' : ' disabled') + '>‹</button><button type="button" class="gros" data-fait="ecouter">Écouter</button>' + (x.jeu ? '<a class="gros or" href="../' + x.jeu + (/\.html/.test(x.jeu) ? '' : '/') + '">Jouer</a>' : '') + '<button type="button" class="gros" data-fait="apres" aria-label="Étape d’après"' + (x.i < L.length - 1 ? '' : ' disabled') + '>›</button></div>' + (x.source ? '<p class="source"><a href="' + x.source + '" target="_blank" rel="noopener">D’où on le sait</a></p>' : '') + '</div><button type="button" class="rond fermer" data-fait="fermer" aria-label="Fermer">×</button>';
    f.hidden = false; f.scrollTop = 0; aller(x.x - innerWidth / 2); parler(ditEtape(x));
  }
  $('#fiche').onclick = function (e) { var b = e.target.closest('button'); if (!b) return; var x = parCle[choisie], f = b.dataset.fait; if (b.dataset.va) { taire(); return ouvrir(b.dataset.va); } if (f === 'ecouter') return parler(ditEtape(x)); taire(); if (f === 'fermer') { $('#fiche').hidden = true; window.VOIX.suite(RIVIERE); } else ouvrir(L[x.i + (f === 'avant' ? -1 : 1)].k); };

  // ---- le jeu : lequel est arrivé d'abord ? puis ranger trois, quatre étapes
  var CLE = 'univers-temps', partie = null; function memoire() { try { return JSON.parse(localStorage.getItem(CLE) || '{}') || {}; } catch (e) { return {}; } } function qui() { var j = J && J.courant && J.courant(); return j && j.id || '-'; }
  function niveau(n) { var m = memoire(); if (n != null) { m[qui()] = n; try { localStorage.setItem(CLE, JSON.stringify(m)); } catch (e) { /* sans mémoire */ } } return m[qui()] || 1; }
  function hasard(n) { return Math.floor(Math.random() * n); }
  function tirer(n, niv) {      // assez loin l'un de l'autre au début, plus proches ensuite
    var P = L.filter(function (x) { return !x.gens || niv >= 4; }), r = niv <= 1 ? 4 : niv === 2 ? 2 : niv === 3 ? 1.5 : 1.12, l = [], essai = 0;
    while (l.length < n && essai++ < 4000) { var x = P[hasard(P.length)]; if (l.every(function (y) { return Math.max(x.age, y.age) / Math.min(x.age, y.age) >= r; }) && (partie.vus.indexOf(x.k) < 0 || essai > 600)) l.push(x); if (essai % 1000 === 0) l = []; }
    l.forEach(function (x) { partie.vus.push(x.k); }); return l;
  }
  function jouer() { taire(); $('#fiche').hidden = true; partie = { n: 0, bons: 0, suite: 0, vus: [], niv: niveau() }; $('#jeu').hidden = false; manche(); }
  function manche() {
    if (partie.n >= 8) return fin(); partie.n++; var niv = partie.niv, range = niv >= 2 && partie.n % 2 === 0, l = tirer(range ? Math.min(4, 2 + Math.ceil(niv / 2)) : 2, niv); partie.l = l; partie.ordre = []; partie.range = range; partie.fait = false; partie.faux = false; partie.bon = l.slice().sort(function (a, b) { return b.age - a.age; }).map(function (x) { return x.k; });
    $('#jeu').innerHTML = '<p class="compte">' + partie.n + ' sur 8</p><h1>' + ech(range ? 'Range du plus ancien au plus récent' : 'Qui est arrivé d’abord ?') + '</h1><div class="choix n' + l.length + '">' + l.map(function (x) { return '<button type="button" data-k="' + x.k + '"><span class="vue">' + image(x) + '</span><b>' + ech(x.nom) + '</b><small>&nbsp;</small></button>'; }).join('') + '</div><div class="suite" aria-live="polite"></div><button type="button" class="rond fermer" data-fait="quitter" aria-label="Fermer">×</button>'; parler(range ? 'Range du plus ancien au plus récent : ' + l.map(function (x) { return x.nom; }).join(', ') + '.' : 'Qui est arrivé d’abord ? ' + l[0].nom + ', ou ' + l[1].nom + ' ?');
  }
  $('#jeu').onclick = function (e) {
    var b = e.target.closest('button'); if (!b) return; if (b.dataset.fait === 'quitter') { taire(); $('#jeu').hidden = true; window.VOIX.suite(RIVIERE); return; } if (b.dataset.fait === 'suite') return manche(); if (b.dataset.fait === 'encore') return jouer(); if (!b.dataset.k || partie.fait || b.disabled) return;
    var veut = partie.bon[partie.ordre.length], juste = b.dataset.k === veut;
    if (partie.range) { if (!juste) { partie.faux = true; b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); $('#jeu .suite').innerHTML = '<p>' + ech('Pas encore : quelque chose est plus ancien.') + '</p>'; parler('Pas encore : quelque chose est plus ancien.'); return; } b.disabled = true; b.classList.add('oui'); partie.ordre.push(veut); b.querySelector('small').textContent = partie.ordre.length + '. ' + parCle[veut].quand; $('#jeu .suite').innerHTML = ''; if (partie.ordre.length < partie.bon.length) return; juste = !partie.faux; }
    partie.fait = true; $('#jeu').querySelectorAll('.choix button').forEach(function (c, i) { c.disabled = true; if (!partie.range) { c.querySelector('small').textContent = parCle[c.dataset.k].quand; c.classList.add(c.dataset.k === partie.bon[0] ? 'oui' : 'apres'); } });
    if (juste) { partie.bons++; partie.suite++; if (J && J.points) J.points(3); if (partie.suite >= 3 && partie.niv < 6) { partie.niv++; partie.suite = 0; niveau(partie.niv); } } else { partie.suite = 0; if (partie.niv > 1 && ++partie.rates > 2) { partie.niv--; partie.rates = 0; niveau(partie.niv); } }
    var a = parCle[partie.bon[0]], z = parCle[partie.bon[partie.bon.length - 1]]; $('#jeu .suite').innerHTML = '<p><b>' + (juste ? 'Oui !' : partie.range ? 'Rangé, en t’y reprenant.' : 'C’était l’autre.') + '</b> ' + ech('Entre les deux bouts, il y a ' + dureeDite(a.age - z.age) + '.') + '</p><button type="button" class="gros or" data-fait="suite">Suite</button>'; parler((partie.range ? juste ? 'Oui ! ' : 'Rangé, en t’y reprenant. ' : (juste ? 'Oui ! ' : 'C’était l’autre. ') + a.nom + ' est arrivé d’abord. ') + 'Entre les deux bouts, il y a ' + dureeDite(a.age - z.age).replace(/[\s\u00a0\u202f](?=\d{3})/g, '') + '. Touche « Suite ».');
  };
  function fin() { $('#jeu').innerHTML = '<h1>' + partie.bons + ' sur 8 du premier coup</h1><p class="bilan">' + ech(partie.bons >= 6 ? 'Tu voyages très bien dans le temps.' : 'Remonte la rivière et regarde les dates, puis reviens.') + '</p><div class="boutons"><button type="button" class="gros or" data-fait="encore">Encore</button><button type="button" class="gros" data-fait="quitter">Retour à la rivière</button></div>'; parler(partie.bons + ' sur 8 du premier coup. ' + (partie.bons >= 6 ? 'Tu voyages très bien dans le temps.' : 'Remonte la rivière et regarde les dates, puis reviens.') + ' Touche « Encore », ou « Retour à la rivière ».'); }
  $('#jouer').onclick = jouer;
  addEventListener('keydown', function (e) { if (e.key === 'Escape') { taire(); if (!$('#jeu').hidden) $('#jeu').hidden = true; else $('#fiche').hidden = true; } });
  document.addEventListener('joueur', poser); var t = 0; addEventListener('resize', function () { clearTimeout(t); t = setTimeout(poser, 120); });
  window.Temps = { L: L, aller: ouvrir, partie: function () { return partie; }, dire: dire, heure: heure }; poser(); var ancre = decodeURIComponent(location.hash.slice(1)); if (parCle[ancre]) setTimeout(function () { ouvrir(ancre); }, 60);
})();
