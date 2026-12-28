/* Les gestes du français. Même contrat que gestes.js : Gestes.nom(z, vue, question, g).
 *   tambour   bon : un coup par syllabe
 *   fondre    tuiles [lettres], options, bon : pousser les lettres l'une contre l'autre, puis trouver le dessin qui commence pareil
 *   poser     bon [étiquettes, dans l'ordre], tuiles (avec des intrus), cases [« ? » à remplir, ou une lettre muette déjà posée], phrase : écrire un mot, ou ranger une phrase
 *   accorder  mots [[formes]…], depart, bon : toucher un mot le change
 *   relier    gauche, droite, bon [à quelle étiquette de droite va chaque élément de gauche] : on tire un fil du doigt, ou on touche une carte, puis l'autre
 *   ranger    boites, items [{ v, t, b }] : une étiquette à la fois, dans la bonne boite ; seul : la voix ne lit pas les étiquettes ; court : ce qui s'écrit dans la boite
 *   eclair    mot, duree (millisecondes), options, bon : le mot passe, puis on le retrouve ; on peut le revoir autant qu'on veut
 *   lecture   texte, question, options, bon : lire d'une traite, le texte se cache, puis répondre ; on peut relire */
(function (monde) {
  'use strict';
  var G = monde.Gestes;
  function $(s, d) { return d.querySelector(s); }
  function pret(oui) { var b = document.getElementById('ok'); if (b) b.disabled = !oui; }

  G.tambour = function (z, vue, q, g) {
    var n = 0, m = function () { $('.coups', z).innerHTML = [0, 1, 2, 3, 4].map(function (i) { return '<i class="' + (i < n ? 'ok' : '') + '"></i>'; }).join(''); $('.reprendre', z).disabled = !n; pret(n > 0); };
    z.innerHTML = '<button type="button" class="tambour" data-k="+" aria-label="Frapper un coup">' + monde.Exos.image('tambour') + '</button><div class="coups" aria-live="polite"></div>' + G.signe('-', 'Effacer un coup');
    g.verifier(function () { g.juger(n === q.bon, function () { n = q.bon; m(); }, function () { n = 0; m(); }); }); m();
    g.toucher(z, function (k, b) { n = Math.max(0, Math.min(5, n + (k === '+' ? 1 : -1))); if (k === '+') { g.coup(); b.classList.remove('frappe'); void b.offsetWidth; b.classList.add('frappe'); } m(); });
  };

  G.fondre = function (z, vue, q, g) {
    z.innerHTML = '<button type="button" class="wagons" data-k="f" aria-label="Pousser les lettres ensemble">' + q.tuiles.map(function (t) { return '<b>' + t + '</b>'; }).join('') + '</button><div class="choix n' + q.options.length + '">' + q.options.map(function (o, i) { return '<button type="button" class="img" data-k="' + i + '" aria-label="' + o.n + '">' + o.v + '</button>'; }).join('') + '</div>';
    var w = $('.wagons', z), x0 = null; function fondu() { if (!w.classList.contains('fondu')) { w.classList.add('fondu'); g.tic(); } }
    w.addEventListener('pointerdown', function (e) { x0 = e.clientX; }); w.addEventListener('pointermove', function (e) { if (x0 !== null && Math.abs(e.clientX - x0) > 14) fondu(); }); w.addEventListener('pointerup', function () { x0 = null; });
    g.toucher(z, function (k, b) { if (k === 'f') { if (w.classList.contains('fondu') && x0 === null) { w.classList.remove('fondu'); setTimeout(fondu, 260); } else fondu(); return; } if (b.disabled) return; fondu(); var ok = +k === q.bon; b.classList.add(ok ? 'bon' : 'faux'); if (!ok) b.disabled = true; g.juger(ok, function () { $('.choix [data-k="' + q.bon + '"]', z).classList.add('bon'); }); });
  };

  G.poser = function (z, vue, q, g) {
    var cases = q.cases || q.bon.map(function () { return '?'; }), pris = q.bon.map(function () { return -1; });
    function texte(i) { return i < 0 ? '' : q.tuiles[i]; }
    var m = function () {
      var j = -1; z.innerHTML = '<div class="places' + (q.phrase ? ' phrase' : ' lettres') + '">' + cases.map(function (c) { if (c !== '?') return '<span class="muet">' + c + '</span>'; j++; return pris[j] < 0 ? '<span class="place">&nbsp;</span>' : '<button type="button" class="pose" data-k="p' + j + '">' + texte(pris[j]) + '</button>'; }).join('') + '</div><div class="reserve' + (q.phrase ? ' phrase' : ' lettres') + '">' + q.tuiles.map(function (t, i) { return pris.indexOf(i) < 0 ? '<button type="button" data-k="t' + i + '">' + t + '</button>' : ''; }).join('') + '</div>'; pret(pris.indexOf(-1) < 0);
    };
    function mettre() { var libres = q.tuiles.map(function (t, i) { return i; }); pris = q.bon.map(function (b) { for (var i = 0; i < libres.length; i++) if (q.tuiles[libres[i]] === b) return libres.splice(i, 1)[0]; return -1; }); m(); }
    g.verifier(function () {
      var faux = pris.filter(function (p, j) { return texte(p) !== q.bon[j]; }).length; g.juger(!faux, mettre, function () { pris = pris.map(function (p, j) { return texte(p) === q.bon[j] ? p : -1; }); m(); });
      if (faux) g.conseil('Ce qui est resté est bien placé. ' + (q.phrase ? 'Continue la phrase.' : 'Écoute encore le mot, et continue.'));
    }); m();
    // une réponse écrite à la main (a-la-main.js) : le mot entier ; ce qui est juste depuis le début prend sa place dans les cases
    z.ecrit = function (t) {
      var i = 0, bon = 0, ok; cases.every(function (c) { var x = c === '?' ? q.bon[bon] : c; if (t.substr(i, x.length) !== x) return false; i += x.length; if (c === '?') bon++; return true; }); ok = bon === q.bon.length && i === t.length;
      if (ok) mettre(); g.juger(ok, mettre, function () { mettre(); pris = pris.map(function (p, j) { return j < bon ? p : -1; }); m(); }); if (!ok) g.conseil(bon ? 'Le début est juste. Écoute encore le mot, et continue.' : 'Écoute encore le mot, et écris-le doucement.');
    };
    g.toucher(z, function (k) { var i = +k.slice(1), j; if (k[0] === 'p') pris[i] = -1; else { j = pris.indexOf(-1); if (j < 0) return; pris[j] = i; } g.tic(); var garde = z.contains(document.activeElement); m(); if (garde && document.activeElement === document.body) { var f = z.querySelector('.reserve [data-k="t' + (k[0] === 'p' ? -1 : i) + '"]') || z.querySelector('.reserve button') || z.querySelector('.pose'); if (f) f.focus({ preventScroll: true }); } });      // l'étiquette partie, le clavier passe à la suivante
  };

  var TOURNE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M8 9l4-4 4 4M8 15l4 4 4-4"/></svg>';
  G.accorder = function (z, vue, q, g) {
    var c = q.depart.slice(), m = function () { z.innerHTML = '<div class="accords">' + q.mots.map(function (f, i) { return f.length > 1 ? '<button type="button" data-k="' + i + '">' + f[c[i]] + TOURNE + '</button>' : '<span>' + f[0] + '</span>'; }).join('') + '</div>'; };
    g.verifier(function () { g.juger(c.join() === q.bon.join(), function () { c = q.bon.slice(); m(); }); if (c.join() !== q.bon.join()) g.conseil(q.piste || 'Regarde chaque mot : va-t-il avec les autres ?'); }); m();
    g.toucher(z, function (k) { c[+k] = (c[+k] + 1) % q.mots[+k].length; g.tic(); m(); var b = $('[data-k="' + k + '"]', z); if (b) b.focus({ preventScroll: true }); });
  };

  // tirer un fil du doigt, d'une attache jusqu'à une carte d'en face ; sans bouger, c'est un simple toucher. debut(carte), fin(carte, carte d'en face)
  function tirerFil(z, g, debut, fin) {
    var o = null, S = 'http://www.w3.org/2000/svg';
    function vise(e) { var c = document.elementFromPoint(e.clientX, e.clientY); c = c && c.closest('[data-depot]'); return c && z.contains(c) && c.dataset.depot[0] !== o.k[0] ? c : null; }
    function lacher(e, rien) {
      if (!o) return; var x = o, c = x.fil && !rien ? vise(e) : null; o = null; if (!x.fil) return; x.fil.remove(); if (x.vu) x.vu.classList.remove('vise'); x.b.classList.remove('tire'); z.dataset.glisse = '1'; setTimeout(function () { delete z.dataset.glisse; }, 0); if (c) fin(x.k, c.dataset.depot);
    }
    z.addEventListener('pointerdown', function (e) { var b = e.target.closest('[data-depot]'); if (o || !b || b.disabled || !g.actif()) return; o = { b: b, k: b.dataset.depot, x: e.clientX, y: e.clientY, id: e.pointerId }; });
    z.addEventListener('pointermove', function (e) {
      if (!o || e.pointerId !== o.id) return; if (!o.fil) { if (Math.hypot(e.clientX - o.x, e.clientY - o.y) < 9) return; o.svg = $('.relier > svg', z); o.fil = document.createElementNS(S, 'path'); o.fil.setAttribute('class', 'tendu' + (o.k[0] === 'g' ? ' trait' + o.k[1] : '')); o.svg.appendChild(o.fil); o.b.classList.add('tire'); debut(o.k); try { z.setPointerCapture(e.pointerId); } catch (x) { /* souris déjà relâchée */ } }
      var R = o.svg.getBoundingClientRect(), B = o.b.getBoundingClientRect(), a = o.k[0] === 'g' ? 0 : 100, c = (B.top + B.height / 2 - R.top) / R.height * 100, x = (e.clientX - R.left) / R.width * 100, y = (e.clientY - R.top) / R.height * 100, v = vise(e), n = function (t) { return t.toFixed(2); };
      if (v !== o.vu) { if (o.vu) o.vu.classList.remove('vise'); if (v) v.classList.add('vise'); o.vu = v; }
      if (v) { var V = v.getBoundingClientRect(); x = 100 - a; y = (V.top + V.height / 2 - R.top) / R.height * 100; }      // près d'une carte, le fil s'y accroche déjà
      o.fil.setAttribute('d', 'M' + a + ' ' + n(c) + 'C' + n(a + (x - a) * 0.4) + ' ' + n(c + 5) + ' ' + n(a + (x - a) * 0.6) + ' ' + n(y + 5) + ' ' + n(x) + ' ' + n(y)); e.preventDefault();
    });
    z.addEventListener('touchmove', function (e) { if (o && o.fil && e.cancelable) e.preventDefault(); }, { passive: false });
    z.addEventListener('pointerup', function (e) { if (o && e.pointerId === o.id) lacher(e); }); z.addEventListener('pointercancel', function (e) { lacher(e, true); });
    z.addEventListener('click', function (e) { if (z.dataset.glisse) { e.stopImmediatePropagation(); e.preventDefault(); } }, true);
  }

  G.relier = function (z, vue, q, g) {
    var liens = q.gauche.map(function () { return -1; }), choisi = null, N = q.gauche.length;
    function bout(o, k, c) { return '<button type="button" data-k="' + k + '" class="' + c + (o.v ? ' img' : '') + (choisi === k ? ' choisi' : '') + '"' + (o.n ? ' aria-label="' + o.n + '"' : '') + (k[0] === 'g' ? ' data-g="' + k + '"' : '') + ' data-depot="' + k + '">' + (o.v || uni(o.t)) + '<i class="attache' + (k[0] === 'g' ? ' fil' + k[1] : '') + '"></i></button>'; }
    function uni(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/([A-Za-zÀ-ÿœ])-(?=[A-Za-zÀ-ÿœ])/g, '$1-\u2060'); }      // rien ne se coupe avant un point d'interrogation ni sur un trait d'union, à chaque nouveau dessin
    // un vrai fil, un peu détendu, d'une attache à l'autre (x et y en parts de l'entre-deux) ; un élément pas encore relié laisse pendre le début du sien
    function fil(c, a, x, b) { return '<path class="' + c + '" d="M0 ' + a.toFixed(2) + 'C' + (x * 0.4).toFixed(2) + ' ' + (a + 5).toFixed(2) + ' ' + (x * 0.6).toFixed(2) + ' ' + (b + 5).toFixed(2) + ' ' + x.toFixed(2) + ' ' + b.toFixed(2) + '"/>'; }
    function rang(i) { return (i + 0.5) * 100 / N; }
    var m = function () {
      z.innerHTML = '<div class="relier"><div>' + q.gauche.map(function (o, i) { return bout(o, 'g' + i, liens[i] < 0 ? '' : 'lien' + i); }).join('') + '</div><svg viewBox="0 0 100 100" preserveAspectRatio="none" aria-hidden="true">' + liens.map(function (d, i) { return d < 0 ? '<path class="bout trait' + i + '" d="M0 ' + rang(i).toFixed(2) + 'c7 0 7 5 14 4s7-5 12-3"/>' : fil('trait' + i, rang(i), 100, rang(d)); }).join('') + '</svg><div>' + q.droite.map(function (o, j) { var i = liens.indexOf(j); return bout(o, 'd' + j, i < 0 ? '' : 'lien' + i); }).join('') + '</div></div>'; pret(liens.indexOf(-1) < 0); $('.relier', z).classList.toggle('defile', document.documentElement.scrollHeight > document.documentElement.clientHeight + 1);
    };
    g.verifier(function () { var faux = liens.filter(function (d, i) { return d !== q.bon[i]; }).length; g.juger(!faux, function () { liens = q.bon.slice(); m(); }, function () { liens = liens.map(function (d, i) { return d === q.bon[i] ? d : -1; }); m(); }); if (faux) g.conseil('Les traits qui restent sont justes. Cherche les autres.'); }); m();
    function lier(a, b) { liens = liens.map(function (d, x) { return x === a || d === b ? -1 : d; }); liens[a] = b; choisi = null; }
    tirerFil(z, g, function (k) { var o = q[k[0] === 'g' ? 'gauche' : 'droite'][+k[1]]; if (o.dit) g.dire(o.dit); }, function (k, l) { lier(+(k[0] === 'g' ? k : l)[1], +(k[0] === 'g' ? l : k)[1]); g.tic(); m(); });
    g.toucher(z, function (k) {
      var i = +k[1], o = q[k[0] === 'g' ? 'gauche' : 'droite'][i]; g.tic();
      if (choisi && choisi[0] !== k[0]) { var a = k[0] === 'g' ? i : +choisi[1], b = k[0] === 'g' ? +choisi[1] : i; lier(a, b); } else choisi = choisi === k ? null : k;
      m(); if (o.dit && choisi) g.dire(o.dit); if (liens.indexOf(-1) >= 0) { var f = $('[data-k="' + k + '"]', z); if (f) f.focus({ preventScroll: true }); }
    });
  };

  G.ranger = function (z, vue, q, g) {
    var ou = q.items.map(function () { return -1; }), ordre = [], dit = -1;
    var m = function () {
      var i = ou.indexOf(-1), o = q.items[i]; z.innerHTML = '<p class="etiquette' + (o && o.v ? ' img' : '') + '"' + (o ? ' data-g="' + i + '"' : '') + '>' + (o ? (o.v || '') + '<b>' + o.t + '</b>' : 'Tout est rangé.') + '</p><div class="boites n' + q.boites.length + '">' + q.boites.map(function (b, j) { return '<button type="button" data-k="' + j + '" data-depot="' + j + '"><b>' + b.replace('personnification', 'personni&shy;fication') + '</b><span>' + q.items.filter(function (x, a) { return ou[a] === j; }).map(function (x) { return x.v || '<em>' + (x.court || x.t) + '</em>'; }).join('') + '</span></button>'; }).join('') + '</div>' + G.signe('x', 'Reprendre le dernier', !ordre.length);
      pret(i < 0); if (o && !q.seul && dit >= 0 && dit !== i) g.dire(o.dit || o.t); dit = i;
    };
    g.verifier(function () { var faux = q.items.filter(function (o, i) { return ou[i] !== o.b; }).length; if (faux) dit = -1; g.juger(!faux, function () { ou = q.items.map(function (o) { return o.b; }); m(); }, function () { q.items.forEach(function (o, i) { if (ou[i] !== o.b) { ou[i] = -1; ordre = ordre.filter(function (x) { return x !== i; }); } }); m(); }); if (faux) g.conseil(faux > 1 ? faux + ' étiquettes ne sont pas à leur place. Range-les encore.' : 'Une étiquette n’est pas à sa place. Range-la encore.'); }); m();
    g.toucher(z, function (k) { var i = ou.indexOf(-1); if (k === 'x') { if (ordre.length) ou[ordre.pop()] = -1; } else if (i >= 0) { ou[i] = +k; ordre.push(i); } g.tic(); G.garderPlace(z, k, m); }); G.glissable(z, g, function (i, d) { if (d === null || ou[+i] >= 0) return; ou[+i] = +d; ordre.push(+i); g.tic(); m(); });
  };

  function choisir(z, q, g, k, b, montrer) { if (b.disabled) return; var ok = +k === q.bon; b.classList.add(ok ? 'bon' : 'faux'); if (!ok) b.disabled = true; g.juger(ok, function () { $('.choix [data-k="' + q.bon + '"]', z).classList.add('bon'); if (montrer) montrer(); }); if (ok && montrer) montrer(); }
  function reponses(q) { return '<div class="choix n' + q.options.length + (q.options.some(function (o) { return !o.v && o.t.length > 14; }) ? ' longs' : '') + '">' + q.options.map(function (o, i) { return '<button type="button" data-k="' + i + '"' + (o.v ? ' class="img" aria-label="' + o.n + '"' : '') + '>' + (o.v || o.t) + '</button>'; }).join('') + '</div>'; }

  G.eclair = function (z, vue, q, g) {
    z.innerHTML = '<div class="ciel" aria-live="off">' + monde.Exos.image('eclair-orage') + '<b></b></div><button type="button" class="volet" data-k="v">' + (q.montre || 'Montre-moi le mot') + '</button>' + reponses(q); z.classList.add('avant');
    var ciel = $('.ciel', z), volet = $('.volet', z), tour = 0;
    function voir(oui) { $('b', ciel).textContent = oui ? q.mot : ''; ciel.classList.toggle('vu', oui); }
    g.toucher(z, function (k, b) {
      if (k !== 'v') { tour++; voir(false); choisir(z, q, g, k, b, function () { voir(true); }); return; }
      var moi = ++tour; g.tic(); voir(true); volet.disabled = true;
      g.plusTard(function () { if (moi !== tour) return; voir(false); z.classList.remove('avant'); volet.disabled = false; volet.textContent = 'Encore une fois'; }, q.duree);
    });
  };

  G.lecture = function (z, vue, q, g) {
    var dit = document.getElementById('dit'), debut = Date.now(), temps = 0, mots = q.texte.split(/\s+/).filter(function (m) { return /[a-zà-ÿœ0-9]/i.test(m); }).length;
    z.innerHTML = '<div class="page1"><div class="texte"><p>' + monde.Exos.fr.insec(q.texte) + '</p></div><button type="button" class="btn" data-k="f">J’ai fini de lire</button></div><div class="page2"><p class="chrono"></p>' + reponses(q) + '<button type="button" class="reprendre" data-k="r">Relire le texte</button></div>'; z.classList.add('avant');
    g.toucher(z, function (k, b) {
      if (k === 'f') { if (!temps) temps = Math.round((Date.now() - debut) / 1000); $('.chrono', z).textContent = temps > 4 ? 'Tu as lu ' + mots + ' mots en ' + temps + ' secondes.' : ''; z.classList.remove('avant'); dit.textContent = q.question.replace(/ \?/, '\u00a0?'); g.tic(); g.dire(q.question); }
      else if (k === 'r') { z.classList.add('avant'); dit.textContent = q.dit; g.tic(); }
      else choisir(z, q, g, k, b);
    });
  };
})(typeof window === 'undefined' ? global : window);
