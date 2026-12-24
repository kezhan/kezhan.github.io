// Une chanson, ses niveaux : la partition du niveau choisi s'affiche. « Écouter » la joue et allume chaque note ; « À toi ! » attend que l'enfant
// joue chaque note au piano, l'entend par le micro (oreille.js) et la marque. « En rythme » attend aussi la bonne touche, et juge en plus la durée :
// une boule de Noël saute d'un doigté à l'autre dans le temps écrit, il faut jouer quand elle se pose. Chaque note en rythme allume une lumière du sapin.
(function () {
  var C = window.CHANSON, un = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); };
  var pages = tous('.page'), boutons = tous('.niveau'), ecouter = un('.ecouter'), aToi = un('.a_toi'), enRythme = un('.en_rythme'), balle = un('.balle'), decompte = un('.decompte'), guide = un('.guide'), bravo = un('.bravo'), av = un('.av'), ap = un('.ap'), feuille = un('.feuille');
  var Sc = window.Scene, enPages = false;   // niveaux.js ; enPages : « En rythme » montre une page à la fois, sinon la partition se déroule
  var niveau = 0, page = 0, ctx = null, minuteries = [], oreille = null, etapes = [], rang = 0, ratees = 0, ratee = false;
  var rythme = false, clic = null, frappe = null, ecart = 0, temps = 0.6, tics = [];   // frappe : l'instant de la dernière note jouée ; ecart : le temps écrit jusqu'à la suivante
  var geste = 0, cle = '', lieux = [], signes = [], justesse = [], serie = 0, meilleure = 0, cloches = null, depart = null;   // justesse : une case par note jouée ; depart : le décompte en cours
  var calme = window.matchMedia('(prefers-reduced-motion: reduce)'), couche = window.matchMedia('(orientation: landscape) and (min-width: 820px)');
  var NOMS = ['do', 'do♯', 'ré', 'mi♭', 'mi', 'fa', 'fa♯', 'sol', 'la♭', 'la', 'si♭', 'si'];

  function pagesDe(k) { return pages.filter(function (p) { return p.getAttribute('data-niveau') === String(k); }); }

  // les marges blanches de la feuille imprimée sont retirées : les notes sont plus grandes
  function cadrer(p) {
    var svg = p.querySelector('svg');
    if (!svg || p.cadree) return;
    var b = svg.getBBox(), m = b.width * 0.015;
    if (b.width) { svg.setAttribute('viewBox', [b.x - m, b.y - m, b.width + 2 * m, b.height + 2 * m].join(' ')); p.cadree = true; }
  }

  function montrer(i) {
    var l = pagesDe(niveau);
    page = Math.max(0, Math.min(l.length - 1, i));
    pages.forEach(function (p) { p.hidden = enPages ? p !== l[page] : l.indexOf(p) < 0; });
    feuille.classList.toggle('defile', !enPages);
    if (enPages) cadrer(l[page]); else l.forEach(cadrer);
    un('.tourner').hidden = !enPages || l.length < 2;
    un('.ou').textContent = 'Page ' + (page + 1) + ' sur ' + l.length;
    av.disabled = page === 0; ap.disabled = page === l.length - 1;
  }

  function choisir(k) {
    arreter();
    niveau = Math.max(0, Math.min(C.notes.length - 1, k));
    boutons.forEach(function (b, j) { b.setAttribute('aria-pressed', j === niveau ? 'true' : 'false'); });
    Sc.niveau(niveau);
    try { history.replaceState(null, '', '#' + boutons[niveau].getAttribute('data-adresse')); } catch (e) { /* page ouverte en fichier */ }
    montrer(0); medailles();
  }

  // l'état d'une note dessinée : 'active' (celle à jouer), 'faite', 'aidee' (trouvée après une erreur), ou rien
  var trouves = {};   // le dessin ne change pas : chaque note n'est cherchée qu'une fois
  function dessins(n) { var c = niveau + '-' + n; return trouves[c] = trouves[c] || tous('[data-c="' + niveau + '"][data-n="' + n + '"]'); }
  function allumer(n, etat) {
    dessins(n).forEach(function (e) {
      e.classList.remove('active', 'prete', 'faite', 'aidee', 'non');
      if (etat) e.classList.add(etat);
    });
    Sc.touche(C.notes[niveau][n], etat);
    if (etat !== 'active' && etat !== 'prete') return;
    if (!enPages) { if (C.notes[niveau][n][3] === 0) Sc.suivre(dessins(n)[0]); return; }
    var p = dessins(n)[0].closest('.page'), i = pagesDe(niveau).indexOf(p);
    if (i !== page) montrer(i);
  }
  function eteindre() { tous('.active, .prete, .faite, .aidee, .non').forEach(function (e) { e.classList.remove('active', 'prete', 'faite', 'aidee', 'non'); }); }

  function bouton(b, signe, mot, joue) { b.classList.toggle('joue', joue); b.querySelector('.signe').textContent = signe; b.querySelector('.mot').textContent = mot; }

  function repos() { bouton(aToi, '🎹', 'À toi !', false); bouton(enRythme, '🥁', 'En rythme', false); }

  function arreter(suite) {   // suite : une autre partie commence aussitôt, la pleine page reste
    minuteries.forEach(clearTimeout); minuteries = []; enPages = false;
    if (ctx) { ctx.close(); ctx = null; }
    if (oreille) { oreille.fermer(); oreille = null; }
    bouton(ecouter, '▶', 'Écouter', false); repos();
    if (clic) { clic.close(); clic = null; }
    if (cloches) { cloches.close(); cloches = null; }   // le micro de la partie suivante ne doit pas les entendre
    ranger();
    balle.hidden = true; decompte.hidden = true; guide.hidden = true; bravo.hidden = true; eteindre();
    if (suite !== true) { montrer(page); Sc.fin(); }
  }

  function jouer() {
    var muet = Sc.muet, sortie, v = Sc.vitesse, AC = window.AudioContext || window.webkitAudioContext, fin = 0, t0;
    if (!AC) return;
    arreter(true); Sc.muet = muet; montrer(0); Sc.debut('ecouter');
    ctx = new AC(); sortie = Sc.sortie(ctx); t0 = ctx.currentTime + 0.15;
    bouton(ecouter, '■', 'Arrêter', true);
    C.notes[niveau].forEach(function (n, j) {
      var t = n[0] / v, d = Math.max(n[1], 0.12) / v;
      if (!muet) Sc.son(ctx, sortie, n, t0 + t);
      fin = Math.max(fin, t + d + 0.4);
      minuteries.push(setTimeout(function () { allumer(j, 'active'); }, (t + 0.15) * 1000));
      minuteries.push(setTimeout(function () { allumer(j, 'faite'); }, (t + 0.13 + d) * 1000));
    });
    minuteries.push(setTimeout(arreter, (fin + 0.6) * 1000));
  }

  // « À toi ! » : une étape par moment de la chanson ; la note guidée est la plus haute, les autres mains l'accompagnent
  function aJouer(avecRythme) {
    arreter(true); enPages = avecRythme; montrer(0); rythme = avecRythme; Sc.debut(rythme ? 'rythme' : 'atoi');
    if (rythme) { clic = new (window.AudioContext || window.webkitAudioContext)(); clic.resume(); }   // pendant le toucher, sinon l'iPad le laisse muet
    var parTemps = {};
    C.notes[niveau].forEach(function (n, j) { (parTemps[n[0]] = parTemps[n[0]] || []).push(j); });
    etapes = Object.keys(parTemps).map(Number).sort(function (a, b) { return a - b; }).map(function (t) { return parTemps[t]; });
    if (rythme) installer();
    rang = 0; ratees = 0; frappe = null; ecart = 0; tics = []; un('.battue').innerHTML = '';
    bouton(rythme ? enRythme : aToi, '■', 'Arrêter', true); guide.hidden = false;
    un('.consigne').textContent = 'Autorise le micro pour que je t’entende.'; un('.entendu').textContent = ''; un('.passer').hidden = true;
    var la = oreille = new window.Oreille({ juste: function () { suivante(ratee ? 'aidee' : 'faite', true); }, autre: autre });
    la.ouvrir().then(function () { if (oreille !== la) return; if (rythme) compter(); else commencer(); }, function () {
      if (oreille !== la) return;
      oreille.fermer(); oreille = null; repos(); ranger();
      un('.consigne').textContent = 'Je n’entends rien : le micro est bloqué. Un parent peut l’autoriser dans les réglages du navigateur.';
    });
  }
  function commencer() { un('.passer').hidden = false; etape(); }
  function debut(k) { return C.notes[niveau][etapes[k][0]][0]; }

  // la mesure telle qu'elle est écrite : le chiffrage au début de la partition (C, 2/4, 3/4, 6/8) donne le nombre de temps, les barres de mesure donnent sa durée
  function ecrite() {
    var CHIFFRES = { 'M87 126c': 2, 'M147 479': 3, 'M208 319': 4, 'M166 257': 6, 'M256 283': 8 }, n = C.notes[niveau], deux = n.some(function (x) { return x[3]; }), nombre = 0, debuts = {}, vus = {}, mesure = 0;
    function ou(e) { var v = (e.getAttribute('transform') || '').match(/-?[\d.]+/g) || [0, 0]; return { x: +v[0], y: +v[1] }; }
    pagesDe(niveau).forEach(function (p, i) {
      var barres = [].filter.call(p.querySelectorAll('rect'), function (r) { var h = +r.getAttribute('height'), l = +r.getAttribute('width'); return h > 3.9 && h < 4.15 && l > 0.125 && l < 0.25; }).map(function (r) { return ou(r.parentNode); });
      var portees = barres.map(function (b) { return b.y; }).filter(function (y, j, l) { return l.indexOf(y) === j; }).sort(function (a, b) { return a - b; });
      var signes = [].map.call(p.querySelectorAll('path[transform^="scale(0.0040"]'), function (s) { var q = ou(s.parentNode), d = s.getAttribute('d'); q.c = d.indexOf('M360 25c') ? CHIFFRES[d.slice(0, 8)] : 'C'; return q; }).filter(function (q) { return q.c; });
      signes.forEach(function (a) {
        if (nombre || i) return;
        if (a.c === 'C') nombre = 4;
        else signes.forEach(function (b) { if (!nombre && Math.abs(b.x - a.x) < 0.5 && Math.abs(b.y - a.y - 2) < 0.1) nombre = b.c === 8 && a.c % 3 === 0 ? a.c / 3 : a.c; });
      });
      [].forEach.call(p.querySelectorAll('.tete'), function (e) {
        var q = ou(e.firstElementChild), t = n[e.getAttribute('data-n')][0], portee = 0, c;
        portees.forEach(function (y, j) { if (Math.abs(y - q.y) < Math.abs(portees[portee] - q.y)) portee = j; });
        c = i * 1e4 + (deux ? portee >> 1 : portee) * 100 + barres.filter(function (b) { return b.y === portees[portee] && b.x < q.x; }).length;
        debuts[c] = Math.min(t, c in debuts ? debuts[c] : t);
      });
    });
    Object.keys(debuts).map(Number).sort(function (a, b) { return a - b; }).forEach(function (c, j, l) {   // la durée la plus fréquente, sans la première mesure : une anacrouse est plus courte
      if (j < 2) return;
      var d = (debuts[c] - debuts[l[j - 1]]).toFixed(2);
      (vus[d] = vus[d] || []).push(debuts[c] - debuts[l[j - 1]]);
      if (!mesure || vus[d].length > vus[mesure].length) mesure = d;
    });
    if (!nombre || !mesure) return null;
    mesure = vus[mesure][0];
    if (mesure / nombre < 0.36 && nombre % 2 === 0) nombre /= 2;   // trop vite pour être battu : un temps sur deux
    return { temps: mesure / nombre, nombre: nombre };
  }

  // à défaut, la mesure et ses temps sont retrouvés dans les notes : la main gauche marque les mesures, et les temps sont le découpage que la mélodie suit le mieux
  function battue() {
    var lue = C.battues[niveau];
    if (lue) return lue;
    var deux = C.notes[C.notes.length - 1], ici = etapes.map(function (e, k) { return debut(k); }), basses = deux.filter(function (n) { return n[3]; }).map(function (n) { return n[0]; });
    var la = deux.map(function (n) { return n[0]; }).filter(function (t, i, l) { return l.indexOf(t) === i; }).sort(function (a, b) { return a - b; });
    var vus = {}, mesure = 0, mieux = null;
    basses.slice(1).forEach(function (t, i) { var d = (t - basses[i]).toFixed(1); (vus[d] = vus[d] || []).push(t - basses[i]); });
    Object.keys(vus).forEach(function (d) { if (!mesure || vus[d].length > vus[mesure].length) mesure = d; });
    if (!mesure) return { temps: 0.6, nombre: 4 };
    mesure = vus[mesure][0];
    [4, 3, 2].forEach(function (n) {
      var pas = mesure / n, sur = la.filter(function (t) { var x = (t - basses[0]) / pas; return Math.abs(x - Math.round(x)) * pas < 0.03; }).length;
      var note = 2 * sur / (la.length + (la[la.length - 1] - la[0]) / pas + 1);
      if (pas > 0.36 && pas < 1.03 && (!mieux || note > mieux.note)) mieux = { note: note, temps: pas, nombre: n };
    });
    if (!mieux) return { temps: 0.6, nombre: 4 };
    mieux.temps *= (ici[1] - ici[0]) / (la[1] - la[0]);   // la version 4 ans va parfois moins vite
    return mieux;
  }

  // un battement : si aigu que l'oreille, qui coupe les aigus, ne le prend pas pour le piano
  function tic(t, f) {
    var o = clic.createOscillator(), g = clic.createGain();
    o.frequency.value = f;
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.22, t + 0.008); g.gain.linearRampToValueAtTime(0, t + 0.05);
    o.connect(g); g.connect(clic.destination); o.start(t); o.stop(t + 0.06);
    return o;
  }
  // les battements pendant la note, jusqu'à celui de la suivante ; puis le silence, tant qu'elle n'est pas jouée. Autant de points que de temps à tenir.
  function battre() {
    var n = Math.max(1, Math.round(ecart / temps)), i;
    tics.forEach(function (o) { try { o.stop(); } catch (e) { /* déjà fini */ } });
    tics = [];
    for (i = 1; i * temps < ecart - 0.05; i++) tics.push(tic(clic.currentTime + i * temps, 4200));
    tics.push(tic(clic.currentTime + ecart, 5200));
    un('.battue').innerHTML = '<i></i>'.repeat(n);
  }

  // « 1, 2, 3, 4 » donne la vitesse : la boule rebondit déjà sur la première note, à chaque battement, et porte le chiffre
  function compter() {
    var b = battue(), coups = b.nombre * (b.nombre * b.temps < 1.7 ? 2 : 1), t0 = clic.currentTime + 0.3, i;
    temps = b.temps; depart = { t0: performance.now() + 300, temps: b.temps, nombre: b.nombre };
    un('.consigne').textContent = 'Écoute la vitesse…';
    decompte.innerHTML = [1, 2, 3, 4].slice(0, b.nombre).map(function (x) { return '<i>' + x + '</i>'; }).join('');
    decompte.hidden = false;
    etapes[0].forEach(function (j) { allumer(j, 'prete'); });
    for (i = 0; i < coups; i++) tic(t0 + i * b.temps, i % b.nombre ? 4200 : 5200);
    sauter(oreille);
    minuteries.push(setTimeout(function () { decompte.hidden = true; depart = null; balle.textContent = ''; guide.classList.add('partie'); commencer(); }, (0.3 + coups * b.temps) * 1000));
  }

  // ---- la scène du mode « En rythme » : créée ici, les pages n'en savent rien
  function creer(classe, parent, avant) { var e = document.createElement('div'); e.className = classe; e.setAttribute('aria-hidden', 'true'); parent.insertBefore(e, avant || null); return e; }
  var colonne = creer('colonne', feuille), vol = creer('vol', feuille), traces = creer('traces', feuille), foret = creer('foret', document.body);
  var jauge = creer('jauge', guide, un('.passer')), suite = creer('serie', guide, un('.passer'));
  colonne.hidden = foret.hidden = true;
  jauge.innerHTML = '<span>🐇</span><span class="zone">⭐</span><span>🐢</span><b hidden></b>';

  function installer() {
    document.body.classList.add('en-jeu');
    justesse = []; signes = []; serie = meilleure = 0; cle = ''; depart = null; balle.textContent = ''; balle.className = 'balle';
    jauge.lastChild.hidden = true; suite.innerHTML = ''; guide.classList.remove('partie');
    foret.innerHTML = sapin(); foret.hidden = false; loger();
  }
  function ranger() {
    document.body.classList.remove('en-jeu'); guide.classList.remove('partie');
    colonne.hidden = foret.hidden = true; vol.innerHTML = traces.innerHTML = ''; depart = null;
    tous('.envol').forEach(function (e) { e.remove(); });
  }
  // le sapin se tient sous les commandes, ou sous la partition quand l'écran est en hauteur
  function loger() { (couche.matches ? un('.commandes') : un('.chanson main')).appendChild(foret); }

  // une couleur de la partition, éclaircie pour briller sur le vert
  function couleur(k) { var e = dessins(guidee(k)).filter(function (d) { return d.classList.contains('tete'); })[0]; return e && e.getAttribute('color') || '#1d2340'; }
  function lueur(k) { var v = couleur(k).match(/[\d.]+/g); return v && v.length > 2 ? 'rgb(' + v.slice(0, 3).map(function (x) { return Math.round((+x + (100 - x) * 0.3) * 2.55); }).join(',') + ')' : '#ffd84d'; }

  // le sapin : une ampoule par note, de bas en haut ; une note en rythme l'allume dans sa couleur, une autre laisse une boule de neige
  function sapin() {
    var rangs = [[192, 64], [166, 43], [135, 47], [113, 32], [83, 31], [61, 17]], total = rangs.reduce(function (a, g) { return a + 2 * g[1]; }, 0), n = etapes.length, r = Math.min(6.5, total / n * 0.36), boules = '', fils = '';
    rangs.forEach(function (g) { fils += '<path d="M' + (100 - g[1]) + ' ' + g[0] + 'q' + g[1] + ' 14 ' + 2 * g[1] + ' 0"/>'; });
    for (var k = 0; k < n; k++) {
      var s = (k + 0.5) * total / n, j = 0;
      while (s > 2 * rangs[j][1]) s -= 2 * rangs[j++][1];
      var u = s / rangs[j][1] - 1; if (j % 2) u = -u;
      boules += '<circle class="' + (justesse[k] === undefined ? '' : justesse[k] ? 'luit' : 'neige') + '" cx="' + (100 + u * rangs[j][1]).toFixed(1) + '" cy="' + (rangs[j][0] + 7 * (1 - u * u)).toFixed(1) + '" r="' + r.toFixed(1) + '" style="--c:' + lueur(k) + '"/>';
    }
    return '<svg class="sapin' + (gagne() ? ' gagne' : '') + '" viewBox="0 0 200 236" preserveAspectRatio="xMidYMax meet"><path class="tronc" d="M88 200h24v30h-24z"/>' +
      [[104, 206, 84], [58, 148, 63], [24, 94, 43]].map(function (t) {
        var bas = 'M' + (100 - t[2]) + ' ' + t[1] + 'q' + t[2] + ' 16 ' + 2 * t[2] + ' 0';
        return '<path class="branche" d="' + bas + 'L100 ' + t[0] + 'z"/><path class="givre" d="' + bas + '"/>';
      }).join('') + '<g class="fils">' + fils + '</g>' + boules + '<path class="cime" d="M100 3l5.6 12.2 13.3 1.5-9.9 9 2.7 13.1L100 33l-11.700 6.800 2.700-13.100-9.900-9 13.300-1.500z"/></svg>';
  }
  function justes() { return justesse.filter(Boolean).length; }
  function pourGagner() { return Math.ceil(etapes.length * 0.6 - 1e-9); }   // la deuxième étoile de feter()
  function gagne() { return justes() >= pourGagner(); }

  // la lumière quitte la note et va se poser sur le sapin
  function accrocher(k, bien) {
    var b = foret.querySelectorAll('circle')[k], l = lieux[k], f = feuille.getBoundingClientRect(), v = b.getBoundingClientRect(), fete = serie > 0 && serie % 5 === 0;
    function poser() {
      b.setAttribute('class', bien ? 'luit' : 'neige');
      if (gagne()) foret.firstChild.classList.add('gagne');
      if (fete && bien) { foret.classList.remove('scintille'); void foret.offsetWidth; foret.classList.add('scintille'); }
    }
    if (!bien || !l || calme.matches || !b.animate) { poser(); return; }
    var e = creer('envol', document.body), x = f.left + l.x, y = f.top + l.haut, dx = v.left + v.width / 2 - x, dy = v.top + v.height / 2 - y;
    e.style.cssText = 'left:' + x + 'px;top:' + y + 'px;--taille:' + taille() * 0.45 + 'px;--c:' + lueur(k);
    e.animate([{ transform: 'scale(.4)' }, { transform: 'translate(' + dx * 0.35 + 'px,' + (dy * 0.35 - 50) + 'px) scale(1.3)', offset: 0.4 }, { transform: 'translate(' + dx + 'px,' + dy + 'px) scale(.5)' }], { duration: 650, easing: 'ease-in-out' }).onfinish = function () { e.remove(); poser(); };
  }

  // où se pose la boule : au-dessus du doigté, en remontant depuis la tête de signe en signe, sans franchir les paroles. Elle ne passe ainsi jamais sur les notes.
  function relever() {
    var svg = pagesDe(niveau)[page].querySelector('svg'), s = svg.getBoundingClientRect(), f = feuille.getBoundingClientRect();
    var c = [page, s.left - f.left, s.top - f.top, s.width, s.height].map(Math.round).join();
    if (c === cle) return;
    cle = c; geste = -1; lieux = [];
    var pas = svg.getScreenCTM().a, traits = [].slice.call(svg.querySelectorAll('use, path, rect, line, polygon, text.nom, text:not([font-size^="3.111"])')).map(function (e) {   // sans le titre, masqué pendant la partie
      var r = e.getBoundingClientRect(); return { mot: e.tagName === 'text', g: r.left - f.left, d: r.right - f.left, h: r.top - f.top, b: r.bottom - f.top };
    }).filter(function (r) { return r.d > r.g; });
    etapes.forEach(function (e, k) {
      var tete = dessins(guidee(k)).filter(function (d) { return d.classList.contains('tete'); })[0], r = tete && tete.getBoundingClientRect();
      if (!r || !r.width) return;
      var x = r.left + r.width / 2 - f.left, haut = r.top + r.height / 2 - f.top, bas = haut, g = x - r.width, d = x + r.width, plus = true;
      while (plus) {
        plus = false;
        traits.forEach(function (t) { if (!t.mot && t.d > x - r.width / 2 && t.g < x + r.width / 2 && t.h < haut - 0.5 && t.b > haut - 2.5 * pas) { haut = t.h; plus = true; } });
      }
      e.forEach(function (j) { dessins(j).forEach(function (n) { var q = n.getBoundingClientRect(); bas = Math.max(bas, q.bottom - f.top); g = Math.min(g, q.left - f.left); d = Math.max(d, q.right - f.left); }); });
      var plafond = traits.reduce(function (m, t) { return t.b < haut - 1 && t.d > x - 60 && t.g < x + 60 ? Math.max(m, t.b) : m; }, guide.offsetTop + guide.offsetHeight);
      lieux[k] = { x: x, haut: haut, bas: bas, g: g, d: d, libre: haut - plafond };
    });
    balle.style.setProperty('--taille', taille() + 'px'); traces.style.setProperty('--taille', taille() + 'px');
    traces.innerHTML = '';
    signes.forEach(function (x, k) { marquer(k, x, false); });
  }
  function taille() { return Math.max(15, Math.min(32, feuille.offsetWidth * 0.033)); }
  // la trace laissée au-dessus d'une note jouée : une étoile, le lièvre (trop tôt), la tortue (trop tard) ou un flocon (trouvée après une erreur)
  function marquer(k, signe, neuf) {
    signes[k] = signe;
    if (!signe || !lieux[k]) return;
    var e = creer(neuf ? 'neuf' : '', traces);
    e.textContent = signe; e.style.left = lieux[k].x + 'px'; e.style.top = lieux[k].haut + 'px';
  }

  // le chemin de la boule jusqu'à la note suivante, avec une ampoule par temps à tenir
  function chemin() {
    var t = taille(), vers = lieux[rang], de = lieux[rang - 1], h;
    if (!vers && de && rang === etapes.length) vers = { x: Math.min(feuille.offsetWidth - t, de.x + 4 * t), haut: de.haut, libre: de.libre };   // la dernière note se tient aussi
    if (!vers) return null;
    if (frappe !== null && (!de || de.x >= vers.x)) de = { x: Math.max(t, vers.x - 4 * t), haut: vers.haut, libre: vers.libre };   // nouvelle ligne ou nouvelle page : elle arrive de la marge
    if (!de) de = vers;
    h = Math.max(t * 0.5, Math.min(de.libre - t - 4, vers.libre - t - 4, t * (0.9 + 1.5 * ecart)));
    return { a: [de.x, de.haut - t / 2 - 1], b: [vers.x, vers.haut - t / 2 - 1], c: [(de.x + vers.x) / 2, (de.haut + vers.haut) / 2 - t / 2 - 1 - 2 * h], h: h };
  }
  function entre(a, b, p) { return [a[0] + (b[0] - a[0]) * p, a[1] + (b[1] - a[1]) * p]; }
  function point(l, p) { return entre(entre(l.a, l.c, p), entre(l.c, l.b, p), p); }
  function tracer(l) {
    var n = un('.battue').children.length, ampoules = '', vers = lieux[rang], i, q;
    if (frappe !== null) for (i = 0; i < n; i++) { q = point(l, (i + 0.5) / n); ampoules += '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="' + taille() * (ecart < temps * 0.75 ? 0.13 : 0.19) + '"/>'; }
    vol.innerHTML = '<svg><path class="route" d="M' + l.a + 'Q' + l.c + ' ' + l.b + '"/><path class="fait"/>' + ampoules + '</svg>';
    colonne.hidden = !vers;
    if (vers) colonne.style.cssText = 'left:' + (vers.g - 5) + 'px;top:' + (vers.haut - 3) + 'px;width:' + (vers.d - vers.g + 10) + 'px;height:' + (vers.bas - vers.haut + 6) + 'px';
  }

  // la boule : son vol dure exactement la note, puis elle attend sur la suivante
  function sauter(la) {
    if (!oreille || oreille !== la || !rythme) return;
    requestAnimationFrame(function () { sauter(la); });
    relever();
    var l = chemin(), maintenant = performance.now(), t = frappe === null ? 0 : (maintenant - frappe) / 1000, p = frappe === null ? 1 : Math.min(1, t / ecart), lieu;
    balle.hidden = !l;
    if (!l) { vol.innerHTML = ''; colonne.hidden = true; geste = -1; return; }
    if (geste !== rang) { geste = rang; tracer(l); }
    if (depart) {
      var u = Math.max(0, (maintenant - depart.t0) / 1000 / depart.temps), v = u % 1;
      var dit = maintenant < depart.t0 ? 0 : Math.floor(u) % depart.nombre + 1;
      balle.textContent = dit || '';
      [].forEach.call(decompte.children, function (e, j) { e.className = j + 1 < dit ? 'dit' : j + 1 === dit ? 'dit ici' : ''; });
      lieu = [l.b[0], l.b[1] - (calme.matches ? 0 : 4 * l.h * v * (1 - v))];
    } else {
      if (p >= 1 && etapes[rang]) etapes[rang].forEach(function (j) { if (dessins(j)[0].classList.contains('prete')) allumer(j, 'active'); });
      lieu = calme.matches ? l.b : point(l, p);
      var allumees = function (e, i, liste) { e.classList.toggle('plein', frappe !== null && p * liste.length >= i + 0.5); };
      [].forEach.call(un('.battue').children, allumees); [].forEach.call(vol.querySelectorAll('circle'), allumees);
      if (frappe !== null) vol.querySelector('.fait').setAttribute('d', 'M' + l.a + 'Q' + entre(l.a, l.c, p) + ' ' + point(l, p));
    }
    var fini = rang >= etapes.length, tard = frappe !== null && t > ecart + marge();
    colonne.classList.toggle('maintenant', !depart && p >= 1);
    balle.classList.toggle('attend', !depart && p >= 1 && !fini);
    balle.classList.toggle('dort', tard && !fini);
    balle.style.left = lieu[0] + 'px'; balle.style.top = lieu[1] + 'px';
  }
  function marge() { return Math.max(0.13, Math.min(0.35, ecart * 0.35)); }   // la même que dans mesurer(), pour l'aiguille et la boule endormie

  // après chaque note : l'aiguille entre le lièvre et la tortue, la trace sur la partition, la série, le sapin
  function repondre(k, bien, defaut, retard, jouee) {
    justesse[k] = bien;
    serie = bien ? serie + 1 : 0; meilleure = Math.max(meilleure, serie);
    marquer(k, !jouee ? '' : ratee ? '❄️' : !defaut ? '⭐' : retard < 0 ? '🐇' : '🐢', true);
    var b = jauge.lastChild, x = Math.max(-3, Math.min(3, retard / marge()));
    b.hidden = !jouee || ratee;
    b.style.left = 50 + (Math.abs(x) <= 1 ? x * 13 : (x < 0 ? -1 : 1) * (13 + (Math.abs(x) - 1) * 14)) + '%';
    b.className = defaut ? 'loin' : 'pile'; b.style.animation = 'none'; void b.offsetWidth; b.style.animation = '';
    suite.innerHTML = serie > 1 ? '<span>🔔</span><b>' + serie + '</b>' : '';
    suite.classList.toggle('grande', serie > 0 && serie % 5 === 0);
    balle.classList.toggle('doree', serie >= 5); balle.classList.toggle('magique', serie >= 10);
    vol.classList.toggle('doree', serie >= 5);
    accrocher(k, bien);
  }

  // les étoiles gagnées, gardées dans ce navigateur : elles s'affichent sur le bouton « En rythme »
  function carnet(neuf) {
    var tout = {}, ou = location.pathname.split('/').pop() + '#' + boutons[niveau].getAttribute('data-adresse');
    try {
      tout = JSON.parse(localStorage.getItem('partitions.rythme')) || {};
      if (neuf) { tout[ou] = neuf; localStorage.setItem('partitions.rythme', JSON.stringify(tout)); }
    } catch (e) { /* rangement interdit : pas de souvenir, le jeu marche quand même */ }
    return tout[ou] || tout[ou.replace(/#n([234])$/, function (x, k) { return '#' + ['4', '7', '7-deux'][k - 2]; })] || { etoiles: 0, serie: 0 };   // l'ancien nom du niveau
  }
  function medailles() {
    var m = enRythme.querySelector('.medailles') || enRythme.appendChild(document.createElement('span')), n = carnet().etoiles;
    m.className = 'medailles'; m.setAttribute('aria-hidden', 'true'); m.textContent = '★'.repeat(n); m.hidden = !n;
  }

  // la partie est finie, le micro est fermé : les cloches peuvent sonner
  function sonner(gagnee) {
    var t0 = cloches.currentTime + 0.05;
    (gagnee ? [[0, 79], [0.14, 84], [0.28, 88], [0.42, 91], [0.75, 88], [0.9, 91], [1.05, 96], [1.05, 88]] : [[0, 84], [0.2, 88]]).forEach(function (n) {
      [[1, 0.16], [2.76, 0.05]].forEach(function (h) {
        var o = cloches.createOscillator(), g = cloches.createGain(), t = t0 + n[0];
        o.frequency.value = 440 * Math.pow(2, (n[1] - 69) / 12) * h[0];
        g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(h[1], t + 0.006); g.gain.exponentialRampToValueAtTime(0.001, t + 1.1);
        o.connect(g); g.connect(cloches.destination); o.start(t); o.stop(t + 1.15);
      });
    });
  }
  function illuminer(etoiles) {
    var avant = carnet(), record = meilleure > 1 && meilleure > avant.serie, n = justes(), manque = pourGagner() - n;
    carnet({ etoiles: Math.max(etoiles, avant.etoiles), serie: Math.max(meilleure, avant.serie) }); medailles();
    bravo.classList.add('noel'); bravo.classList.toggle('gagnee', etoiles > 1);
    bravo.innerHTML = '<div class="neige" aria-hidden="true"></div>' + sapin() + '<div class="mots"><p class="etoiles" aria-label="' + etoiles + ' sur 3">' + '<i>★</i>'.repeat(etoiles) + '<i class="vide">★</i>'.repeat(3 - etoiles) + '</p><b>' + (etoiles > 1 ? 'Gagné !' : 'Presque !') + '</b><p>' +
      (n === etapes.length ? 'Toutes les notes en rythme.' : n + (n > 1 ? ' notes' : ' note') + ' sur ' + etapes.length + ' en rythme.') + (etoiles > 1 ? '' : '<br>Encore ' + manque + (manque > 1 ? ' lumières' : ' lumière') + ' et l’étoile du sapin s’allume.') + '</p>' +
      (meilleure > 1 ? '<p class="suite">🔔 ' + meilleure + ' d’affilée' + (record ? ' <span>Record !</span>' : '') + '</p>' : '') + '<button class="encore" type="button"><span aria-hidden="true">🔁</span> Encore !</button>' + (etoiles > 1 ? paquet() : '<button class="reecouter" type="button"><span aria-hidden="true">▶</span> Écouter</button>') + '</div><button class="fermer" type="button" aria-label="Revoir la partition">✕</button>';
    sonner(etoiles > 1);
  }

  // le temps entre deux notes jouées, comparé au temps écrit : le retard du micro est le même pour les deux et s'annule
  function mesurer() {
    var t = performance.now(), d = frappe === null ? 0 : (t - frappe) / 1000 - ecart, marge = Math.max(0.13, Math.min(0.35, ecart * 0.35));
    frappe = t;
    return d < -marge ? 'Trop vite, tiens la note !' : d > marge ? 'Trop tard, suis la balle !' : '';
  }

  function guidee(k) { var n = C.notes[niveau]; return etapes[k].reduce(function (a, b) { return n[b][2] > n[a][2] ? b : a; }); }
  function etape() {
    ratee = false;
    etapes[rang].forEach(function (j) { allumer(j, rythme && rang ? 'prete' : 'active'); });
    var n = C.notes[niveau], g = guidee(rang), deux = n.some(function (x) { return x[3]; });
    un('.consigne').innerHTML = 'Joue <b>' + etapes[rang].slice().sort(function (a, b) { return n[a][2] - n[b][2]; }).map(function (j) { return NOMS[n[j][2] % 12]; }).join(' + ') + '</b>';
    if (rythme) guide.style.setProperty('--note', couleur(rang));
    oreille.attendre(n[g][2], deux);
  }
  function suivante(etat, jouee) {
    var defaut = '', retard = 0;
    if (rang >= etapes.length) return;   // la dernière note se tient encore : la rejouer ne compte plus
    if (rythme) {
      retard = frappe === null ? 0 : (performance.now() - frappe) / 1000 - ecart;
      defaut = mesurer();
      if (!jouee) defaut = '';
      if (defaut) etat = 'aidee';
      repondre(rang, etat === 'faite', defaut, retard, jouee);
      if (ratee && jouee) defaut = 'Trouvé !';   // la bonne touche, après une erreur : la durée n'est pas en cause
      ecart = rang + 1 < etapes.length ? debut(rang + 1) - debut(rang) : C.notes[niveau][guidee(rang)][1];
      battre();
    }
    etapes[rang].forEach(function (j) { allumer(j, etat); });
    if (etat !== 'faite') ratees++;
    un('.entendu').textContent = defaut || (rythme && etat === 'faite' ? 'En rythme !' : '');
    un('.entendu').classList.toggle('bien', rythme && (!defaut || ratee));
    if (++rang < etapes.length) etape();
    else if (rythme) { un('.passer').hidden = true; minuteries.push(setTimeout(feter, ecart * 1000)); }   // la dernière note se tient aussi
    else feter();
  }
  function autre(m) {
    un('.entendu').classList.remove('bien');
    ratee = true;
    if (rythme) { jauge.lastChild.hidden = true; balle.classList.remove('refuse'); void balle.offsetWidth; balle.classList.add('refuse'); }
    un('.entendu').textContent = 'J’entends ' + NOMS[m % 12] + ', essaie encore.';
    etapes[rang].forEach(function (j) { dessins(j).forEach(function (e) { e.classList.remove('non'); void e.getBoundingClientRect(); e.classList.add('non'); }); });
  }
  // Une chanson bien jouée (deux étoiles au moins) pose un paquet dans l'album des Cartes des sciences de l'enfant :
  // ../cartes/paquet.js le fait (absent, la chanson se joue sans), et le bouton de la bannière emmène l'ouvrir.
  if (!window.Paquet) document.head.appendChild(document.createElement('script')).src = '../cartes/paquet.js';
  function paquet() {
    var adresse = window.Paquet ? window.Paquet.donner(niveau < 3 ? '4' : '7') : '';
    return adresse ? '<p><a class="paquet" href="' + adresse + '">🎁 Tu gagnes un paquet de cartes</a></p>' : '';
  }

  function feter() {
    oreille.fermer(); oreille = null; guide.hidden = true; balle.hidden = true;
    if (rythme) bouton(enRythme, '🥁', 'Encore !', false); else bouton(aToi, '🎹', 'Encore !', false);
    cloches = clic; clic = null; ranger(); bravo.classList.remove('noel');
    var justes = etapes.length - ratees, etoiles = justes >= etapes.length * (rythme ? 0.85 : 0.95) ? 3 : justes >= etapes.length * (rythme ? 0.6 : 0.7) ? 2 : 1;   // en rythme, deux étoiles pour gagner
    if (rythme) illuminer(etoiles);
    else bravo.innerHTML = '<p class="etoiles" aria-label="' + etoiles + ' sur 3">' + '<i>★</i>'.repeat(etoiles) + '<i class="vide">★</i>'.repeat(3 - etoiles) + '</p><b>Bravo !</b><p>' +
      (ratees ? justes + (justes > 1 ? ' notes' : ' note') + ' sur ' + etapes.length + ' du premier coup.' : 'Toutes les notes du premier coup.') + '</p>' + (etoiles >= 2 ? paquet() : '');
    if (window.Points) Points.feter(bravo, etoiles, rythme, niveau, etapes.length);
    bravo.hidden = false;
  }

  boutons.forEach(function (b, k) { b.addEventListener('click', function () { choisir(k); }); });
  ecouter.addEventListener('click', function () { if (ctx) arreter(); else jouer(); });
  aToi.addEventListener('click', function () { if (oreille && !rythme) arreter(); else aJouer(false); });
  enRythme.addEventListener('click', function () { if (oreille && rythme) arreter(); else aJouer(true); });
  un('.passer').addEventListener('click', function () { if (oreille) suivante('aidee'); });
  bravo.addEventListener('click', function (e) { if (e.target.closest('.encore')) aJouer(true); else if (e.target.closest('.reecouter')) jouer(); else { bravo.hidden = true; enPages = false; montrer(0); Sc.fin(); } });
  window.addEventListener('resize', function () { if (!foret.hidden) loger(); });
  window.addEventListener('pagehide', arreter);
  document.addEventListener('visibilitychange', function () { if (document.hidden && oreille && rythme) arreter(); });
  av.addEventListener('click', function () { montrer(page - 1); });
  ap.addEventListener('click', function () { montrer(page + 1); });
  document.addEventListener('keydown', function (e) { if (oreille && rythme) return; if (e.key === 'ArrowRight') montrer(page + 1); else if (e.key === 'ArrowLeft') montrer(page - 1); });   // en rythme, la page suit la boule
  var x0 = null;
  feuille.addEventListener('touchstart', function (e) { x0 = e.touches.length === 1 ? e.touches[0].clientX : null; }, { passive: true });
  feuille.addEventListener('touchend', function (e) {
    if (x0 === null) return;
    var dx = e.changedTouches[0].clientX - x0; x0 = null;
    if (Math.abs(dx) > 60 && !(oreille && rythme)) montrer(page + (dx < 0 ? 1 : -1));
  }, { passive: true });
  function duLien() { return Sc.depart(); }
  Sc.jouer = jouer; Sc.arreter = arreter;
  window.addEventListener('hashchange', function () { choisir(duLien()); });
  choisir(duLien());
})();
