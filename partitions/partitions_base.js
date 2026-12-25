// Une chanson, ses niveaux : la partition du niveau choisi s'affiche. « Écouter » la joue et allume chaque note ; « À toi ! » attend que l'enfant
// joue chaque note au piano, l'entend par le micro (oreille.js) et la marque. « En rythme » attend aussi la bonne touche, et juge en plus la durée :
// une balle saute d'une note à l'autre dans le temps écrit, il faut jouer quand elle se pose.
(function () {
  var C = window.CHANSON, un = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); };
  var pages = tous('.page'), boutons = tous('.niveau'), ecouter = un('.ecouter'), aToi = un('.a_toi'), enRythme = un('.en_rythme'), balle = un('.balle'), decompte = un('.decompte'), guide = un('.guide'), bravo = un('.bravo'), av = un('.av'), ap = un('.ap'), feuille = un('.feuille');
  var Sc = window.Scene, enPages = false;   // niveaux.js ; enPages : « En rythme » montre une page à la fois, sinon la partition se déroule
  var niveau = 0, page = 0, ctx = null, minuteries = [], oreille = null, etapes = [], rang = 0, ratees = 0, ratee = false;
  var rythme = false, clic = null, frappe = null, ecart = 0, temps = 0.6, tics = [];   // frappe : l'instant de la dernière note jouée ; ecart : le temps écrit jusqu'à la suivante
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
    montrer(0);
  }

  // l'état d'une note dessinée : 'active' (celle à jouer), 'faite', 'aidee' (trouvée après une erreur), ou rien
  function dessins(n) { return tous('[data-c="' + niveau + '"][data-n="' + n + '"]'); }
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
    rang = 0; ratees = 0; frappe = null; ecart = 0; tics = []; un('.battue').innerHTML = '';
    bouton(rythme ? enRythme : aToi, '■', 'Arrêter', true); guide.hidden = false;
    un('.consigne').textContent = 'Autorise le micro pour que je t’entende.'; un('.entendu').textContent = ''; un('.passer').hidden = true;
    var la = oreille = new window.Oreille({ juste: function () { suivante(ratee ? 'aidee' : 'faite', true); }, autre: autre });
    la.ouvrir().then(function () { if (oreille !== la) return; if (rythme) compter(); else commencer(); }, function () {
      if (oreille !== la) return;
      oreille.fermer(); oreille = null; repos();
      un('.consigne').textContent = 'Je n’entends rien : le micro est bloqué. Un parent peut l’autoriser dans les réglages du navigateur.';
    });
  }
  function commencer() { un('.passer').hidden = false; etape(); }
  function debut(k) { return C.notes[niveau][etapes[k][0]][0]; }

  // la mesure et ses temps, retrouvés dans les notes : la main gauche marque les mesures, et les temps sont le découpage que la mélodie suit le mieux
  function battue() {
    if (C.battues) return { temps: C.battues[niveau].temps, nombre: C.battues[niveau].nombre };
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

  // « 1, 2, 3, 4 » donne la vitesse
  function compter() {
    var b = battue(), coups = b.nombre * (b.nombre * b.temps < 1.7 ? 2 : 1), t0 = clic.currentTime + 0.3, i;
    temps = b.temps;
    un('.consigne').textContent = 'Écoute la vitesse…';
    etapes[0].forEach(function (j) { allumer(j, 'prete'); });
    function coup(i) {
      tic(t0 + i * b.temps, i % b.nombre ? 4200 : 5200);
      minuteries.push(setTimeout(function () { decompte.textContent = i % b.nombre + 1; decompte.hidden = false; }, (0.3 + i * b.temps) * 1000));
    }
    for (i = 0; i < coups; i++) coup(i);
    minuteries.push(setTimeout(function () { decompte.hidden = true; commencer(); requestAnimationFrame(sauter); }, (0.3 + coups * b.temps) * 1000));
  }

  function lieu(k) {
    var e = etapes[k] && dessins(guidee(k)).filter(function (d) { return d.classList.contains('tete'); })[0], r = e && e.getBoundingClientRect(), f = feuille.getBoundingClientRect();
    return r && r.width ? { x: r.left + r.width / 2 - f.left, y: r.top - f.top } : null;
  }
  // la balle : son vol dure exactement la note, puis elle attend sur la suivante
  function sauter() {
    if (!oreille || !rythme) return;
    requestAnimationFrame(sauter);
    var vers = lieu(rang), de = lieu(rang - 1);
    balle.hidden = !vers;
    if (!vers) return;
    var p = frappe === null ? 1 : Math.min(1, (performance.now() - frappe) / 1000 / ecart), haut = Math.min(90, 30 + 50 * ecart);
    if (!de || Math.abs(de.y - vers.y) > 120) de = { x: vers.x, y: vers.y };   // la note d'avant est sur une autre ligne ou une autre page
    if (p >= 1 && etapes[rang]) etapes[rang].forEach(function (j) { if (dessins(j)[0].classList.contains('prete')) allumer(j, 'active'); });
    tous('.battue i').forEach(function (e, i, l) { e.classList.toggle('plein', frappe !== null && p * l.length >= i + (p < 1 ? 0 : 1)); });
    balle.classList.toggle('attend', p >= 1);
    balle.style.left = de.x + (vers.x - de.x) * p + 'px';
    balle.style.top = de.y + (vers.y - de.y) * p - 4 * haut * p * (1 - p) + 'px';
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
    oreille.attendre(n[g][2], deux);
  }
  function suivante(etat, jouee) {
    var defaut = '';
    if (rythme) {
      defaut = mesurer();
      if (!jouee) defaut = '';
      if (defaut) etat = 'aidee';
      ecart = rang + 1 < etapes.length ? debut(rang + 1) - debut(rang) : C.notes[niveau][guidee(rang)][1];
      battre();
    }
    etapes[rang].forEach(function (j) { allumer(j, etat); });
    if (etat !== 'faite') ratees++;
    un('.entendu').textContent = defaut || (rythme && etat === 'faite' ? 'En rythme !' : '');
    un('.entendu').classList.toggle('bien', rythme && !defaut);
    if (++rang < etapes.length) etape();
    else if (rythme) { un('.passer').hidden = true; minuteries.push(setTimeout(feter, ecart * 1000)); }   // la dernière note se tient aussi
    else feter();
  }
  function autre(m) {
    un('.entendu').classList.remove('bien');
    ratee = true;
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
    if (clic) { clic.close(); clic = null; }
    var justes = etapes.length - ratees, etoiles = justes >= etapes.length * (rythme ? 0.85 : 0.95) ? 3 : justes >= etapes.length * (rythme ? 0.6 : 0.7) ? 2 : 1;   // en rythme, deux étoiles pour gagner
    bravo.innerHTML = '<p class="etoiles" aria-label="' + etoiles + ' sur 3">' + '<i>★</i>'.repeat(etoiles) + '<i class="vide">★</i>'.repeat(3 - etoiles) + '</p><b>' + (!rythme ? 'Bravo !' : etoiles > 1 ? 'Gagné !' : 'Presque !') + '</b><p>' +
      (rythme ? (ratees ? justes + ' notes sur ' + etapes.length + ' en rythme.' : 'Toutes les notes en rythme.') + (etoiles > 1 ? '' : ' Écoute la chanson, puis recommence.') :
        ratees ? justes + ' notes sur ' + etapes.length + ' du premier coup.' : 'Toutes les notes du premier coup.') + '</p>' + (etoiles >= 2 ? paquet() : '');
    if (window.Points) Points.feter(bravo, etoiles, rythme, niveau, etapes.length);
    bravo.hidden = false;
  }

  boutons.forEach(function (b, k) { b.addEventListener('click', function () { choisir(k); }); });
  ecouter.addEventListener('click', function () { if (ctx) arreter(); else jouer(); });
  aToi.addEventListener('click', function () { if (oreille && !rythme) arreter(); else aJouer(false); });
  enRythme.addEventListener('click', function () { if (oreille && rythme) arreter(); else aJouer(true); });
  un('.passer').addEventListener('click', function () { if (oreille) suivante('aidee'); });
  bravo.addEventListener('click', function () { { bravo.hidden = true; enPages = false; montrer(0); Sc.fin(); } });
  window.addEventListener('pagehide', arreter);
  document.addEventListener('visibilitychange', function () { if (document.hidden && oreille && rythme) arreter(); });
  av.addEventListener('click', function () { montrer(page - 1); });
  ap.addEventListener('click', function () { montrer(page + 1); });
  document.addEventListener('keydown', function (e) { if (e.key === 'ArrowRight') montrer(page + 1); else if (e.key === 'ArrowLeft') montrer(page - 1); });
  var x0 = null;
  feuille.addEventListener('touchstart', function (e) { x0 = e.touches.length === 1 ? e.touches[0].clientX : null; }, { passive: true });
  feuille.addEventListener('touchend', function (e) {
    if (x0 === null) return;
    var dx = e.changedTouches[0].clientX - x0; x0 = null;
    if (Math.abs(dx) > 60) montrer(page + (dx < 0 ? 1 : -1));
  }, { passive: true });
  function duLien() { return Sc.depart(); }
  Sc.jouer = jouer; Sc.arreter = arreter;
  window.addEventListener('hashchange', function () { choisir(duLien()); });
  choisir(duLien());
})();
