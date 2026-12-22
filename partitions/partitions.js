// Une chanson, ses niveaux : la partition du niveau choisi s'affiche. « Écouter » la joue et allume chaque note ; « À toi ! » attend que l'enfant
// joue chaque note au piano, l'entend par le micro (oreille.js) et la marque.
(function () {
  var C = window.CHANSON, un = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); };
  var pages = tous('.page'), boutons = tous('.niveau'), ecouter = un('.ecouter'), aToi = un('.a_toi'), guide = un('.guide'), bravo = un('.bravo'), av = un('.av'), ap = un('.ap'), feuille = un('.feuille');
  var niveau = 0, page = 0, ctx = null, minuteries = [], oreille = null, etapes = [], rang = 0, ratees = 0, ratee = false;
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
    pages.forEach(function (p) { p.hidden = p !== l[page]; });
    cadrer(l[page]);
    un('.tourner').hidden = l.length < 2;
    un('.ou').textContent = 'Page ' + (page + 1) + ' sur ' + l.length;
    av.disabled = page === 0; ap.disabled = page === l.length - 1;
  }

  function choisir(k) {
    arreter();
    niveau = Math.max(0, Math.min(C.notes.length - 1, k));
    boutons.forEach(function (b, j) { b.setAttribute('aria-pressed', j === niveau ? 'true' : 'false'); });
    try { history.replaceState(null, '', '#' + boutons[niveau].getAttribute('data-adresse')); } catch (e) { /* page ouverte en fichier */ }
    montrer(0);
  }

  // l'état d'une note dessinée : 'active' (celle à jouer), 'faite', 'aidee' (trouvée après une erreur), ou rien
  function dessins(n) { return tous('[data-c="' + niveau + '"][data-n="' + n + '"]'); }
  function allumer(n, etat) {
    dessins(n).forEach(function (e) {
      e.classList.remove('active', 'faite', 'aidee', 'non');
      if (etat) e.classList.add(etat);
    });
    if (etat !== 'active') return;
    var p = dessins(n)[0].closest('.page'), i = pagesDe(niveau).indexOf(p);
    if (i !== page) montrer(i);
  }
  function eteindre() { tous('.active, .faite, .aidee, .non').forEach(function (e) { e.classList.remove('active', 'faite', 'aidee', 'non'); }); }

  function bouton(b, signe, mot, joue) { b.classList.toggle('joue', joue); b.querySelector('.signe').textContent = signe; b.querySelector('.mot').textContent = mot; }

  function arreter() {
    minuteries.forEach(clearTimeout); minuteries = [];
    if (ctx) { ctx.close(); ctx = null; }
    if (oreille) { oreille.fermer(); oreille = null; }
    bouton(ecouter, '▶', 'Écouter', false); bouton(aToi, '🎹', 'À toi !', false);
    guide.hidden = true; bravo.hidden = true; eteindre();
  }

  function jouer() {
    var AC = window.AudioContext || window.webkitAudioContext, fin = 0, t0;
    if (!AC) return;
    arreter(); montrer(0);
    ctx = new AC(); t0 = ctx.currentTime + 0.15;
    bouton(ecouter, '■', 'Arrêter', true);
    C.notes[niveau].forEach(function (n, j) {
      var o = ctx.createOscillator(), g = ctx.createGain(), t = t0 + n[0], d = Math.max(n[1], 0.12);
      o.type = 'triangle'; o.frequency.value = 440 * Math.pow(2, (n[2] - 69) / 12);
      g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.28, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + d + 0.25);
      o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + d + 0.3); fin = Math.max(fin, n[0] + d + 0.4);
      minuteries.push(setTimeout(function () { allumer(j, 'active'); }, (n[0] + 0.15) * 1000));
      minuteries.push(setTimeout(function () { allumer(j, 'faite'); }, (n[0] + 0.1 + d) * 1000));
    });
    minuteries.push(setTimeout(arreter, (fin + 0.6) * 1000));
  }

  // « À toi ! » : une étape par moment de la chanson ; la note guidée est la plus haute, les autres mains l'accompagnent
  function aJouer() {
    arreter(); montrer(0);
    var parTemps = {};
    C.notes[niveau].forEach(function (n, j) { (parTemps[n[0]] = parTemps[n[0]] || []).push(j); });
    etapes = Object.keys(parTemps).map(Number).sort(function (a, b) { return a - b; }).map(function (t) { return parTemps[t]; });
    rang = 0; ratees = 0;
    bouton(aToi, '■', 'Arrêter', true); guide.hidden = false;
    un('.consigne').textContent = 'Autorise le micro pour que je t’entende.'; un('.entendu').textContent = ''; un('.passer').hidden = true;
    var la = oreille = new window.Oreille({ juste: function () { suivante(ratee ? 'aidee' : 'faite'); }, autre: autre });
    la.ouvrir().then(function () { if (oreille === la) { un('.passer').hidden = false; etape(); } }, function () {
      if (oreille !== la) return;
      oreille.fermer(); oreille = null; bouton(aToi, '🎹', 'À toi !', false);
      un('.consigne').textContent = 'Je n’entends rien : le micro est bloqué. Un parent peut l’autoriser dans les réglages du navigateur.';
    });
  }
  function guidee() { var n = C.notes[niveau]; return etapes[rang].reduce(function (a, b) { return n[b][2] > n[a][2] ? b : a; }); }
  function etape() {
    ratee = false;
    etapes[rang].forEach(function (j) { allumer(j, 'active'); });
    var n = C.notes[niveau], g = guidee(), deux = n.some(function (x) { return x[3]; });
    un('.consigne').innerHTML = 'Joue <b>' + etapes[rang].slice().sort(function (a, b) { return n[a][2] - n[b][2]; }).map(function (j) { return NOMS[n[j][2] % 12]; }).join(' + ') + '</b>';
    oreille.attendre(n[g][2], deux);
  }
  function suivante(etat) {
    etapes[rang].forEach(function (j) { allumer(j, etat); });
    if (etat !== 'faite') ratees++;
    un('.entendu').textContent = '';
    if (++rang < etapes.length) etape(); else feter();
  }
  function autre(m) {
    ratee = true;
    un('.entendu').textContent = 'J’entends ' + NOMS[m % 12] + ', essaie encore.';
    etapes[rang].forEach(function (j) { dessins(j).forEach(function (e) { e.classList.remove('non'); void e.getBoundingClientRect(); e.classList.add('non'); }); });
  }
  // Une chanson bien jouée (deux étoiles au moins) pose un paquet dans l'album des Cartes des sciences de l'enfant :
  // ../cartes/paquet.js le fait (absent, la chanson se joue sans), et le bouton de la bannière emmène l'ouvrir.
  document.head.appendChild(document.createElement('script')).src = '../cartes/paquet.js';
  function paquet() {
    var adresse = window.Paquet ? window.Paquet.donner(boutons[niveau].getAttribute('data-adresse').charAt(0)) : '';
    return adresse ? '<p><a class="paquet" href="' + adresse + '">🎁 Tu gagnes un paquet de cartes</a></p>' : '';
  }

  function feter() {
    oreille.fermer(); oreille = null; guide.hidden = true; bouton(aToi, '🎹', 'Encore !', false);
    var justes = etapes.length - ratees, etoiles = justes >= etapes.length * 0.95 ? 3 : justes >= etapes.length * 0.7 ? 2 : 1;
    bravo.innerHTML = '<p class="etoiles" aria-label="' + etoiles + ' sur 3">' + '<i>★</i>'.repeat(etoiles) + '<i class="vide">★</i>'.repeat(3 - etoiles) + '</p><b>Bravo !</b><p>' +
      (ratees ? justes + ' notes sur ' + etapes.length + ' du premier coup.' : 'Toutes les notes du premier coup.') + '</p>' + (etoiles >= 2 ? paquet() : '');
    bravo.hidden = false;
  }

  boutons.forEach(function (b, k) { b.addEventListener('click', function () { choisir(k); }); });
  ecouter.addEventListener('click', function () { if (ctx) arreter(); else jouer(); });
  aToi.addEventListener('click', function () { if (oreille) arreter(); else aJouer(); });
  un('.passer').addEventListener('click', function () { if (oreille) suivante('aidee'); });
  bravo.addEventListener('click', function () { bravo.hidden = true; });
  window.addEventListener('pagehide', arreter);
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
  function duLien() { return Math.max(0, boutons.map(function (b) { return b.getAttribute('data-adresse'); }).indexOf(location.hash.slice(1))); }
  window.addEventListener('hashchange', function () { choisir(duLien()); });
  choisir(duLien());
})();
