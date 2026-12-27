// L'album : un classeur dont on tourne les pages. Une carte gagnée se voit en entier, les autres en silhouette.
(function () {
  'use strict';
  var A = Album, classeur = A.un('.classeur'), ou = A.un('.ou'), avant = A.un('.avant'), apres = A.un('.apres-page'), ouvrir = A.un('.ouvrir');
  var sorte = 'perso', page = 0, parPage = 1, pret = false;
  try { sorte = sessionStorage.getItem('cartes-sorte') || 'perso'; } catch (e) { /* sans mémoire */ }

  // Les cartes gagnées d'abord, puis celles qui restent à gagner, chacune dans l'ordre de son numéro.
  function liste() {
    var a = A.lire().cartes, t = sorte === 'perso' ? A.persos : A.atouts;
    return t.filter(function (c) { return a[c.id]; }).concat(t.filter(function (c) { return !a[c.id]; }));
  }

  // Combien de cartes tiennent sur l'écran : la plus grande page dont les cartes se lisent (260 px de large, la taille
  // où la carte montre sa description ; 150 sur un téléphone, debout ou couché, où l'on ouvre la carte pour la lire).
  function mesurer() {
    var l = classeur.clientWidth, h = classeur.clientHeight, e = 10, mieux = { n: 0, cols: 1, large: 0 }, mini = l < 500 || h < 330 ? 150 : 260;
    for (var rangs = 1; rangs <= 5; rangs++) for (var cols = 1; cols <= 8; cols++) {
      var large = Math.floor(Math.min((h - (rangs - 1) * e) / rangs * 5 / 7, (l - (cols - 1) * e) / cols)), n = rangs * cols;
      if ((large >= mini || n === 1) && (n > mieux.n || (n === mieux.n && large > mieux.large))) mieux = { n: n, cols: cols, large: large };
    }
    parPage = mieux.n;
    classeur.style.gridTemplateColumns = 'repeat(' + mieux.cols + ', ' + mieux.large + 'px)';
  }

  function montrer() {
    var a = A.lire(), cartes = liste(), pages = Math.ceil(cartes.length / parPage);
    page = Math.max(0, Math.min(page, pages - 1));
    classeur.innerHTML = cartes.slice(page * parPage, (page + 1) * parPage).map(function (c) { return A.carte(c, { cachee: !a.cartes[c.id] }); }).join('');
    A.tous('.carte', classeur).forEach(function (e) {      // au clavier aussi, une carte s'ouvre
      var c = A.parId[e.dataset.id];
      e.tabIndex = 0; e.setAttribute('role', 'button'); e.setAttribute('aria-label', a.cartes[c.id] ? c.nom + ', voir la carte' : 'Carte n° ' + c.numero + ', à gagner');
    });
    ou.textContent = (page + 1) + ' / ' + pages;
    avant.disabled = page === 0; apres.disabled = page === pages - 1;
    A.tous('.sortes button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.sorte === sorte)); });
    A.un('.compte').textContent = CARTES.filter(function (c) { return a.cartes[c.id]; }).length + ' sur ' + CARTES.length;
    ouvrir.hidden = !a.paquets;
    ouvrir.textContent = '🎁 Ouvrir' + (a.paquets > 1 ? ' (' + a.paquets + ')' : '');
    ouvrir.classList.toggle('a-ouvrir', !!a.paquets);
  }

  function fiche(c) {
    var gagnee = !!A.lire().cartes[c.id], f = document.createElement('div');
    f.className = 'fiche';
    f.innerHTML = '<div class="grande">' + A.carte(c, { cachee: !gagnee }) + '</div><div class="savoir">' +
      (gagnee ? '<p class="lu">' + (c.decrit ? A.echappe(c.decrit) + ' ' : '') + A.echappe(c.fait) + '</p>' : '<h2>Carte n° ' + c.numero + '</h2><p>' + (c.gagne ? 'Cette personne se gagne en comprenant : ' + A.echappe(Evoluer.nomEtape(c.gagne)) + '.' : 'Pas encore gagnée. Elle se gagne dans un paquet' + (Dos.jeux(c).length ? ', ou en jouant à ' + A.echappe(Dos.jeux(c).slice(0, 2).map(function (e) { return '« ' + e.nom + ' »'; }).join(' ou à ')) : '') + '.') + '</p>') +
      '<div class="boutons">' + (gagnee || A.age() === '4' ? '<button type="button" class="rond ecoute" aria-label="Écouter">🔊</button>' : '') + (gagnee || c.gagne ? (Evoluer.lien(c) ? '<a class="gros or" href="' + Evoluer.lien(c) + '" style="display:inline-flex;align-items:center;text-decoration:none">' + (!gagnee ? 'Comprendre' : c.etage && c.etage[0] === c.etage[1] - 1 ? 'Son histoire' : c.sorte === 'perso' && Tresors.a(c.id, 0) ? 'Ses trésors' : 'Faire évoluer') + '</a>' : '') : '<a class="gros or" href="defi.html" style="display:inline-flex;align-items:center;text-decoration:none">Défi</a>') +
      '<button type="button" class="gros fermer">Fermer</button>' +
      (gagnee ? '<a class="source" href="' + A.echappe(c.source) + '" target="_blank" rel="noopener">Source : ' + (/wikipedia\.org/.test(c.source) ? 'Wikipédia' : /guinness/.test(c.source) ? 'Guinness World Records' : /nationalgeographic/.test(c.source) ? 'National Geographic' : 'le site') + '</a>' : '') + '</div>' + Dos.html(c) + '</div>';
    function fermer() { A.taire(); quitter(); }
    var dit = gagnee ? A.carteDite(c) + (A.age() === '4' ? ' Pour fermer, touche le bouton bleu.' : '') : 'Cette carte n’est pas encore gagnée. Touche le grand bouton jaune : réussis un défi pour ouvrir un paquet. Pour fermer, touche le bouton bleu.';
    var quitter = A.fenetre(f, gagnee ? c.nom : 'Carte à gagner', fermer);
    A.un('.fermer', f).focus({ preventScroll: true }); A.ecran(dit);
    f.addEventListener('click', function (e) {
      if (e.target.closest('.ecoute')) A.redire(dit);
      else if (e.target === f || e.target.closest('.fermer')) fermer();
    });
  }

  function tourner(d) { page += d; montrer(); }
  avant.addEventListener('click', function () { tourner(-1); });
  apres.addEventListener('click', function () { tourner(1); });
  A.tous('.sortes button').forEach(function (b) {
    b.addEventListener('click', function () {
      sorte = b.dataset.sorte; page = 0;
      try { sessionStorage.setItem('cartes-sorte', sorte); } catch (e) { /* sans mémoire */ }
      montrer();
    });
  });
  var x0 = null, glisse = false;   // glisser du doigt tourne la page, sans ouvrir la carte touchée
  classeur.addEventListener('click', function (e) {
    var c = e.target.closest('.carte');
    if (glisse) glisse = false; else if (c) fiche(A.parId[c.dataset.id]);
  });
  classeur.addEventListener('keydown', function (e) {
    var c = e.target.closest('.carte');
    if (c && (e.key === 'Enter' || e.key === ' ')) { e.preventDefault(); fiche(A.parId[c.dataset.id]); }
  });
  classeur.addEventListener('pointerdown', function (e) { x0 = e.clientX; });
  classeur.addEventListener('pointerup', function (e) {
    if (x0 !== null && Math.abs(e.clientX - x0) > 70) { glisse = true; if (e.clientX < x0 ? !apres.disabled : !avant.disabled) tourner(e.clientX < x0 ? 1 : -1); }
    x0 = null;
  });
  ouvrir.addEventListener('click', function () { A.ouvrir(montrer); });
  window.addEventListener('resize', function () { mesurer(); montrer(); });
  document.addEventListener('joueur', function () { page = 0; montrer(); if (pret) A.demarrer(function () { montrer(); A.ecran('Voici ton album. Touche une carte pour l’écouter.'); }); });   // l'album d'un autre personnage

  A.barre('index.html');
  mesurer(); montrer();
  // l'adresse peut nommer une carte : #soleil l'ouvre
  function viser() { var c = A.parId[decodeURIComponent(location.hash.slice(1))]; if (c && !A.un('.fiche')) fiche(c); }
  window.addEventListener('hashchange', viser);
  A.demarrer(function () { Dos.donner(function () { pret = true; montrer(); viser(); }); });   // la première visite : qui joue, puis le paquet de départ
})();
