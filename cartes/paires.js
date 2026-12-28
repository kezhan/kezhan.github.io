// Les Paires : des tuiles à retourner deux par deux. À 4 ans, deux images pareilles ; à 7 ans, l'image et son chiffre clé.
(function () {
  'use strict';
  var A = Album, zone = A.un('.jeu'), tuiles, vues, coups, bloque, dit = '';

  function commencer() {
    var grand = A.age() !== '4', cartes = A.melange(A.secrets).slice(0, grand ? 9 : 6);
    tuiles = A.melange(cartes.reduce(function (t, c) { return t.concat([{ c: c, image: true }, { c: c, image: !grand }]); }, []));
    vues = []; coups = 0; bloque = false;
    zone.innerHTML = '<div class="grille">' + tuiles.map(function (t, k) {
      return '<button type="button" class="tuile" data-k="' + k + '" aria-label="Tuile ' + (k + 1) + '">' +
        (t.image ? '<img src="images/' + A.image(t.c) + '.webp" alt="' + A.echappe(t.c.nom) + '">' : '<span>' + A.echappe(t.c.stat) + '</span>') + '</button>';
    }).join('') + '</div><p class="bandeau">' + (grand ? 'Retrouve chaque image et son chiffre.' : A.boutonRedire() + '<span>Retrouve les deux images pareilles.</span>') + '</p>';
    dit = 'Touche deux tuiles pour retrouver les deux images pareilles.'; A.ecran(dit);
    mesurer();
  }
  // La plus grande tuile carrée qui laisse tout voir sans défiler.
  function mesurer() {
    var g = A.un('.grille', zone); if (!g) return;
    var l = g.clientWidth, h = g.clientHeight, e = 10, n = tuiles.length, mieux = { cote: 0 };
    for (var cols = 2; cols <= n; cols++) {
      var rangs = Math.ceil(n / cols), cote = Math.floor(Math.min((l - (cols - 1) * e) / cols, (h - (rangs - 1) * e) / rangs));
      if (cote > mieux.cote) mieux = { cote: cote, cols: cols };
    }
    g.style.gridTemplateColumns = 'repeat(' + mieux.cols + ', ' + mieux.cote + 'px)';
    g.style.gridAutoRows = mieux.cote + 'px';
  }
  function retourner(k) {
    var b = A.un('[data-k="' + k + '"]', zone), bandeau = A.un('.bandeau', zone);
    if (bloque || b.classList.contains('vue') || b.classList.contains('trouvee')) return;
    b.classList.add('vue'); vues.push(k); b.setAttribute('aria-label', 'Tuile ' + (k + 1) + ' : ' + (tuiles[k].image ? tuiles[k].c.nom : tuiles[k].c.stat));
    if (vues.length < 2) { if (A.age() === '4') A.dire(tuiles[k].c.nom); return; }
    coups++;
    var a = vues[0], paire = tuiles[a].c === tuiles[k].c, c = tuiles[k].c;
    if (paire) {
      [a, k].forEach(function (i) { var t = A.un('[data-k="' + i + '"]', zone); t.classList.remove('vue'); t.classList.add('trouvee'); });
      vues = []; A.son(true);
      bandeau.innerHTML = (A.age() === '4' ? A.boutonRedire() : '') + '<span><b>' + A.echappe(c.nom) + '</b> : ' + A.echappe(c.fait) + '</span>';
      dit = c.nom + '. ' + c.fait; A.ecran('Bravo ! ' + c.nom + '.');
      if (A.tous('.tuile:not(.trouvee)', zone).length === 0) setTimeout(finir, A.age() === '4' ? 2200 : 1400);
    } else {
      bloque = true;
      setTimeout(function () { vues.forEach(function (i) { var t = A.un('[data-k="' + i + '"]', zone); if (t) { t.classList.remove('vue'); t.setAttribute('aria-label', 'Tuile ' + (i + 1)); } }); vues = []; bloque = false; }, A.age() === '4' ? 1500 : 1100);
    }
  }
  function finir() {
    A.paquets(1);
    dit = 'Bravo ! Tu as trouvé toutes les paires en ' + coups + ' coups. Tu gagnes un paquet de cartes. Touche le grand bouton jaune pour ouvrir, ou le bouton bleu pour rejouer.';
    zone.innerHTML = '<div class="fin"><p class="grand">Bravo !</p><p>Toutes les paires en ' + coups + ' coups. Tu gagnes un paquet de cartes.</p>' +
      '<p class="boutons">' + (A.age() === '4' ? A.boutonRedire() : '') + '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> <button type="button" class="gros rejouer">Rejouer</button></p></div>';
    A.ecran(dit);
  }
  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b) return;
    if (b.dataset.redire !== undefined) A.redire(dit);
    else if (b.dataset.k) retourner(+b.dataset.k);
    else if (b.classList.contains('ouvrir')) A.ouvrir(function () { b.remove(); });
    else if (b.classList.contains('rejouer')) commencer();
  });
  window.addEventListener('resize', mesurer);
  A.barre('paires.html');
  A.demarrer(function () { commencer(); document.addEventListener('joueur', function () { A.demarrer(commencer); }); });
})();
