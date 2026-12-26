// Derrière chaque carte : les jeux où on la retrouve, son histoire et sa place dans l'univers des savoirs (../univers/, même réseau).
// Et dans l'autre sens : jouer fait gagner les cartes du jeu. 10 points dans un jeu donnent sa première carte, 30 la deuxième, 60 la troisième… Ce qui est donné est noté dans l'album (dons), une carte ne se donne qu'une fois.
window.Dos = (function () {
  'use strict';
  var A = window.Album, X = window.reseau(window.LiensJeux, window.Notions, CARTES, window.EVOLUTIONS, window.GEANTS), T = X.etoiles, V = X.voisins;
  function id(c) { return T['g:' + c.id] ? 'g:' + c.id : 'c:' + c.id; }
  function seuil(n) { return 5 * n * (n + 1); }
  function duJeu(d) { return V['j:' + d].map(function (v) { return T[v.vers]; }).filter(function (e) { return e.sorte === 'carte'; }).map(function (e) { return A.parId[e.carte]; }).filter(function (c) { return !c.gagne; }); }
  function jeux(c) { return V[id(c)].map(function (v) { return T[v.vers]; }).filter(function (e) { return e.sorte === 'jeu'; }); }
  function html(c) {
    var i = id(c), l = V[i], gens = l.filter(function (v) { return T[v.vers].sorte === 'gens'; }), idees = l.filter(function (v) { return T[v.vers].sorte === 'savoir'; });
    return '<div class="dos">' + (jeux(c).length ? '<h3>On y joue</h3><div class="ou-jouer">' + jeux(c).slice(0, 3).map(function (e) { return '<a href="' + e.lien + '"><img src="' + e.image + '" alt=""><span>' + A.echappe(e.nom) + '</span></a>'; }).join('') + '</div>' : '') +
      '<h3>Dans l’univers</h3><a class="ciel" href="../univers/#' + i + '"><span class="tetes">' + gens.slice(0, 4).map(function (v) { return '<img src="../univers/' + T[v.vers].image + '" alt="">'; }).join('') + '</span><span>' +
      (gens.length ? A.echappe(gens[0].fil.suite || i[0] === 'g' ? gens[0].fil.dit : T[gens[0].vers].nom + ' y a réfléchi avant toi.') : idees.length ? A.echappe(idees[0].fil.dit) : l.length + (l.length > 1 ? ' chemins partent' : ' chemin part') + ' de cette carte.') + ' <b>Voir le chemin</b></span></a></div>';
  }
  // les cartes que les points déjà gagnés ailleurs ont méritées, une par une
  function donner(suite) {
    var j = Joueurs.courant(), a = A.lire(), pts, liste = []; if (!j || !Joueurs.parJeu) return suite(); pts = Joueurs.parJeu(j.id); if (!a.dons || typeof a.dons !== 'object' || Array.isArray(a.dons)) a.dons = {};
    Object.keys(pts).forEach(function (d) { if (!V['j:' + d] || d === 'cartes') return; var n = +a.dons[d] || 0, c; while (pts[d].points >= seuil(n + 1) && liste.length < 3 && (c = duJeu(d).filter(function (x) { return !a.cartes[x.id]; })[0])) { n++; a.dons[d] = n; a.cartes[c.id] = { n: 1, e: 0 }; liste.push([c, d]); } });
    if (!liste.length) return suite(); A.ecrire(a);
    (function montrer() {
      var x = liste.shift(); if (!x) return suite(); var f = document.createElement('div'), dit = 'Tu as bien joué à « ' + T['j:' + x[1]].nom + ' ». Tu gagnes la carte ' + x[0].nom + ' !'; f.className = 'paquet don'; f.innerHTML = '<p class="titre">' + A.echappe(dit) + '</p><div class="scene">' + A.carte(x[0]) + '</div><div class="boutons"><button type="button" class="gros">Dans mon album</button></div>';
      var ranger = A.fenetre(f, 'Carte gagnée', null), b = A.un('.gros', f); b.focus({ preventScroll: true }); A.son('victoire'); A.ecran(dit); b.addEventListener('click', function () { A.taire(); ranger(); montrer(); });
    })();
  }
  return { html: html, donner: donner, seuil: seuil, duJeu: duJeu, jeux: jeux, reseau: X };
})();
