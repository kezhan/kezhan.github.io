// Les points du piano : chaque nouvelle étoile, sur une chanson et à un niveau, donne des points, plus le niveau est haut plus elle en donne ;
// rejouer une chanson en donne toujours un peu. Une chanson est apprise, à un niveau, dès deux étoiles.
// Tout est gardé dans le navigateur, un carnet par personnage (../cartes/paquet.js : Joueurs) ; les points vont aussi à son total, commun à tous les jeux.
window.Points = (function () {
  'use strict';
  var REJOUER = 5, APPRISE = 2, passees = 0;
  var GRADES = [[0, '🌱', 'Graine de pianiste'], [100, '🎵', 'Petit pianiste'], [300, '🎹', 'Pianiste'], [700, '🎶', 'Bon pianiste'], [1500, '🌟', 'Grand pianiste'], [3000, '🏆', 'Virtuose'], [6000, '👑', 'Maestro']];
  function un(s, dans) { return (dans || document).querySelector(s); }
  // Joueurs vient de cartes/paquet.js (courant, points) ou de joueurs/joueurs.js (actif, mouvement), selon ce que le site charge
  function qui() { var J = window.Joueurs; return J ? (J.courant || J.actif)() || null : null; }
  function verser(n) { var J = window.Joueurs; if (J.points) J.points(n); else if (J.mouvement) J.mouvement(qui().id, Math.round(n / 5), 'jeu', 'Piano : ' + document.title.split(' · ')[0], { j: 'partitions' }); }   // là-bas, une réussite vaut 5 : le piano verse à cette échelle
  function objet(cle) { try { return JSON.parse(localStorage.getItem(cle)); } catch (e) { return null; } }
  function garder(cle, o) { try { localStorage.setItem(cle, JSON.stringify(o)); } catch (e) { /* navigation privée : les points ne durent que le temps de la page */ } }
  function parEtoile(niveau) { return 10 + 5 * niveau; }   // niveau : 0 à 9
  function nombre(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, ' '); }
  function points(n) { return nombre(n) + (n > 1 ? ' points' : ' point'); }

  // le carnet : { points, chansons: { frere_jacques: { 3: [étoiles « À toi ! », étoiles « En rythme »] } } }
  function carnet() {
    var j = qui(), cle = 'partitions-points-' + (j ? j.id : 'sans'), c = objet(cle);
    if (!c && j) {   // le premier personnage reprend ce qui a été gagné avant lui
      var avant = objet('partitions-points-sans');
      if (avant && avant.points && !avant.repris) {
        c = { points: avant.points, chansons: avant.chansons }; garder(cle, c);
        avant.repris = j.id; garder('partitions-points-sans', avant); verser(c.points);
      }
    }
    if (!c || c.repris) c = { points: 0, chansons: {} };
    c.cle = cle; return c;
  }
  function ecrire(c) { var cle = c.cle; delete c.cle; garder(cle, c); c.cle = cle; }
  function chanson(adresse) { return adresse.split(/[?#]/)[0].split('/').pop().replace(/\.html$/, ''); }
  function etoiles(c, nom, niveau) { return Math.max.apply(null, ((c.chansons[nom] || {})[niveau]) || [0, 0]); }
  function apprise(c, nom) {   // le plus haut niveau appris, -1 si aucun
    return Object.keys(c.chansons[nom] || {}).reduce(function (m, k) { return etoiles(c, nom, k) >= APPRISE ? Math.max(m, +k) : m; }, -1);
  }
  function grade(n) { return GRADES.filter(function (g) { return n >= g[0]; }).pop(); }

  // une chanson est finie : rend ce qu'elle rapporte. Des notes passées une à une ne sont pas jouées : il en faut la moitié.
  function gagner(gagnees, rythme, niveau, notes) {
    var c = carnet(), nom = chanson(location.pathname), avant = c.points, g = grade(avant), savait = etoiles(c, nom, niveau) >= APPRISE;
    if (passees > notes / 2) return { points: 0 };
    var s = c.chansons[nom] = c.chansons[nom] || {}, e = s[niveau] = s[niveau] || [0, 0], neuves = Math.max(0, gagnees - e[rythme ? 1 : 0]);
    e[rythme ? 1 : 0] += neuves;
    var n = REJOUER + neuves * parEtoile(niveau);
    c.points += n; ecrire(c);
    if (qui()) verser(n);
    return { points: n, total: c.points, apprise: !savait && gagnees >= APPRISE, grade: grade(c.points) !== g ? grade(c.points) : null };
  }
  function feter(bravo, gagnees, rythme, niveau, notes) {
    var r = gagner(gagnees, rythme, niveau, notes), p = document.createElement('p'), titre = un('.etoiles + b', bravo);
    p.className = 'gain';
    p.innerHTML = !r.points ? 'Joue toi-même au moins la moitié des notes pour gagner des points.' :
      '<strong>+ ' + points(r.points) + '</strong>' + (r.apprise ? '<span>✅ Chanson apprise, niveau ' + (niveau + 1) + '</span>' : '') +
      (r.grade ? '<span>' + r.grade[1] + ' Tu deviens « ' + r.grade[2] + ' » !</span>' : '');
    titre.parentNode.insertBefore(p, titre.nextSibling);
    commandes();
  }

  // la page d'une chanson : le total à côté du retour, les étoiles de chaque niveau dans la liste
  function commandes() {
    var retour = un('.commandes .retour'), c = carnet(), nom = chanson(location.pathname), t = un('.total');
    if (!retour) return;
    if (!t) {
      var haut = document.createElement('div'); haut.className = 'haut';
      retour.parentNode.insertBefore(haut, retour); haut.appendChild(retour);
      t = haut.appendChild(document.createElement('span')); t.className = 'total';
    }
    t.textContent = '⭐ ' + nombre(c.points); t.setAttribute('aria-label', points(c.points));
    [].forEach.call(document.querySelectorAll('.niveau'), function (b, k) {
      var m = un('.acquis', b) || b.appendChild(document.createElement('em')), n = etoiles(c, nom, k);
      m.className = 'acquis'; m.textContent = '★'.repeat(n); m.hidden = !n; m.setAttribute('aria-label', n + (n > 1 ? ' étoiles' : ' étoile'));
    });
  }

  // l'accueil : qui joue, son grade, ce qui manque pour le suivant ; sur chaque tuile, le plus haut niveau appris
  function accueil() {
    var c = carnet(), j = qui(), g = grade(c.points), suite = GRADES[GRADES.indexOf(g) + 1], n = 0, b = un('.carnet');
    [].forEach.call(document.querySelectorAll('.tuile'), function (t) {
      var k = apprise(c, chanson(t.getAttribute('href'))), m = un('.appris', t);
      if (k < 0) { if (m) m.remove(); return; }
      n++; if (!m) { m = t.appendChild(document.createElement('span')); m.className = 'appris'; }
      m.textContent = '✓ Niveau ' + (k + 1);
    });
    if (!b) { b = document.createElement('section'); b.className = 'carnet'; b.setAttribute('aria-label', 'Tes points'); un('.accueil header').insertAdjacentElement('afterend', b); }
    b.innerHTML = '<span class="signe" aria-hidden="true">' + g[1] + '</span><div class="mots"><b></b><p></p><div class="jauge" aria-hidden="true"><i></i></div></div><strong></strong><a href="../cartes/"></a>';
    un('b', b).textContent = (j ? j.nom + ' · ' : '') + g[2];
    un('p', b).textContent = (n ? n + (n > 1 ? ' chansons apprises' : ' chanson apprise') : 'Joue une chanson avec « À toi ! » pour gagner des points') + (suite && c.points ? ' · encore ' + points(suite[0] - c.points) + ' pour « ' + suite[2] + ' »' : '');
    un('.jauge i', b).style.width = (suite ? 100 * (c.points - g[0]) / (suite[0] - g[0]) : 100) + '%';
    un('strong', b).textContent = '⭐ ' + nombre(c.points);
    un('a', b).textContent = j ? 'Changer de joueur' : 'Qui joue ?';
  }
  function montrer() { if (document.body.classList.contains('accueil')) accueil(); else commandes(); }
  document.addEventListener('click', function (e) { if (e.target.closest('.passer')) passees++; }, true);
  window.addEventListener('pageshow', montrer);   // aussi au retour en arrière
  montrer();
  return { commencer: function () { passees = 0; }, feter: feter };
})();
