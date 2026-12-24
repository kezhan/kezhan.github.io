// Qui joue, et ses paquets de cartes : la pièce que tous les jeux du site chargent.
//   <script src="../cartes/paquet.js"></script>
//   var adresse = Paquet.donner('4');              // l'adresse de l'album où ouvrir le paquet, '' si rien n'est gardé
//   Paquet.donner('7', 'avent-2026-12-22');        // avec une raison : une seule fois pour elle (une porte du calendrier)
// S'il manque (jeu ouvert seul, hors du site), le jeu marche sans.
//
// Kezhan, 24/12/2026 : « c'est plutot qui je suis [...] on peut créer un personnage, et à chaque fois, on suit le progres
// de ce personnage. et on peut changer de personnage ». Le paquet va donc au personnage qui joue (Joueurs.courant()),
// quel que soit l'âge que dit le jeu ; tant que personne n'est créé, à l'album de cet âge ('4' ou '7'), que le premier
// personnage de cet âge reprendra. Chaque paquet donne aussi des points au personnage (« pour chaque personnage, tu peux
// aussi donner des points [...] pour tous les jeux ») ; un jeu peut en donner d'autres : Joueurs.points(5). Tout est gardé dans le navigateur, commun à toutes les pages du site.
(function () {
  'use strict';
  var ici = document.currentScript ? document.currentScript.src.replace(/paquet\.js.*$/, '') : '../cartes/';
  var CLE = 'joueurs-v1', AN = 365.25 * 864e5, PAR_PAQUET = 20;

  function objet(cle) { try { return JSON.parse(localStorage.getItem(cle) || 'null'); } catch (e) { return null; } }
  function garder(cle, o) { try { localStorage.setItem(cle, JSON.stringify(o)); return true; } catch (e) { return false; } }
  function lire() {
    var d = objet(CLE);
    if (!d || !Array.isArray(d.liste)) d = { liste: [], courant: null };
    d.repris = d.repris || {};
    return d;
  }
  function courant() { var d = lire(); return d.liste.filter(function (j) { return j.id === d.courant; })[0] || d.liste[0] || null; }
  // l'âge d'aujourd'hui : celui donné à la création, plus les années passées depuis
  function age(j) { return j.age + Math.max(0, Math.floor((Date.now() - Date.parse(j.cree)) / AN)); }
  function tranche(j) { return age(j) <= 5 ? '4' : '7'; }
  function album(j) { return 'cartes-album-' + j.id; }

  function choisir(id) {
    var d = lire(), j = d.liste.filter(function (x) { return x.id === id; })[0];
    if (!j) return null;
    d.courant = id; garder(CLE, d);
    try { ['cartes-age', 'partitions-age'].forEach(function (c) { localStorage.setItem(c, tranche(j)); }); } catch (e) { /* sans mémoire */ }   // le piano s'ouvre à son niveau
    return j;
  }
  // o : { nom, age, tete, academia } ; l'album d'avant les personnages, s'il y en a un de cet âge, lui revient (une copie)
  function creer(o) {
    var d = lire(), j = { id: 'j' + Date.now().toString(36) + Math.random().toString(36).slice(2, 6), nom: o.nom, age: o.age, tete: o.tete, cree: new Date().toISOString() };
    if (o.academia) j.academia = o.academia;
    var t = tranche(j), ancien = d.repris[t] ? null : objet('cartes-album-' + t);
    if (ancien && garder(album(j), ancien)) d.repris[t] = j.id;
    d.liste.push(j);
    return garder(CLE, d) ? choisir(j.id) : null;
  }
  function modifier(id, o) {
    var d = lire();
    d.liste.forEach(function (j) { if (j.id === id) { if (o.age !== age(j)) { j.age = o.age; j.cree = new Date().toISOString(); } j.nom = o.nom; j.tete = o.tete; } });
    garder(CLE, d); return choisir(id);
  }
  // le dossier du jeu où l'on est (« partitions », « jeu-horloge »), pour la page « Progrès »
  function jeu() { return location.pathname.split('/').slice(0, -1).filter(Boolean).pop() || ''; }
  function compter(a, d, points, paquets) {
    a.points = (a.points || 0) + points;
    if (!d) return;
    a.jeux = a.jeux || {}; var g = a.jeux[d] = a.jeux[d] || { points: 0, paquets: 0 };
    g.points += points; g.paquets += paquets; g.nom = document.title;
  }
  // points(n) donne n points au personnage qui joue, et rend son total ; points() le lit
  function points(n) {
    var j = courant(), cle = j ? album(j) : null, a = cle ? objet(cle) || {} : {};
    if (n && cle) { compter(a, jeu(), n, 0); garder(cle, a); document.dispatchEvent(new Event('points')); }
    return a.points || 0;
  }
  window.Joueurs = { points: points, noterPaquets: function (a, n) { compter(a, jeu(), n * PAR_PAQUET, n); },
    lire: lire, courant: courant, choisir: choisir, creer: creer, modifier: modifier, age: age, tranche: tranche, album: album };

  window.Paquet = {
    donner: function (ans, raison) {
      var j = courant(), t = String(ans) === '4' ? '4' : '7', cle = j ? album(j) : 'cartes-album-' + t, a = objet(cle) || {};
      if (raison) { a.recus = a.recus || {}; if (a.recus[raison]) return ''; a.recus[raison] = 1; }
      a.paquets = (a.paquets || 0) + 1;
      compter(a, jeu(), PAR_PAQUET, 1);
      return garder(cle, a) ? ici + 'index.html' + (j ? '' : '?age=' + t) : '';   // navigation privée stricte : pas d'album, pas de paquet annoncé
    }
  };
})();
