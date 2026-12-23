/* La liste des jeux en liens ordinaires : pour le clavier, les lecteurs d'écran,
 * et quand la 3D manque. Ce script n'a besoin que de jeux.js.
 *
 * Il demande aussi au serveur quels dossiers existent (HEAD), et donne la
 * réponse à l'île 3D par la promesse `ILE_DES_JEUX.pret`.
 */
(function () {
  'use strict';
  var D = window.ILE_DES_JEUX;
  if (!D) return;

  /* Vrai si le dossier du jeu répond. Seul un « non » net du serveur (404…) ferme un lieu :
   * sans réseau, ou en ouvrant la page depuis le disque, on fait confiance à la liste. */
  function existe(jeu) {
    var url = '../' + jeu.dossier + '/';
    if (location.protocol === 'file:' || !window.fetch) return Promise.resolve(true);
    var arret = window.AbortController ? new AbortController() : null;
    var minuterie = setTimeout(function () { if (arret) arret.abort(); }, 6000);
    function demande(methode) {
      return fetch(url, {method: methode, signal: arret ? arret.signal : undefined});
    }
    return demande('HEAD')
      .then(function (r) { return r.status === 405 || r.status === 501 ? demande('GET') : r; })
      .then(function (r) { return r.ok; }, function () { return true; })
      .then(function (ok) { clearTimeout(minuterie); return ok; });
  }

  function image(jeu) {
    var img = document.createElement('img');
    var essais = [jeu.apercu, '../' + jeu.dossier + '/apercu.jpg', '../jeux/apercus/' + jeu.dossier + '.jpg']
      .filter(Boolean);
    img.alt = '';
    img.width = 640; img.height = 360;
    img.loading = 'lazy';
    img.onerror = function () {
      if (essais.length) img.src = essais.shift(); else img.classList.add('sans-image');
    };
    img.src = essais.shift();
    return img;
  }
  D.image = image;

  function texte(balise, contenu) {
    var e = document.createElement(balise);
    e.textContent = contenu;
    return e;
  }

  function dessiner() {
    var hote = document.getElementById('liste-jeux');
    if (!hote) return;
    hote.textContent = '';
    var chantier = [];
    D.quartiers.forEach(function (q) {
      var jeux = D.jeux.filter(function (j) { return j.quartier === q.id; });
      var ouverts = jeux.filter(function (j) { return j.enLigne; });
      jeux.forEach(function (j) { if (!j.enLigne) chantier.push(D.lieux[j.lieu] || j.titre); });
      if (!ouverts.length) return;
      var section = document.createElement('section');
      section.style.setProperty('--quartier', q.couleur);
      var titre = texte('h3', q.nom);
      titre.id = 'quartier-' + q.id;
      section.setAttribute('aria-labelledby', titre.id);
      section.appendChild(titre);
      var ol = document.createElement('ol');
      ouverts.forEach(function (j) {
        var li = document.createElement('li');
        var a = document.createElement('a');
        a.className = 'jeu';
        a.href = '../' + j.dossier + '/';
        a.appendChild(image(j));
        a.appendChild(texte('b', j.titre));
        a.appendChild(texte('span', j.texte));
        li.appendChild(a);
        ol.appendChild(li);
      });
      section.appendChild(ol);
      hote.appendChild(section);
    });
    if (chantier.length) {
      var p = texte('p', 'Encore en chantier sur l\u2019île : ' + chantier.join(', ').toLowerCase() + '.');
      p.className = 'chantier';
      hote.appendChild(p);
    }
  }

  D.pret = Promise.all(D.jeux.map(function (j) {
    return existe(j).then(function (ok) { j.enLigne = ok; });
  })).then(function () { dessiner(); return D; });
})();
