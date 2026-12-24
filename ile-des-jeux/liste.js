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

  /* Les images de la liste ne se chargent que lorsque la liste approche de l'écran : tant qu'on regarde
   * l'île, elles ne pèsent rien (un bon mégaoctet de moins). Sans IntersectionObserver, elles se chargent tout de suite. */
  var guet = null;
  if (window.IntersectionObserver) {
    guet = new IntersectionObserver(function (vues) {
      vues.forEach(function (v) {
        if (!v.isIntersecting) return;
        guet.unobserve(v.target);
        if (v.target.charger) v.target.charger();
      });
    }, {rootMargin: '150px 0px'});
  }

  /* plusTard : l'image attend d'approcher de l'écran (la liste) ; sinon elle se charge tout de suite (l'étiquette de l'île) */
  function image(jeu, plusTard) {
    var img = document.createElement('img');
    var essais = [jeu.apercu, '../' + jeu.dossier + '/apercu.jpg', '../jeux/apercus/' + jeu.dossier + '.jpg']
      .filter(Boolean);
    img.alt = '';
    img.width = 640; img.height = 360;
    img.decoding = 'async';
    img.onerror = function () {
      if (essais.length) img.src = essais.shift(); else img.classList.add('sans-image');
    };
    if (plusTard && guet) {
      img.charger = function () { img.charger = null; img.src = essais.shift(); };
      guet.observe(img);
    } else img.src = essais.shift();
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
    var chantier = [], total = 0;
    var nav = document.createElement('nav'), aller = document.createElement('ul');     /* 82 jeux, c'est long : on saute au quartier voulu */
    nav.setAttribute('aria-label', 'Aller à un quartier');
    aller.className = 'aller';
    nav.appendChild(aller);
    hote.appendChild(nav);
    D.quartiers.forEach(function (q) {
      var jeux = D.jeux.filter(function (j) { return j.quartier === q.id; });
      var ouverts = jeux.filter(function (j) { return j.enLigne; });
      jeux.forEach(function (j) { if (!j.enLigne) chantier.push(D.lieux[j.lieu] || j.titre); });
      if (!ouverts.length) return;
      var section = document.createElement('section');
      section.style.setProperty('--quartier', q.couleur);
      var titre = texte('h3', q.nom);
      titre.id = 'quartier-' + q.id;
      total += ouverts.length;
      titre.appendChild(texte('small', ouverts.length + (ouverts.length > 1 ? ' jeux' : ' jeu')));
      var lien = texte('a', q.nom), puce = document.createElement('li');
      lien.href = '#' + titre.id;
      lien.tabIndex = -1;                 /* au clavier, on va droit au premier jeu ; un lecteur d'écran saute de titre en titre */
      lien.style.setProperty('--quartier', q.couleur);
      puce.appendChild(lien);
      aller.appendChild(puce);
      section.setAttribute('aria-labelledby', titre.id);
      section.appendChild(titre);
      var ol = document.createElement('ol');
      ouverts.forEach(function (j) {
        var li = document.createElement('li');
        var a = document.createElement('a');
        a.className = 'jeu';
        a.href = '../' + j.dossier + '/'; if (window.Joueurs) a.href = Joueurs.adresse(a.href);
        a.id = 'jeu-' + j.dossier;
        a.addEventListener('click', function () { if (window.RETOUR) window.RETOUR.noter('ile', j.dossier, true); });      /* au retour, la liste se rouvre ici */
        a.appendChild(image(j, true));
        a.appendChild(texte('b', j.titre));
        a.appendChild(texte('span', j.texte));
        li.appendChild(a);
        ol.appendChild(li);
      });
      section.appendChild(ol);
      hote.appendChild(section);
    });
    var dit = document.querySelector('#liste .dit');
    if (dit && total) dit.textContent = 'Les ' + total + ' jeux de l\u2019île et de ses îlots, en simple liste, rangés par quartier.';
    if (chantier.length) {
      var p = texte('p', 'Encore en chantier sur l\u2019île : ' + chantier.join(', ').toLowerCase() + '.');
      p.className = 'chantier';
      hote.appendChild(p);
    }
  }

  D.pret = Promise.all(D.jeux.map(function (j) {
    return existe(j).then(function (ok) { j.enLigne = ok; });
  })).then(function () {
    dessiner();
    var ici = /^#jeu-[\w-]+$/.test(location.hash) && document.getElementById(location.hash.slice(1));
    if (ici) { ici.scrollIntoView({block: 'center', behavior: 'auto'}); ici.focus({preventScroll: true}); }
    return D;
  });
})();
