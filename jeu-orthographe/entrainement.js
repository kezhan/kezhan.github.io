// L'entraînement de La chasse aux mots : dix questions choisies d'après ce que l'enfant sait déjà (joueurs/francais.js), prises dans exercices.js.
// Un seul essai compte. Après une erreur, Pépin explique et montre la bonne réponse, l'enfant la touche, et on avance.
// Rien n'est écrit dans la progression des missions et aucun paquet n'est donné : les points viennent seulement des réponses.
(function () {
  'use strict';
  var C = window.Chasse, O = C.outils, J = window.Joueurs, F = window.Francais, B = window.Exercices.BANQUE, LEX = window.Mots.LEX, SERIE = 10;
  var $ = O.$, el = O.el, etat = O.etat, moi = null, q = null, n = 0, justes = 0, sus = [], debut = 0, repondu = false;
  function pts(x) { return x + (x > 1 ? ' points' : ' point'); }

  /* ---------- le bouton de l'accueil ---------- *
   * Il faut un joueur pour retenir ce qu'on sait : sans joueur, pas de bouton. Le sommaire fait choisir son personnage avant d'ouvrir un jeu. */
  var b = $('entrainer');
  function accueil() {
    moi = J && J.possible ? J.actif() : null; if (window.Chasse.anglais) moi = null;      /* l'entraînement est en français */ b.hidden = !moi; if (moi) $('entrainerTexte').textContent = 'Dix questions choisies pour ' + moi.nom;
  }
  b.addEventListener('click', function () { O.son.clic(); if (moi) commencer(); });

  function commencer() {
    F.solder(moi.id); n = 0; justes = 0; sus = [];
    etat.libre = { suite: suite, encore: commencer, quitter: function () { F.solder(moi.id); accueil(); } };
    etat.age = +moi.age < 6 ? 4 : 7; document.body.dataset.age = etat.age; O.montrer('jeu'); $('maison').setAttribute('aria-label', 'Revenir à l’accueil');
    $('pepin').innerHTML = O.pepin(false);
    var ol = $('progres'); ol.innerHTML = ''; for (var i = 0; i < SERIE; i++) ol.appendChild(el('li'));
    poser();
  }

  /* ---------- une question ---------- */
  function dessin(c) { var p = c.split('*'), h = O.image(p[0], LEX[p[0]].mot); return p[1] ? '<span class="trois">' + h + h + h + '</span>' : h; }
  function phrase(t) {      // _ devient le trou, [ ] le passage souligné ; tout est posé comme du texte
    var p = el('p', 'phrase' + (/\n/.test(t) ? ' vers' : '') + (t.length > 60 ? ' longue' : t.length > 28 ? ' moyenne' : ''));
    O.typo(t).split(/(_|\[[^\]]*\])/).forEach(function (x) { if (x === '_') { var s = el('span', 'trou'); s.setAttribute('aria-label', 'à compléter'); p.appendChild(s); } else if (x.charAt(0) === '[') p.appendChild(el('mark', '', x.slice(1, -1))); else if (x) p.appendChild(document.createTextNode(x)); });
    return p;
  }
  function aLire() { return q.lire || !q.phrase ? q.consigne : q.consigne + ' ' + q.phrase.replace(/[[\]]/g, '').replace(/\S*_\S*/, ' … ').replace(/→/g, '. '); }      // la phrase à lire tout seul n'est pas lue par la voix, le mot à trouver non plus
  function poser() {
    q = F.suivante(moi.id, B); repondu = false; O.toutArreter(); etat.fini = false; etat.touche = null; etat.age = q.petit ? 4 : 7; document.body.dataset.age = etat.age;
    [].forEach.call($('progres').children, function (li, i) { if (i === n) li.className = 'ici'; });
    $('suivant').classList.add('cache'); $('suivant').disabled = true; $('cadre').className = ''; O.humeur('');
    var z = $('zone'); z.innerHTML = ''; z.className = 't-libre'; $('scene').dataset.t = 'libre'; $('scene').classList.toggle('seul', !q.img); $('scene').scrollTop = 0; z.scrollTop = 0;
    $('image').innerHTML = q.img ? O.image(q.img, LEX[q.img].mot) : ''; O.etiquette(q.mot ? O.enLettres(q.mot) : null);
    var v = el('p', 'vaut'); v.appendChild(el('b', '', q.gain ? 'Vaut ' + pts(q.gain) : 'Révision')); if (!q.petit) v.appendChild(document.createTextNode(q.nom)); z.appendChild(v);
    if (q.phrase) z.appendChild(phrase(q.phrase));
    var long = Math.max.apply(null, q.choix.map(function (c) { return c.length; })), genre = q.sorte === 'texte' || q.sorte === 'mots' ? 'reponses' + (long > 16 ? ' phrases' : long > 7 ? ' longs' : '') : q.sorte, boite = el('div', 'choix ' + genre + (q.choix.length > 3 ? ' quatre' : ''));
    q.choix.forEach(function (c) {
      var r = el('button', 'rep'); r.type = 'button'; r.dataset.v = c;
      if (q.sorte === 'images') { r.innerHTML = dessin(c) + (q.nomme ? '<span class="nom">' + LEX[c].mot + '</span>' : ''); }
      else if (q.sorte === 'points') { r.setAttribute('aria-label', c); for (var i = 0; i < +c; i++) r.appendChild(el('i')); }
      else r.textContent = O.typo(c);
      r.addEventListener('click', function () { if (!r.disabled) toucher(c, r, boite); }); boite.appendChild(r);
    });
    z.appendChild(boite); O.bulle('', q.consigne); O.retenir(aLire()); debut = Date.now();
  }
  function remplir() {
    var t = $('zone').querySelector('.trou'); if (t) { t.textContent = q.bon; t.classList.add('plein'); }
    if (q.fin) O.etiquette(O.enLettres(q.fin)); [].forEach.call($('zone').querySelectorAll('.nom'), function (x) { x.parentNode.classList.add('nomme'); });
  }
  function toucher(c, r, boite) {
    if (repondu) { if (c === q.bon) finir(r, false); return; }
    repondu = true; var juste = c === q.bon, x = F.repondre(moi.id, q, juste, Date.now() - debut);
    if (x.neuf && sus.indexOf(q.nom) < 0) sus.push(q.nom);
    if (juste) { justes++; $('progres').children[n].className = 'fait pop'; if (x.points) J.annoncer(moi, x.points, 0); finir(r, true, x.points); return; }
    $('progres').children[n].className = 'rate'; if (x.points) J.annoncer(moi, x.points, 0);
    O.son.oups(); O.humeur('pense');
    [].forEach.call(boite.children, function (y) { if (y.dataset.v === q.bon) y.classList.add('indice'); else y.disabled = true; }); r.classList.add('non');
    var t = q.aide + ' Touche la bonne réponse.'; O.bulle('aide', t); O.retenir(t);
  }
  function finir(r, premier) {
    etat.fini = true; [].forEach.call($('zone').querySelectorAll('button'), function (y) { y.disabled = true; y.classList.remove('indice'); }); r.classList.add('oui'); remplir();
    if (premier) { O.son.bon(); O.humeur('joie'); O.gerbe(r); $('cadre').className = 'joie'; var t = 'Bravo ! ' + q.aide; O.bulle('bravo', t); O.retenir(t); } else { O.son.clic(); O.bulle('bravo', 'C’est ça. On continue !'); }
    var s = $('suivant'); s.classList.remove('cache'); s.disabled = false; s.setAttribute('aria-label', n + 1 < SERIE ? 'Question suivante' : 'Finir la série');
    O.plusTard(function () { try { s.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 350);
  }
  function suite() { n++; if (n < SERIE) poser(); else bilan(); }

  /* ---------- la fin de la série ---------- */
  function bilan() {
    var r = F.solder(moi.id), t = justes + (justes > 1 ? ' réponses justes' : ' réponse juste') + ' sur ' + SERIE + '. ' + (r.gagne ? pts(r.gagne) + (r.gagne > 1 ? ' gagnés' : ' gagné') : 'Pas de nouveau point') + (r.perdu ? ', ' + r.perdu + (r.perdu > 1 ? ' perdus' : ' perdu') : '') + '.';
    if (window.Ecriture) Ecriture.invite($('continuer').parentNode, null); O.toutArreter(); $('bravoPepin').innerHTML = O.pepin(true); $('bravoEtoiles').hidden = true; $('paquet').hidden = true;
    $('bravoTitre').textContent = justes >= 8 ? O.typo('Bravo, ' + moi.nom + ' !') : 'Série finie'; $('bravoTexte').textContent = t + (sus.length ? ' Maintenant, tu sais :' : '');
    var ul = $('bravoMots'); ul.innerHTML = ''; sus.forEach(function (s) { ul.appendChild(el('li', '', s)); });
    $('autreJeu').hidden = false; $('versCarte').textContent = 'Accueil'; $('continuer').hidden = false; $('continuer').textContent = 'Encore dix questions'; $('bravo').className = 'libre'; $('bravo').hidden = false; O.son.fanfare(); O.retenir(t); if (+moi.age < 6) O.dire(t, true);
    O.plusTard(function () { try { $('continuer').focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 400);
  }
  // pour outils/jouer.js, en lecture seule
  window.Entrainement = { etat: function () { return { q: q, n: n, justes: justes, repondu: repondu, sus: sus.slice() }; } };
  accueil();
})();
