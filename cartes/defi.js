// Le Défi Savoir : cinq questions tirées des cartes. Trois bonnes réponses ouvrent un paquet, cinq en ouvrent deux.
// Le petit écoute un nom et trouve la carte ; le grand lit. Deux questions sur cinq sont au niveau du personnage (savoir.js).
(function () {
  'use strict';
  var A = Album, zone = A.un('.jeu'), questions, rang, resultats, dit = '';

  function parmi(t, n) { return A.melange(t).slice(0, n); }
  function vignette(c) { return '<img src="images/' + A.image(c) + '.webp" alt=""><b>' + A.echappe(c.nom) + '</b>'; }

  function qFait(c) {
    return { carte: c, enonce: c.question.q, apres: c.fait,
      choix: A.melange([c.question.bonne].concat(c.question.fausses)).map(function (t) { return { texte: t, juste: t === c.question.bonne }; }) };
  }
  function qQui(c, trouver) {
    var autres = parmi(A.secrets.filter(function (x) { return x.id !== c.id; }), 2);
    return { carte: c, enonce: trouver ? 'Trouve : ' + c.nom : 'Qui suis-je ?', indice: trouver ? '' : c.stat, apres: c.nom + ' : ' + c.fait,
      voix: trouver ? 'Trouve la carte : ' + c.nom : 'Qui suis-je ? ' + c.stat,
      choix: A.melange([c].concat(autres)).map(function (x) { return { image: vignette(x), juste: x === c }; }) };
  }
  // deux questions au niveau du personnage (savoir.js), les autres viennent des cartes
  function qSavoir(mecanique) { var m = Savoir.matiereSuivante(); return { savoir: window.tirer(m, mecanique), titre: Savoir.MATIERES[m].nom, mecanique: mecanique }; }
  function tirer() {
    var a = A.lire().cartes, miennes = A.secrets.filter(function (c) { return a[c.id]; }), autres = A.secrets.filter(function (c) { return !a[c.id]; });
    if (A.age() === '4') return parmi(A.secrets, 3).map(function (c) { return qQui(c, true); }).concat(qSavoir('rapide'), qSavoir('rapide'));
    var connue = parmi(miennes.length ? miennes : A.secrets, 2), neuve = parmi(autres.length ? autres : A.secrets, 2);
    return A.melange([qFait(connue[0]), qFait(neuve[0]), qQui((neuve[1] || connue[1] || connue[0]), false), qSavoir('rapide'), qSavoir('massive')]);
  }

  function suivante() { if (++rang < questions.length) poser(); else finir(); }
  function poser() {
    var q = questions[rang], partie = questions;
    var fait = '<div class="tete-defi"><div class="points">' + questions.map(function (x, k) { return '<i class="' + (k < rang ? (resultats[k] ? 'juste' : 'faux') : k === rang ? 'ici' : '') + '"></i>'; }).join('') + '</div></div>', drapeau = function () { if (Joueurs.boutonLangue) A.un('.tete-defi', zone).append(Joueurs.boutonLangue()); };
    if (q.savoir) {
      zone.innerHTML = fait + '<div class="q-place"></div>'; drapeau();
      Question.poser(A.un('.q-place', zone), q.savoir, { titre: q.titre, mecanique: q.mecanique }).then(function (r) { if (partie === questions) { resultats[rang] = r.juste; suivante(); } });
      return;
    }
    zone.innerHTML = fait + '<p class="enonce"><span>' + A.echappe(q.enonce) + '</span><button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></p>' +
      (q.indice ? '<p class="indice">' + A.echappe(q.indice) + '</p>' : '') +
      '<div class="choix">' + q.choix.map(function (c, k) { return '<button type="button" data-k="' + k + '"' + (c.image ? ' class="image">' + c.image : '>' + A.echappe(c.texte)) + '</button>'; }).join('') + '</div>' +
      '<p class="apres"></p>'; drapeau();
    if (A.age() === '4') A.dire(q.voix || q.enonce);
  }
  function repondre(k) {
    var q = questions[rang], juste = q.choix[k].juste, etoile = juste && q.carte && A.etoile(q.carte.id);
    resultats[rang] = juste; if (juste) Joueurs.points(5);
    A.tous('.choix button', zone).forEach(function (b, i) { b.disabled = true; if (q.choix[i].juste) b.classList.add('juste'); else if (i === k) b.classList.add('faux'); });
    A.un('.apres', zone).innerHTML = '<span><b' + (juste ? '>Oui ! ' : ' class="non">Pas tout à fait. ') + '</b>' + A.echappe(q.apres) + (etoile ? ' Ta carte gagne une étoile ★' : '') +
      '</span><button type="button" class="gros suite">' + (rang + 1 < questions.length ? 'Suivant' : 'Résultat') + '</button>';
    A.son(juste);
    A.ecran((juste ? 'Bravo !' : 'C’était : ' + (q.carte ? q.carte.nom : q.apres) + '.') + ' Touche le bouton bleu pour continuer.');
  }
  function finir() {
    var n = resultats.filter(Boolean).length, gagnes = n === questions.length ? 2 : n >= 3 ? 1 : 0;
    if (gagnes) A.paquets(gagnes);
    dit = n + (n > 1 ? ' bonnes réponses' : ' bonne réponse') + ' sur ' + questions.length + '. ' + (gagnes ? 'Bravo ! Tu gagnes ' + (gagnes > 1 ? 'deux paquets' : 'un paquet') + ' de cartes. Touche le grand bouton jaune pour ouvrir, ou le bouton bleu pour rejouer.' : 'Il faut 3 bonnes réponses pour gagner un paquet. Touche le bouton bleu pour rejouer.');
    zone.innerHTML = '<div class="fin"><p class="grand">' + n + ' sur ' + questions.length + '</p><p>' +
      (gagnes === 2 ? 'Tout juste ! Tu gagnes 2 paquets de cartes.' : gagnes ? 'Bravo ! Tu gagnes un paquet de cartes.' : 'Il faut 3 bonnes réponses pour gagner un paquet. Encore un essai ?') + '</p>' +
      '<p class="boutons">' + (A.age() === '4' ? A.boutonRedire() : '') + (gagnes ? '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> ' : '') + '<button type="button" class="gros rejouer">Rejouer</button></p>' + Citations.html('../') + '</div>';
    A.ecran(dit);
  }
  function commencer() { questions = null; zone.innerHTML = ''; Question.attendre(zone).then(function () { questions = tirer(); rang = 0; resultats = []; poser(); }); }

  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b || b.closest('.q-place')) return;   // la question du moteur s'occupe de ses boutons
    if (b.dataset.redire !== undefined) A.redire(dit);
    else if (b.classList.contains('ecoute')) { var q = questions[rang]; A.redire((q.voix || q.enonce) + (q.indice && !q.voix ? '. ' + q.indice.replace('=', 'égale') : '')); }
    else if (b.dataset.k) repondre(+b.dataset.k);
    else if (b.classList.contains('suite')) { suivante(); }
    else if (b.classList.contains('ouvrir')) A.ouvrir(function () { b.remove(); });
    else if (b.classList.contains('rejouer')) commencer();
  });
  A.barre('defi.html');
  A.demarrer(function () { commencer(); document.addEventListener('joueur', function () { A.demarrer(commencer); }); });
})();
