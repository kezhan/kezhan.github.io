// Le Défi Savoir : cinq questions tirées des cartes. Trois bonnes réponses ouvrent un paquet, cinq en ouvrent deux.
// À 4 ans, on écoute un nom et on trouve la carte ; à 7 ans, on lit, on compare des nombres et on calcule.
(function () {
  'use strict';
  var A = Album, zone = A.un('.jeu'), questions, rang, resultats, dit = '';

  function parmi(t, n) { return A.melange(t).slice(0, n); }
  function vignette(c, pv) { return '<img src="images/' + c.id + '.webp" alt=""><b>' + A.echappe(c.nom) + '</b>' + (pv ? '<small>PV ' + A.nombre(c.pv) + '</small>' : ''); }

  function qFait(c) {
    return { carte: c, enonce: c.question.q, apres: c.fait,
      choix: A.melange([c.question.bonne].concat(c.question.fausses)).map(function (t) { return { texte: t, juste: t === c.question.bonne }; }) };
  }
  function qQui(c, trouver) {
    var autres = parmi(A.persos.filter(function (x) { return x.id !== c.id; }), 2);
    return { carte: c, enonce: trouver ? 'Trouve : ' + c.nom : 'Qui suis-je ?', indice: trouver ? '' : c.stat, apres: c.nom + ' : ' + c.fait,
      voix: trouver ? 'Trouve la carte : ' + c.nom : 'Qui suis-je ? ' + c.stat,
      choix: A.melange([c].concat(autres)).map(function (x) { return { image: vignette(x), juste: x === c }; }) };
  }
  function qCompare() {
    var t = [], plus = Math.random() < 0.6;
    A.melange(A.persos).forEach(function (c) { if (t.length < 3 && !t.some(function (x) { return x.pv === c.pv; })) t.push(c); });
    var tri = t.slice().sort(function (a, b) { return b.pv - a.pv; }), cible = plus ? tri[0] : tri[2];
    return { enonce: plus ? 'Qui a le plus de points de vie (PV) ?' : 'Qui a le moins de points de vie (PV) ?',
      apres: tri.map(function (c) { return A.nombre(c.pv); }).join(' est plus grand que '),
      choix: t.map(function (c) { return { image: vignette(c, true), juste: c === cible }; }) };
  }
  function qCalcul() {
    var c = parmi(A.persos.filter(function (x) { return x.pv <= 5000 && x.pv % 100 === 0; }), 1)[0];
    var p = parmi(A.atouts.filter(function (x) { return x.effet.plus || x.effet.bouclier || (x.effet.fois && c.pv <= 3000); }), 1)[0], e = p.effet;
    var signe = e.plus ? ' + ' + A.nombre(e.plus) : e.fois ? ' × ' + e.fois : ' − ' + A.nombre(e.bouclier);
    var juste = e.plus ? c.pv + e.plus : e.fois ? c.pv * e.fois : c.pv - e.bouclier;
    return { enonce: c.nom + ' a ' + A.nombre(c.pv) + ' PV. Avec ' + p.nom + ', combien ?', indice: A.nombre(c.pv) + signe + ' = ?',
      apres: A.nombre(c.pv) + signe + ' = ' + A.nombre(juste),
      choix: A.melange([juste].concat(A.faux(juste, c.pv))).map(function (n) { return { texte: A.nombre(n), juste: n === juste }; }) };
  }
  function tirer() {
    var a = A.lire().cartes, miennes = A.persos.filter(function (c) { return a[c.id]; }), autres = A.persos.filter(function (c) { return !a[c.id]; });
    if (A.age() === '4') return parmi(A.persos, 5).map(function (c) { return qQui(c, true); });
    var connue = parmi(miennes.length ? miennes : A.persos, 2), neuve = parmi(autres.length ? autres : A.persos, 2);
    return A.melange([qFait(connue[0]), qFait(neuve[0]), qQui((neuve[1] || connue[1] || connue[0]), false), qCompare(), qCalcul()]);
  }

  function poser() {
    var q = questions[rang];
    zone.innerHTML = '<div class="points">' + questions.map(function (x, k) { return '<i class="' + (k < rang ? (resultats[k] ? 'juste' : 'faux') : k === rang ? 'ici' : '') + '"></i>'; }).join('') + '</div>' +
      '<p class="enonce"><span>' + A.echappe(q.enonce) + '</span><button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></p>' +
      (q.indice ? '<p class="indice">' + A.echappe(q.indice) + '</p>' : '') +
      '<div class="choix">' + q.choix.map(function (c, k) { return '<button type="button" data-k="' + k + '"' + (c.image ? ' class="image">' + c.image : '>' + A.echappe(c.texte)) + '</button>'; }).join('') + '</div>' +
      '<p class="apres"></p>';
    if (A.age() === '4') A.dire(q.voix || q.enonce);
  }
  function repondre(k) {
    var q = questions[rang], juste = q.choix[k].juste, etoile = juste && q.carte && A.etoile(q.carte.id);
    resultats[rang] = juste;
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
      '<p class="boutons">' + (A.age() === '4' ? A.boutonRedire() : '') + (gagnes ? '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> ' : '') + '<button type="button" class="gros rejouer">Rejouer</button></p></div>';
    A.ecran(dit);
  }
  function commencer() { questions = tirer(); rang = 0; resultats = []; poser(); }

  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b) return;
    if (b.dataset.redire !== undefined) A.redire(dit);
    else if (b.classList.contains('ecoute')) { var q = questions[rang]; A.redire((q.voix || q.enonce) + (q.indice && !q.voix ? '. ' + q.indice.replace('=', 'égale') : '')); }
    else if (b.dataset.k) repondre(+b.dataset.k);
    else if (b.classList.contains('suite')) { if (++rang < questions.length) poser(); else finir(); }
    else if (b.classList.contains('ouvrir')) A.ouvrir(function () { b.remove(); });
    else if (b.classList.contains('rejouer')) commencer();
  });
  document.addEventListener('age', commencer);
  A.barre('defi.html');
  commencer();
})();
