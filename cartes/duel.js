// Le Duel : ma carte contre celle du robot, la plus forte en PV gagne la manche. Un pouvoir change les PV, mais
// seulement si on sait calculer son effet. À la fin de chaque manche, on montre soi-même la carte la plus forte.
(function () {
  'use strict';
  var A = Album, zone = A.un('.jeu');
  var miens, siens, main, mainRobot, manche, score, besoin, tot, joue, etape;

  function adversaire(c, pris) {
    var libres = A.persos.filter(function (x) { return pris.indexOf(x) < 0; });
    var proches = libres.filter(function (x) { return x.pv >= c.pv * 0.55 && x.pv <= c.pv * 1.6; });
    var x = proches.length ? proches[A.hasard(proches.length)] : libres.sort(function (a, b) { return Math.abs(a.pv - c.pv) - Math.abs(b.pv - c.pv); })[0];
    pris.push(x); return x;
  }
  function commencer() {
    if (!A.lire().depart) { A.ouvrir(function () { if (A.lire().depart) commencer(); }); return; }   // arrivé ici d'abord : le paquet de départ
    var a = A.lire().cartes;
    miens = A.melange(A.persos.filter(function (c) { return a[c.id]; })).slice(0, 5);
    if (miens.length < 3) {
      zone.innerHTML = '<div class="fin"><p>Il te faut 3 personnages pour un duel.</p><p><a class="gros or" href="defi.html" style="display:inline-flex;align-items:center;text-decoration:none">Gagner des cartes au Défi</a></p></div>';
      return;
    }
    var pris = miens.slice();
    siens = miens.map(function (c) { return adversaire(c, pris); });
    main = A.melange(A.atouts.filter(function (c) { return a[c.id]; })).slice(0, 3);
    ['addition', 'x2', 'soustraction'].forEach(function (id) { if (main.length < 3 && main.indexOf(A.parId[id]) < 0) main.push(A.parId[id]); });   // prêtées, tant qu'on en a peu
    mainRobot = A.melange(['tsunami', 'combustion', 'addition', 'soustraction', 'courant']).slice(0, 2).map(function (id) { return A.parId[id]; });
    manche = 0; score = { moi: 0, robot: 0 }; besoin = Math.floor(miens.length / 2) + 1;
    nouvelleManche();
  }
  function nouvelleManche() {
    tot = { moi: miens[manche].pv, robot: siens[manche].pv }; joue = false; etape = 'main';
    dessiner('Joue un pouvoir, ou attaque tout de suite.');
  }
  function dessiner(message) {
    function camp(qui, nom, c) {
      return '<div class="camp"><span class="qui">' + nom + '</span><button type="button" class="place' + (etape === 'comparer' ? ' choisir' : '') + '" data-camp="' + qui + '">' + A.carte(c) +
        '</button><span class="total" data-total="' + qui + '">' + A.nombre(tot[qui]) + '</span></div>';
    }
    var boutons = etape === 'main' ? main.map(function (c, k) { return '<button type="button" data-atout="' + k + '">' + A.echappe(c.nom) + '<small>' + A.echappe(A.effet(c)) + '</small></button>'; }).join('') +
        '<button type="button" class="attaque">Attaquer</button>'
      : etape === 'suite' ? '<button type="button" class="attaque suite">' + (fini() ? 'Résultat' : 'Manche suivante') + '</button>' : '';
    zone.innerHTML = '<div class="tapis">' + camp('robot', '🤖 Robot', siens[manche]) +
      '<div class="milieu"><span class="score">Toi ' + score.moi + ' · ' + score.robot + ' Robot</span><span>Manche ' + (manche + 1) + '</span></div>' +
      camp('moi', 'Toi', miens[manche]) + '</div><p class="bandeau">' + message + '</p><div class="main">' + boutons + '</div>';
  }
  function fini() { return score.moi >= besoin || score.robot >= besoin || manche + 1 >= miens.length; }

  // Le calcul d'un pouvoir : ce qu'il change, la phrase à calculer, le résultat.
  function calcul(c, joueur) {
    var e = c.effet, cible = (e.plus || e.fois) ? joueur : (joueur === 'moi' ? 'robot' : 'moi'), n = tot[cible];
    if (e.moitie && n % 2) n -= 1;   // un nombre impair n'a pas de moitié entière : on enlève 1
    var r = e.plus ? n + e.plus : e.fois ? n * e.fois : e.bouclier ? Math.max(0, n - e.bouclier) : e.annule ? 0 : n / 2;
    var phrase = e.moitie ? 'La moitié de ' + A.nombre(n) : A.nombre(n) + (e.plus ? ' + ' + A.nombre(e.plus) : e.fois ? ' × ' + e.fois : e.bouclier ? ' − ' + A.nombre(e.bouclier) : ' × 0');
    return { cible: cible, base: n, resultat: r, phrase: phrase, su: e.plus ? ['+', e.plus] : e.fois ? ['×', e.fois] : e.bouclier && n >= e.bouclier ? ['−', e.bouclier] : null };
  }
  function demander(c, joueur, apres) {
    var k = calcul(c, joueur), q = document.createElement('div'), choix = A.melange([k.resultat].concat(k.resultat ? A.faux(k.resultat, k.base) : [k.base, 10]));
    q.className = 'question';
    q.innerHTML = '<p class="enonce">' + (joueur === 'moi' ? 'Tu joues ' : 'Le robot joue ') + A.echappe(c.nom) + ' : ' + A.echappe(A.effet(c).replace('ta carte', joueur === 'moi' ? 'ta carte' : 'sa carte').replace('la carte adverse', joueur === 'moi' ? 'la carte du robot' : 'ta carte')) + '</p>' +
      '<p class="calcul">' + k.phrase + ' = ?</p><div class="choix">' + choix.map(function (n) { return '<button type="button" data-n="' + n + '">' + A.nombre(n) + '</button>'; }).join('') + '</div><p class="apres"></p>';
    document.body.appendChild(q);
    q.addEventListener('click', function (e) {
      var b = e.target.closest('button'); if (!b) return;
      if (b.classList.contains('suite')) { q.remove(); apres(); return; }
      var juste = +b.dataset.n === k.resultat, applique = juste || joueur === 'robot';
      A.tous('.choix button', q).forEach(function (x) { x.disabled = true; if (+x.dataset.n === k.resultat) x.classList.add('juste'); else if (x === b) x.classList.add('faux'); });
      if (k.su && window.Calcul) Calcul.dit(k.base, k.su[0], k.su[1], juste);      // les points du joueur dépendent de ce qu'il sait déjà
      if (applique) tot[k.cible] = k.resultat;
      A.un('.apres', q).innerHTML = '<span><b' + (juste ? '>Oui ! ' : ' class="non">Non : ') + '</b>' + k.phrase + ' = ' + A.nombre(k.resultat) + '.' +
        (applique ? '' : ' Le pouvoir ne marche pas cette fois.') + '</span><button type="button" class="gros suite">Continuer</button>';
      A.son(juste);
    });
  }
  function jouerAtout(k) {
    var c = main.splice(k, 1)[0];
    if (c.effet.esquive) { etape = 'suite'; dessiner(A.echappe(c.nom) + ' : la manche est annulée, personne ne marque.'); return; }
    demander(c, 'moi', robotRepond);
  }
  // Le robot répond parfois, plus souvent quand il perd ; son calcul, c'est encore à l'enfant de le faire.
  function robotRepond() {
    if (mainRobot.length && Math.random() < (tot.robot < tot.moi ? 0.7 : 0.25)) demander(mainRobot.pop(), 'robot', comparer); else comparer();
  }
  function comparer() {
    if (tot.moi === tot.robot) { etape = 'suite'; dessiner('Égalité : ' + A.nombre(tot.moi) + ' partout. Personne ne marque.'); return; }
    etape = 'comparer'; dessiner('Qui gagne la manche ? Touche la carte qui a le plus de PV.');
  }
  function designer(camp) {
    var gagnant = tot.moi > tot.robot ? 'moi' : 'robot', juste = camp === gagnant, grand = Math.max(tot.moi, tot.robot), petit = Math.min(tot.moi, tot.robot);
    score[gagnant]++; etape = 'suite'; A.son(juste);
    dessiner((juste ? '<b>Oui !</b> ' : '<b class="non">Regarde bien :</b> ') + A.nombre(grand) + ' est plus grand que ' + A.nombre(petit) + '. ' + (gagnant === 'moi' ? 'Tu gagnes la manche !' : 'Le robot gagne la manche.'));
  }
  function finir() {
    var gagne = score.moi > score.robot, nul = score.moi === score.robot;
    if (gagne) A.paquets(1);
    zone.innerHTML = '<div class="fin"><p class="grand">Toi ' + score.moi + ' · ' + score.robot + ' Robot</p><p>' +
      (gagne ? 'Victoire ! Tu gagnes un paquet de cartes.' : nul ? 'Égalité avec le robot. La revanche ?' : 'Le robot gagne cette fois. La revanche ?') + '</p><p>' +
      (gagne ? '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> ' : '') + '<button type="button" class="gros rejouer">' + (gagne ? 'Rejouer' : 'Revanche') + '</button></p></div>';
  }

  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b) return;
    if (b.dataset.atout && etape === 'main') jouerAtout(+b.dataset.atout);
    else if (b.classList.contains('suite')) { if (fini()) finir(); else { manche++; nouvelleManche(); } }
    else if (b.classList.contains('attaque') && etape === 'main') robotRepond();
    else if (b.dataset.camp && etape === 'comparer') designer(b.dataset.camp);
    else if (b.classList.contains('ouvrir')) A.ouvrir(function () { b.remove(); });
    else if (b.classList.contains('rejouer')) commencer();
  });
  if (A.age() === '4') { location.replace('index.html'); return; }   // le duel compare de grands nombres : pour le grand
  A.barre('duel.html');
  commencer();
})();
