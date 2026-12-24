// La réserve des défis de « La course des dragons ». Chaque mission donne la liste complète de ses défis (reserve) :
// une partie en tire quelques-uns au hasard, du plus facile (niv 1) au plus difficile (niv 3). verifier.js les relit tous.
//
// Un défi se joue en étapes (pas) sur des zones garnies d'œufs, de perles (u) ou de boîtes de dix (d) :
//   mets    déplacer des objets d'une zone (de) vers une autre (vers) jusqu'au but ; bouton : l'enfant dit quand c'est prêt
//   choix   une bonne carte parmi trois          clavier  écrire le nombre qui manque (le « ? » du calcul)
//   touche  toucher la bonne zone                verse    trouver les deux nids qui remplissent la boîte de dix
//   saut    déplacer le dragon sur la droite numérique      pierre  toucher la pierre où il arrive
// À 7 ans, un défi se fait d'abord de tête (pas) ; secours montre la même chose avec les œufs.
(function () {
  'use strict';
  var M4 = [], M7 = [];
  function serie(a, b) { var l = []; for (; a <= b; a++) l.push(a); return l; }
  function suite(a, b) { return serie(a, b).join(', '); }
  function s(n) { return n > 1 ? 's' : ''; }
  function oeufs(n) { return n + ' œuf' + s(n); }
  function perles(n) { return n + ' perle' + s(n); }
  function sauts(n) { return n + ' saut' + s(n); }
  function diz(n) { return n + ' dizaine' + s(n); }
  // trois nombres voisins, dont le bon, rangés du plus petit au plus grand
  function voisins(bon, min, max, hasard) {
    var l = [bon], v = [bon - 1, bon + 1, bon - 2, bon + 2, bon - 3, bon + 3].filter(function (x) { return x >= min && x <= max; });
    while (l.length < 3) l.push(v.splice(Math.floor(hasard() * Math.min(3, v.length)), 1)[0]);
    return l.sort(function (a, b) { return a - b; });
  }
  function compteAvecMoi(n) { return n === 1 ? 'Regarde bien : il y en a 1, tout seul.' : 'Compte avec moi : ' + suite(1, n) + '.'; }

  /* ═════════════ 4 ANS ═════════════ */
  M4.push({
    id: 'compter', titre: 'Compter les œufs', court: 'Compter', icone: 'compter', plan: [1, 1, 2, 2, 3],
    savoir: 'Le dernier nombre que je dis, c’est combien il y en a en tout.',
    reserve: function (h) {
      return serie(2, 10).map(function (n) {
        return { niv: n < 5 ? 1 : n < 8 ? 2 : 3, cle: 'compter' + n, n: n,
          zones: [{ id: 'pre', forme: 'pre', u: n, cap: n }, { id: 'nid', forme: 'nid', u: 0, cap: n }],
          pas: [{ t: 'mets', dire: 'Mets tous les œufs dans le nid.', de: ['pre'], vers: ['nid'], quoi: 'u', but: { nid: n }, compte: 1 },
            { t: 'choix', dire: 'Combien d’œufs dans le nid ?', o: voisins(n, 1, 10, h), bon: n, montre: 'nid', aide: function () { return compteAvecMoi(n); } }],
          fait: suite(1, n) + ' : il y a ' + oeufs(n) + '.' };
      });
    }
  });
  M4.push({
    id: 'coup', titre: 'D’un coup d’œil', court: 'Coup d’œil', icone: 'coup', plan: [1, 1, 2, 2, 3],
    savoir: 'Sur un dé, 4, c’est 2 et encore 2. Et 5, c’est 4 et un au milieu.',
    reserve: function (h) {
      var l = [];
      serie(1, 6).forEach(function (n) {
        var niv = n < 4 ? 1 : n < 6 ? 2 : 3, pts = n + ' point' + s(n), dgt = n + ' doigt' + s(n);
        l.push({ niv: niv, cle: 'mainde' + n, n: n, sujet: { mains: n }, zones: [],
          pas: [{ t: 'choix', forme: 'de', dire: 'Combien de doigts ? Touche le bon dé.', o: voisins(n, 1, 6, h), bon: n, aide: function (r) { return 'Ce dé montre ' + r + '. Il y a ' + dgt + ' : cherche le dé avec ' + pts + '.'; } }], fait: dgt + ', ' + pts + ' : c’est ' + n + '.' });
        l.push({ niv: niv, cle: 'demain' + n, n: n, sujet: { de: n }, zones: [],
          pas: [{ t: 'choix', forme: 'mains', dire: 'Combien de points ? Touche les bons doigts.', o: voisins(n, 1, 6, h), bon: n, aide: function (r) { return 'Ici, ' + r + ' doigt' + s(r) + '. Le dé montre ' + pts + ' : cherche ' + dgt + '.'; } }], fait: pts + ', ' + dgt + ' : c’est ' + n + '.' });
        if (n > 1) l.push({ niv: niv, cle: 'refais' + n, n: n, sujet: { de: n }, perles: 1,
          zones: [{ id: 'pre', forme: 'pre', u: 8, cap: 8, c: 'd' }, { id: 'nid', forme: 'nid', u: 0, cap: 8 }],
          pas: [{ t: 'mets', dire: 'Mets autant de perles que de points.', de: ['pre'], vers: ['nid'], quoi: 'u', but: { nid: n }, bouton: 1,
            aide: function (z) { return 'Tu as mis ' + perles(z.nid) + '. Le dé montre ' + pts + '. ' + (z.nid < n ? 'Il en manque.' : 'Il y en a trop.'); } }],
          fait: pts + ', ' + perles(n) + ' : c’est autant.' });
      });
      return l;
    }
  });
  M4.push({
    id: 'plus', titre: 'Un de plus', court: 'Un de plus', icone: 'plus', plan: [1, 1, 2, 2, 3],
    savoir: 'Un de plus, c’est le nombre juste après.',
    reserve: function (h) {
      return serie(1, 9).map(function (n) {
        return { niv: n < 4 ? 1 : n < 7 ? 2 : 3, cle: 'plus' + n, n: n,
          zones: [{ id: 'nid', forme: 'nid', u: n, cap: n + 1 }, { id: 'pre', forme: 'pre', u: 1, cap: 1, c: 'b' }],
          pas: [{ t: 'mets', dire: 'Il y a ' + oeufs(n) + ' dans le nid. Ajoute l’œuf bleu.', de: ['pre'], vers: ['nid'], quoi: 'u', but: { nid: n + 1 } },
            { t: 'choix', dire: n + ', et un de plus : combien ?', o: voisins(n + 1, 1, 10, h), bon: n + 1, montre: 'nid', aide: function () { return 'Il y en avait ' + n + '. Juste après ' + n + ', on dit ' + (n + 1) + '.'; } }],
          fait: n + ', et un de plus : ' + (n + 1) + '.' };
      });
    }
  });
  M4.push({
    id: 'moins', titre: 'Un de moins', court: 'Un de moins', icone: 'moins', plan: [1, 1, 2, 2, 3],
    savoir: 'Un de moins, c’est le nombre juste avant.',
    reserve: function (h) {
      return serie(2, 10).map(function (n) {
        return { niv: n < 5 ? 1 : n < 8 ? 2 : 3, cle: 'moins' + n, n: n,
          zones: [{ id: 'nid', forme: 'nid', u: n, cap: n }, { id: 'pre', forme: 'pre', u: 0, cap: 1 }],
          pas: [{ t: 'mets', dire: 'Il y a ' + oeufs(n) + '. Sors un œuf du nid.', de: ['nid'], vers: ['pre'], quoi: 'u', but: { pre: 1, nid: n - 1 } },
            { t: 'choix', dire: n + ', et un de moins : combien dans le nid ?', o: voisins(n - 1, 1, 10, h), bon: n - 1, montre: 'nid', aide: function () { return 'Il y en avait ' + n + '. Juste avant ' + n + ', il y a ' + (n - 1) + '.'; } }],
          fait: n + ', et un de moins : ' + (n - 1) + '.' };
      });
    }
  });
  M4.push({
    id: 'comparer', titre: 'Plus, moins, autant', court: 'Comparer', icone: 'comparer', plan: [1, 1, 2, 2, 3],
    savoir: 'Je fais des paires : là où il en reste, il y en a plus.',
    reserve: function () {
      var l = [];
      serie(1, 8).forEach(function (a) {
        serie(1, 8).forEach(function (b) {
          var e = Math.abs(a - b), grand = a > b ? 'g' : 'd', petit = a > b ? 'd' : 'g';
          if (!e || Math.max(a, b) < 3) return;
          ['plus', 'moins'].forEach(function (q) {
            if (q === 'moins' && e > 3) return;
            l.push({ niv: q === 'plus' && e > 2 ? 1 : e === 1 && Math.max(a, b) > 5 ? 3 : 2, cle: q + a + '-' + b, a: a, b: b, q: q, comparer: 1,
              zones: [{ id: 'g', forme: 'nid', u: a, cap: 8, c: 'a' }, { id: 'd', forme: 'nid', u: b, cap: 8, c: 'c' }],
              pas: [{ t: 'touche', dire: 'Touche le nid où il y a le ' + q + ' d’œufs.', parmi: ['g', 'd'], bon: q === 'plus' ? grand : petit,
                aide: function () { return 'Un œuf avec un œuf, ça fait des paires. ' + (e > 1 ? 'Les œufs tout seuls sont' : 'L’œuf tout seul est') + ' là où il y en a le plus.' + (q === 'moins' ? ' On cherche l’autre nid.' : ''); } }],
              fait: Math.max(a, b) + ', c’est plus que ' + Math.min(a, b) + '.' });
          });
          if (a > b && e < 4) l.push({ niv: 3, cle: 'autant' + a + '-' + b, a: a, b: b, q: 'autant', comparer: 1,
            zones: [{ id: 'g', forme: 'nid', u: a, cap: 8, c: 'a' }, { id: 'd', forme: 'nid', u: b, cap: 8, c: 'c' }, { id: 'pre', forme: 'pre', u: 4, cap: 4, c: 'c' }],
            pas: [{ t: 'mets', dire: 'Mets autant d’œufs violets que d’œufs rouges.', de: ['pre'], vers: ['d'], quoi: 'u', but: { g: a, d: a }, bouton: 1,
              aide: function (z) { return 'Il y a ' + z.g + ' œuf' + s(z.g) + ' rouge' + s(z.g) + ' et ' + z.d + ' violet' + s(z.d) + '. ' + (z.d < z.g ? 'Il manque des violets.' : 'Il y a trop de violets.'); } }],
            fait: a + ' et ' + a + ' : il y en a autant.' });
        });
      });
      return l;
    }
  });
  M4.push({
    id: 'reunir', titre: 'Tous ensemble', court: 'Réunir', icone: 'reunir', plan: [1, 1, 2, 2, 3],
    savoir: 'Pour réunir, je mets tout ensemble et je compte tout.',
    reserve: function (h) {
      var l = [];
      serie(1, 5).forEach(function (a) {
        serie(1, 5).forEach(function (b) {
          var n = a + b; if (n < 3) return;
          l.push({ niv: n < 6 ? 1 : n < 8 ? 2 : 3, cle: 'reunir' + a + '-' + b, a: a, b: b,
            zones: [{ id: 'x', forme: 'pre', u: a, cap: a, c: 'a' }, { id: 'y', forme: 'pre', u: b, cap: b, c: 'b' }, { id: 'nid', forme: 'nid', u: 0, cap: n }],
            pas: [{ t: 'mets', dire: 'Mets tous les œufs ensemble dans le nid.', de: ['x', 'y'], vers: ['nid'], quoi: 'u', but: { nid: n }, compte: 1 },
              { t: 'choix', dire: a + ' et encore ' + b + ' : combien en tout ?', o: voisins(n, 1, 10, h), bon: n, montre: 'nid', aide: function () { return compteAvecMoi(n); } }],
            fait: a + ' et ' + b + ', ça fait ' + n + '.' });
        });
      });
      return l;
    }
  });
  M4.push({
    id: 'partager', titre: 'Partager en deux', court: 'Partager', icone: 'partager', plan: [1, 1, 2, 2, 3],
    savoir: 'Partager en deux parts égales, c’est donner autant à chacun.',
    reserve: function (h) {
      var l = [];
      serie(1, 5).forEach(function (k) {
        [0, 1].forEach(function (v) {   // des perles à donner, ou des œufs à ranger dans deux nids
          var quoi = v ? oeufs : perles;
          l.push({ niv: k < 3 ? 1 : k < 5 ? 2 : 3, cle: 'partager' + k + 'v' + v, k: k, perles: v ? 0 : 1,
            zones: [{ id: 'g', forme: v ? 'nid' : 'bebe', u: 0, cap: Math.min(10, 2 * k) }, { id: 'pre', forme: 'pre', u: 2 * k, cap: 2 * k, c: v ? 'b' : 'd' }, { id: 'd', forme: v ? 'nid' : 'bebe', u: 0, cap: Math.min(10, 2 * k) }],
            pas: [{ t: 'mets', dire: v ? 'Range tous les œufs : autant dans chaque nid.' : 'Donne toutes les perles : autant à chaque dragon.', de: ['pre'], vers: ['g', 'd'], quoi: 'u', but: { g: k, d: k }, bouton: 1,
              aide: function (z) { return z.pre ? 'Il reste encore ' + quoi(z.pre) + (v ? ' à ranger.' : ' à donner.') : 'D’un côté ' + z.g + ', de l’autre ' + z.d + '. Ce n’est pas autant. Un pour toi, un pour toi !'; } },
            { t: 'choix', dire: 'Combien de chaque côté ?', o: voisins(k, 1, 10, h), bon: k, montre: 'g', aide: function () { return 'Compte d’un seul côté. ' + compteAvecMoi(k); } }],
            fait: quoi(2 * k) + ' en deux parts égales : ' + k + ' et ' + k + '.' });
        });
      });
      return l;
    }
  });
  M4.push({
    id: 'piste', titre: 'Le chemin de pierres', court: 'Les sauts', icone: 'piste', plan: [1, 1, 2, 2, 3],
    savoir: 'Je compte les sauts, pas la pierre où je suis déjà.',
    reserve: function () {
      var l = [];
      serie(1, 9).forEach(function (d) {
        serie(1, 6).forEach(function (n) {
          if (d + n > 10) return;
          l.push({ niv: n < 3 ? 1 : n < 4 ? 2 : 3, cle: 'piste' + d + '-' + n, d: d, n: n, sujet: { de: n }, zones: [],
            pas: [{ t: 'pierre', dire: n === 1 ? 'Le dragon fait 1 saut. Où arrive-t-il ?' : 'Le dragon fait ' + n + ' sauts. Où arrive-t-il ?', de: d, sauts: n, bon: d + n,
              aide: function () { return 'Il est déjà sur ' + d + '. Son premier saut l’amène sur ' + (d + 1) + '. Compte ' + sauts(n) + '.'; } }],
            fait: 'De ' + d + ', avec ' + sauts(n) + ', il arrive sur ' + (d + n) + '.' });
        });
      });
      return l;
    }
  });
  M4.push({
    id: 'mains', titre: 'Une main et encore', court: '5 et encore', icone: 'mains', plan: [1, 1, 2, 2, 3],
    savoir: 'Après une main pleine, je continue : 5, puis 6, 7, 8, 9, 10.',
    reserve: function (h) {
      var l = [];
      serie(6, 10).forEach(function (n) {
        var niv = n < 8 ? 1 : n < 10 ? 2 : 3, r = n - 5, f = n + ', c’est 5 et encore ' + r + '.';
        l.push({ niv: niv, cle: 'mains' + n, n: n, sujet: { mains: n },
          zones: [{ id: 'boite', forme: 'boite10', u: 5, cap: 10, c: 'a' }, { id: 'pre', forme: 'pre', u: 5, cap: 5, c: 'b' }],
          pas: [{ t: 'mets', dire: 'Une main, c’est 5 œufs rouges. Mets un œuf bleu pour chaque doigt de l’autre main.', de: ['pre'], vers: ['boite'], quoi: 'u', but: { boite: n }, bouton: 1,
            aide: function (z) { return 'L’autre main montre ' + r + ' doigt' + s(r) + '. Tu as mis ' + (z.boite - 5) + ' œuf' + s(z.boite - 5) + ' bleu' + s(z.boite - 5) + '.'; } },
          { t: 'choix', dire: '5 et encore ' + r + ' : combien ?', o: voisins(n, 5, 10, h), bon: n, montre: 'boite', aide: function () { return 'Ne recommence pas à 1. La main pleine, c’est 5, et tu continues : ' + suite(6, n) + '.'; } }], fait: f });
        l.push({ niv: niv, cle: 'boitemains' + n, n: n, zones: [{ id: 'boite', forme: 'boite10', u: 5, plus: r, cap: 10, c: 'a' }],
          pas: [{ t: 'choix', forme: 'mains', dire: 'Combien d’œufs ? Touche les bonnes mains.', o: voisins(n, 5, 10, h), bon: n, montre: 'boite', aide: function (x) { return 'Ici, il y a ' + x + ' doigts. Dans la boîte : 5 œufs rouges et encore ' + r + ' bleu' + s(r) + '.'; } }], fait: f });
      });
      return l;
    }
  });
  M4.push({ id: 'vol', titre: 'Le grand vol', court: 'Le grand vol', icone: 'vol', melange: ['compter', 'plus', 'moins', 'comparer', 'reunir', 'partager', 'piste', 'mains'], plan: [2, 2, 2, 2, 3, 3], savoir: 'Compter, comparer, réunir, partager : je choisis la bonne ruse.' });

  /* ═════════════ 7 ANS ═════════════ */
  // clavier final commun : le même calcul, de tête ou après avoir bougé les œufs
  function deTete(q) {
    var c = { t: 'clavier', dire: q.dire || 'Calcule de tête.', calc: q.calc, bon: q.bon, aide: q.aide };
    q.pas = [c];
    q.secours.pas.push({ t: 'clavier', dire: q.fin || 'Alors, combien ?', calc: q.calc, bon: q.bon, aide: q.aide2 || q.aide });
    return q;
  }
  M7.push({
    id: 'dix', titre: 'Les amis de 10', icone: 'dix', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Les amis de 10 : 9 et 1, 8 et 2, 7 et 3, 6 et 4, 5 et 5.',
    reserve: function () {
      var l = [];
      serie(1, 9).forEach(function (a) {
        var b = 10 - a, formes = [[a + ' + ? = 10', a > 4 ? 1 : 2], ['? + ' + a + ' = 10', a > 4 ? 2 : 3], ['10 − ' + a + ' = ?', 3]];
        formes.forEach(function (f, i) {
          l.push(deTete({ niv: f[1], cle: 'dix' + i + '-' + a, a: a, calc: f[0], bon: b, dire: i === 2 ? 'Pense à l’ami de ' + a + '.' : 'Qui est l’ami de ' + a + ' pour faire 10 ?',
            secours: { zones: [{ id: 'boite', forme: 'boite10', u: a, cap: 10, c: 'a' }, { id: 'pre', forme: 'pre', u: 9, cap: 9, c: 'b' }],
              pas: [{ t: 'mets', dire: 'Il y a ' + oeufs(a) + ' dans la boîte de 10. Remplis-la.', de: ['pre'], vers: ['boite'], quoi: 'u', but: { boite: 10 }, compte: 2 }] },
            fin: 'Combien d’œufs bleus as-tu ajoutés pour arriver à 10 ?',
            aide: function (r) { return r > 10 ? 'C’est trop grand : la boîte n’a que 10 places.' : a + ' + ' + r + ' = ' + (a + r) + ', ça ne fait pas 10.'; },
            fait: a + ' + ' + b + ' = 10' + (i === 2 ? ', donc 10 − ' + a + ' = ' + b : '') + '.' }));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'double', titre: 'Les doubles', icone: 'double', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Doubler, c’est ajouter le même nombre : 6 + 6 = 12, 7 + 7 = 14, 8 + 8 = 16, 9 + 9 = 18.',
    reserve: function () {
      var l = [];
      serie(2, 10).forEach(function (n) {
        var niv = n < 6 ? 1 : n < 8 ? 2 : n === 10 ? 2 : 3, t = 2 * n;
        var par5 = n > 5 && n < 10 ? n + ' + ' + n + ' : 5 et 5 font 10, ' + (n - 5) + ' et ' + (n - 5) + ' font ' + 2 * (n - 5) + '. En tout, ' + t + '.' : n + ' + ' + n + ' = ' + t + '.';
        [[n + ' + ' + n + ' = ?', 'Les deux ailes portent autant de perles.'], ['double de ' + n + ' = ?', 'Le double, c’est deux fois le même nombre.']].forEach(function (f, i) {
          l.push(deTete({ niv: niv, cle: 'double' + i + '-' + n, n: n, genre: 'double', perles: 1, calc: f[0], bon: t, dire: f[1],
            secours: { zones: [{ id: 'g', forme: 'aile', u: n, cap: 10, c: 'c' }, { id: 'd', forme: 'aile', u: 0, cap: 10, c: 'c' }, { id: 'pre', forme: 'pre', u: 10, cap: 10, c: 'c' }],
              pas: [{ t: 'mets', dire: 'Une aile porte ' + perles(n) + '. Mets-en autant sur l’autre aile.', de: ['pre'], vers: ['d'], quoi: 'u', but: { g: n, d: n } }] },
            fin: n > 5 && n < 10 ? 'Réunis les deux lignes de 5, puis le reste. Combien en tout ?' : 'Combien de perles en tout ?',
            aide: function (r) { return r === n ? n + ', c’est une seule aile. Il faut compter les deux.' : r === t + 1 || r === t - 1 ? 'Tout près ! Recompte avec les perles.' : 'Il faut ajouter ' + n + ' à ' + n + '. Regarde avec les perles.'; }, fait: par5 }));
        });
        if (n > 2 && n < 10) l.push(deTete({ niv: n < 6 ? 2 : 3, cle: 'moitie' + n, n: n, genre: 'moitie', perles: 1, calc: 'moitié de ' + t + ' = ?', bon: n, dire: 'La moitié, c’est une des deux parts égales.',
          secours: { zones: [{ id: 'g', forme: 'aile', u: 0, cap: 10 }, { id: 'pre', forme: 'pre', u: t, cap: t, c: 'c' }, { id: 'd', forme: 'aile', u: 0, cap: 10 }],
            pas: [{ t: 'mets', dire: 'Partage les ' + t + ' perles : autant sur chaque aile.', de: ['pre'], vers: ['g', 'd'], quoi: 'u', but: { g: n, d: n }, bouton: 1,
              aide: function (z) { return z.pre ? 'Il reste ' + perles(z.pre) + ' à placer.' : z.g + ' d’un côté et ' + z.d + ' de l’autre : ce n’est pas égal.'; } }] },
          fin: 'Combien de perles sur une seule aile ?',
          aide: function (r) { return r === 2 * t ? 'Ça, c’est le double de ' + t + '. La moitié est plus petite.' : r + ' + ' + r + ' = ' + 2 * r + ', et il faut ' + t + '.'; }, fait: n + ' + ' + n + ' = ' + t + ', donc la moitié de ' + t + ' est ' + n + '.' }));
      });
      return l;
    }
  });
  M7.push({
    id: 'presque', titre: 'Les presque doubles', icone: 'presque', plan: [1, 1, 2, 2, 3, 3],
    savoir: '6 + 7, c’est presque 6 + 6 : ça fait 12, et encore 1, donc 13.',
    reserve: function () {
      var l = [];
      serie(2, 9).forEach(function (n) {
        [0, 1].forEach(function (inv) {
          var a = inv ? n + 1 : n, b = inv ? n : n + 1, t = 2 * n + 1, gros = inv ? 'g' : 'd', but = { part: 1 }; but[gros] = n;
          l.push(deTete({ niv: n < 5 ? 1 : n < 7 ? 2 : 3, cle: 'presque' + a + '-' + b, a: a, b: b, perles: 1, calc: a + ' + ' + b + ' = ?', bon: t, dire: 'Cherche le double caché.',
            secours: { zones: [{ id: 'g', forme: 'aile', u: a, cap: 10, c: 'c' }, { id: 'd', forme: 'aile', u: b, cap: 10, c: 'c' }, { id: 'part', forme: 'part', u: 0, cap: 1 }],
              pas: [{ t: 'mets', dire: 'Une aile a une perle de plus. Mets cette perle à part.', de: [gros], vers: ['part'], quoi: 'u', but: but, ailleurs: 'Cette aile a déjà le bon nombre. Regarde l’autre.' },
                { t: 'clavier', dire: 'Les deux ailes sont pareilles. Combien de perles sur les ailes ?', calc: n + ' + ' + n + ' = ?', bon: 2 * n, aide: function () { return 'C’est un double : ' + n + ' et encore ' + n + '.'; } }] },
            fin: 'Ajoute la perle mise à part.',
            aide: function (r) { return r === 2 * n ? 'Ça, c’est ' + n + ' + ' + n + '. Il y a une perle de plus.' : r === 2 * n + 2 ? 'Ça, c’est ' + (n + 1) + ' + ' + (n + 1) + '. Il y a une perle de moins.' : 'Pense au double : ' + n + ' + ' + n + ', et encore 1.'; },
            fait: a + ' + ' + b + ' = ' + n + ' + ' + n + ' + 1 = ' + t + '.' }));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'passer', titre: 'Passer par 10', icone: 'passer', plan: [1, 1, 2, 2, 3, 3],
    savoir: '8 + 5 : je prends 2 dans 5 pour aller à 10, il reste 3. 10 + 3 = 13.',
    reserve: function () {
      var l = [];
      serie(6, 9).forEach(function (g) {
        serie(2, 9).forEach(function (p) {
          if (p >= g || g + p < 11) return;
          [0, 1].forEach(function (inv) {
            var a = inv ? p : g, b = inv ? g : p, m = 10 - g, r = p - m, t = g + p;
            l.push(deTete({ niv: inv ? 3 : g === 9 ? 1 : g === 8 ? 2 : 3, cle: 'passer' + a + '-' + b, a: a, b: b, calc: a + ' + ' + b + ' = ?', bon: t, dire: inv ? 'Commence par le plus grand et passe par 10.' : 'Passe par 10.',
              secours: { zones: [{ id: 'boite', forme: 'boite10', u: g, cap: 10, c: 'a' }, { id: 'pre', forme: 'pre', u: p, cap: p, c: 'b' }],
                pas: [{ t: 'mets', dire: 'Prends des œufs bleus pour remplir la boîte de 10.', de: ['pre'], vers: ['boite'], quoi: 'u', but: { boite: 10 }, compte: 2 },
                  { t: 'clavier', dire: 'La boîte est pleine : ' + g + ' + ' + m + ' = 10. Combien d’œufs bleus restent dehors ?', calc: p + ' = ' + m + ' + ?', bon: r, aide: function () { return 'Tu avais ' + p + ' œufs bleus et tu en as rangé ' + m + '. Compte ceux qui restent dehors.'; } }] },
              fin: '10 dans la boîte, et ' + r + ' dehors. Combien en tout ?',
              aide: function (x) { return x === t - 10 ? 'Tu as oublié la boîte pleine : elle vaut 10.' : x === 10 ? '10, c’est la boîte pleine. Il reste des œufs à ajouter.' : 'De ' + g + ' à 10, il manque ' + m + '. Prends ' + m + ' dans ' + p + '.'; },
              fait: a + ' + ' + b + ' = ' + g + ' + ' + m + ' + ' + r + ' = 10 + ' + r + ' = ' + t + '.' }));
          });
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'trois', titre: 'Le 10 caché', icone: 'trois', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Dans une addition, je change l’ordre si ça m’aide : 7 + 5 + 3 = 7 + 3 + 5 = 10 + 5 = 15.',
    reserve: function () {
      var l = [];
      serie(1, 9).forEach(function (x) {
        var y = 10 - x;
        serie(2, 9).forEach(function (z) {
          if (z === x || z === y) return;   // sinon deux paires feraient 10
          [[x, y, z, 1], [z, x, y, 2], [x, z, y, 3]].forEach(function (o) {
            var v = o.slice(0, 3), noms = ['x', 'y', 'z'], bonne = noms.filter(function (_, i) { return i !== v.indexOf(z); });
            l.push(deTete({ niv: o[3], cle: 'trois' + v.join('-'), v: v, calc: v.join(' + ') + ' = ?', bon: 10 + z, dire: 'Cherche d’abord les deux nombres qui font 10.',
              secours: { zones: v.map(function (n, i) { return { id: noms[i], forme: 'nid', u: n, cap: 9, c: 'abc'.charAt(i), nombre: 1 }; }).concat([{ id: 'boite', forme: 'boite10', u: 0, cap: 10 }]),
                pas: [{ t: 'verse', dire: 'Touche les deux nids qui remplissent juste la boîte de 10.', parmi: noms, vers: 'boite', somme: 10, bonne: bonne,
                  aide: function (a, b) { return a + ' et ' + b + ' font ' + (a + b) + ' : ' + (a + b > 10 ? 'ça déborde.' : 'la boîte n’est pas pleine.'); } }] },
              fin: 'La boîte fait 10. Ajoute le dernier nid.',
              aide: function (r) { return r === 10 ? 'Tu as trouvé le 10. Il reste ' + z + ' à ajouter.' : 'Regarde ' + x + ' et ' + y + ' : ensemble, ils font 10.'; },
              fait: x + ' + ' + y + ' = 10, et 10 + ' + z + ' = ' + (10 + z) + '.' }));
          });
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'reculer', titre: 'Reculer en passant par 10', icone: 'reculer', plan: [1, 1, 2, 2, 3, 3],
    savoir: '13 − 5 : je recule de 3 jusqu’à 10, puis encore de 2. J’arrive à 8.',
    reserve: function () {
      var l = [];
      serie(11, 16).forEach(function (a) {
        serie(2, 8).forEach(function (b) {
          var m = a - 10, r = b - m, t = a - b;
          if (r < 1 || t < 5) return;
          l.push(deTete({ niv: b < 5 ? 1 : b < 7 ? 2 : 3, cle: 'reculer' + a + '-' + b, a: a, b: b, calc: a + ' − ' + b + ' = ?', bon: t, dire: 'Recule sur la droite, en passant par 10.',
            secours: { piste: { min: 3, max: 17, de: a }, zones: [],
              pas: [{ t: 'saut', dire: 'Recule d’abord de ' + a + ' jusqu’à 10.', de: a, vers: 10, aide: function (x) { return x > 10 ? 'Tu es sur ' + x + '. Recule encore jusqu’à 10.' : x < 10 ? 'Tu as dépassé 10. Reviens dessus.' : ''; } },
                { t: 'clavier', dire: 'Tu as reculé de ' + m + '. Il faut reculer de ' + b + ' en tout. Combien encore ?', calc: b + ' = ' + m + ' + ?', bon: r, aide: function () { return 'Tu dois faire ' + sauts(b) + ' et tu en as déjà fait ' + m + '.'; } },
                { t: 'saut', dire: 'Recule encore de ' + r + '.', de: 10, vers: t, aide: function (x) { return 'De 10 à ' + x + ', tu as ' + (x > 10 ? 'avancé. Il faut reculer.' : x === 10 ? 'fait 0 saut.' : 'fait ' + sauts(10 - x) + '. Il en faut ' + r + '.'); } }] },
            fin: 'Où es-tu arrivé ?',
            aide: function (x) { return x === a + b ? 'Tu as ajouté. Ici, on enlève ' + b + '.' : x === t + 1 ? 'Tout près ! Le nombre de départ ne compte pas comme un saut.' : 'De ' + a + ' à 10, on recule de ' + m + '. Puis encore de ' + r + '.'; },
            fait: a + ' − ' + b + ' = ' + a + ' − ' + m + ' − ' + r + ' = 10 − ' + r + ' = ' + t + '.' }));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'dizaines', titre: 'Les grandes dizaines', icone: 'dizaines', plan: [1, 1, 2, 2, 3, 3],
    savoir: '30 + 40, c’est 3 dizaines et 4 dizaines : 7 dizaines, donc 70.',
    reserve: function () {
      var l = [];
      serie(1, 8).forEach(function (x) {
        serie(1, 8).forEach(function (y) {
          [0, 3, 4, 6].forEach(function (u) {
            if (u && x + y > 6) return;
            var a = 10 * x + u, b = 10 * y, t = a + b;
            if (x + y <= 9 && x + y > 2) l.push(deTete({ niv: u ? 3 : 1, cle: 'diz+' + a + '-' + b, a: a, b: b, op: '+', calc: a + ' + ' + b + ' = ?', bon: t, dire: 'Compte les dizaines.',
              secours: { zones: [{ id: 'nid', forme: 'nid', d: x, u: u, capd: x + y, cap: u, c: 'a' }, { id: 'pre', forme: 'pre', d: y, u: 0, capd: y, cap: 0, c: 'b' }],
                pas: [{ t: 'mets', dire: 'Une boîte pleine, c’est une dizaine. Mets toutes les boîtes ensemble.', de: ['pre'], vers: ['nid'], quoi: 'd', but: { nid: t, pre: 0 } }] },
              fin: 'Combien d’œufs en tout ?',
              aide: function (r) { return r === x + y && !u ? r + ', c’est le nombre de dizaines. ' + diz(x + y) + ', ça s’écrit ' + t + '.' : 'Ajoute seulement les dizaines : ' + x + ' et ' + y + '.' + (u ? ' Les ' + u + ' unités ne bougent pas.' : ''); },
              fait: diz(x) + ' et ' + diz(y) + ', ça fait ' + diz(x + y) + ' : ' + a + ' + ' + b + ' = ' + t + '.' }));
            if (x > y && x > 2 && (!u || x < 7)) l.push(deTete({ niv: u ? 3 : 2, cle: 'diz-' + a + '-' + b, a: a, b: b, op: '−', calc: a + ' − ' + b + ' = ?', bon: a - b, dire: 'Compte les dizaines.',
              secours: { zones: [{ id: 'nid', forme: 'nid', d: x, u: u, capd: x, cap: u, c: 'a' }, { id: 'part', forme: 'part', d: 0, u: 0, capd: y, cap: 0 }],
                pas: [{ t: 'mets', dire: 'Enlève ' + b + ' œufs, donc ' + y + ' boîte' + s(y) + ' de 10.', de: ['nid'], vers: ['part'], quoi: 'd', but: { nid: a - b, part: b } }] },
              fin: 'Combien d’œufs dans le nid ?',
              aide: function (r) { return r === a + b ? 'Tu as ajouté. Ici, on enlève.' : r === x - y && !u ? r + ', c’est le nombre de dizaines. ' + diz(x - y) + ', ça s’écrit ' + (a - b) + '.' : 'Enlève seulement des dizaines : ' + x + ' moins ' + y + '.' + (u ? ' Les ' + u + ' unités ne bougent pas.' : ''); },
              fait: diz(x) + ' moins ' + diz(y) + ', ça fait ' + diz(x - y) + ' : ' + a + ' − ' + b + ' = ' + (a - b) + '.' }));
          });
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'avancer', titre: 'Avancer pour soustraire', icone: 'avancer', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Quand deux nombres sont proches, j’avance du petit au grand : de 28 à 31, il y a 3 sauts, donc 31 − 28 = 3.',
    reserve: function () {
      var l = [];
      function ajoute(a, e, niv) {
        var b = a - e;
        l.push(deTete({ niv: niv, cle: 'avancer' + a + '-' + b, a: a, b: b, calc: a + ' − ' + b + ' = ?', bon: e, dire: b + ' et ' + a + ' sont proches. Combien de sauts entre les deux ?',
          secours: { piste: { min: b - 3, max: a + 3, de: b }, zones: [],
            pas: [{ t: 'saut', dire: 'Pars de ' + b + ' et avance jusqu’à ' + a + '.', de: b, vers: a, aide: function (x) { return 'Tu es sur ' + x + '. Il faut arriver sur ' + a + '.'; } }] },
          fin: 'Combien de sauts as-tu faits ?',
          aide: function (x) { return x === a + b ? 'Tu as ajouté. Ici, on cherche l’écart entre ' + b + ' et ' + a + '.' : x === e + 1 ? 'Tout près ! Compte les sauts, pas les nombres.' : 'Pars de ' + b + ' et avance jusqu’à ' + a + ' en comptant les sauts.'; },
          fait: 'De ' + b + ' à ' + a + ', il y a ' + sauts(e) + ' : ' + a + ' − ' + b + ' = ' + e + '.' }));
      }
      serie(8, 19).forEach(function (a) { [2, 3].forEach(function (e) { ajoute(a, e, 1); }); });
      [20, 21, 22, 30, 31, 32].forEach(function (a) { [2, 3, 4].forEach(function (e) { if (a - e < a - a % 10) ajoute(a, e, 2); }); });
      [40, 41, 42, 43, 50, 51, 52, 61, 62, 63].forEach(function (a) { [4, 5].forEach(function (e) { if (a - e < a - a % 10) ajoute(a, e, 3); }); });
      return l;
    }
  });
  M7.push({
    id: 'neuf', titre: 'Ajouter 9', icone: 'neuf', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Ajouter 9, c’est ajouter 10, puis enlever 1 : 36 + 9 = 46 − 1 = 45.',
    reserve: function () {
      var l = [];
      serie(3, 68).forEach(function (a) {
        var d = Math.floor(a / 10), u = a % 10; if (!u) return;
        l.push(deTete({ niv: a < 10 ? 1 : a < 30 ? 2 : 3, cle: 'neuf' + a, a: a, calc: a + ' + 9 = ?', bon: a + 9, dire: '9, c’est presque 10.',
          secours: { zones: [{ id: 'nid', forme: 'nid', d: d, u: u, capd: d + 1, cap: u, c: 'a' }, { id: 'pre', forme: 'pre', d: 1, u: 0, capd: 1, cap: 0, c: 'a' }, { id: 'part', forme: 'part', u: 0, cap: 1 }],
            pas: [{ t: 'mets', dire: 'Ajoute une boîte de 10. C’est 1 de trop, on l’enlèvera après.', de: ['pre'], vers: ['nid'], quoi: 'd', but: { nid: a + 10 } },
              { t: 'clavier', dire: 'Combien d’œufs maintenant ?', calc: a + ' + 10 = ?', bon: a + 10, aide: function () { return 'Une boîte de plus, c’est une dizaine de plus. Les unités ne changent pas.'; } },
              { t: 'mets', dire: 'On voulait ajouter 9, pas 10. Enlève un œuf.', de: ['nid'], vers: ['part'], quoi: 'u', but: { part: 1, nid: a + 9 } }] },
          fin: 'Alors, combien ?',
          aide: function (r) { return r === a + 10 ? 'Ça, c’est ' + a + ' + 10. Enlève 1.' : r === a + 11 ? 'Après avoir ajouté 10, il faut enlever 1, pas l’ajouter.' : r === a - 9 ? 'Tu as enlevé 9. Ici, on ajoute.' : 'Ajoute d’abord 10 : ' + a + ' + 10 = ' + (a + 10) + '. Puis enlève 1.'; },
          fait: a + ' + 9 = ' + (a + 10) + ' − 1 = ' + (a + 9) + '.' }));
      });
      return l;
    }
  });
  /* les petits problèmes : d'abord choisir le bon calcul, ensuite le faire */
  function reunirPb(a, b) { return { zones: [{ id: 'x', forme: 'pre', u: a, cap: a, c: 'a' }, { id: 'y', forme: 'pre', u: b, cap: b, c: 'b' }, { id: 'nid', forme: 'nid', u: 0, cap: a + b }], pas: [{ t: 'mets', dire: 'Mets tout ensemble dans le nid.', de: ['x', 'y'], vers: ['nid'], quoi: 'u', but: { nid: a + b } }] }; }
  function enleverPb(a, b) { return { zones: [{ id: 'nid', forme: 'nid', u: a, cap: a, c: 'a' }, { id: 'part', forme: 'part', u: 0, cap: b }], pas: [{ t: 'mets', dire: 'Il y en a ' + a + ' dans le nid. Mets-en ' + b + ' à part.', de: ['nid'], vers: ['part'], quoi: 'u', but: { nid: a - b, part: b } }] }; }
  var HISTOIRES = [
    { id: 'pond', niv: 1, op: '+', txt: function (a, b) { return 'Il y a ' + a + ' œufs dans le nid. La maman dragon en pond encore ' + b + '. Combien d’œufs y a-t-il maintenant ?'; }, dit: 'De nouveaux œufs arrivent : on ajoute.' },
    { id: 'vole', niv: 1, op: '+', txt: function (a, b) { return 'Un dragon vole ' + a + ' kilomètres le matin et ' + b + ' kilomètres le soir. Combien de kilomètres en tout ?'; }, dit: 'On met le matin et le soir ensemble : on ajoute.' },
    { id: 'eclot', niv: 1, op: '-', txt: function (a, b) { return 'Il y a ' + a + ' œufs dans le nid. ' + b + ' œufs éclosent. Combien d’œufs ne sont pas encore éclos ?'; }, dit: 'On enlève les œufs éclos.' },
    { id: 'donne', niv: 1, op: '-', txt: function (a, b) { return 'Un dragon a ' + a + ' perles. Il en donne ' + b + ' à son ami. Combien de perles lui reste-t-il ?'; }, dit: 'Il donne des perles : on enlève.' },
    { id: 'ecart', niv: 2, op: '-', txt: function (a, b) { return 'Le dragon rouge a ' + a + ' perles. Le dragon vert en a ' + b + '. Combien de perles le dragon rouge a-t-il de plus ?'; }, dit: 'On cherche l’écart entre les deux : on soustrait.' },
    { id: 'manque', niv: 2, op: '-', txt: function (a, b) { return 'Il faut ' + a + ' perles pour finir le collier. Le dragon en a déjà ' + b + '. Combien de perles manque-t-il ?'; }, dit: 'On cherche ce qui manque pour aller de l’un à l’autre : on soustrait.' },
    { id: 'avant', niv: 3, op: '+', txt: function (a, b) { return a + ' œufs du nid ont éclos. Il reste ' + b + ' œufs. Combien d’œufs y avait-il au début ?'; }, dit: 'Au début, il y avait les œufs éclos et ceux qui restent : on ajoute.' },
    { id: 'deplus', niv: 3, op: '+', txt: function (a, b) { return 'Le dragon bleu a ' + a + ' perles. Le dragon violet en a ' + b + ' de plus que lui. Combien de perles a le dragon violet ?'; }, dit: 'Le dragon violet en a plus que le bleu : on ajoute.' }
  ];
  M7.push({
    id: 'probleme', titre: 'Les petits problèmes', icone: 'probleme', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Avant de calculer, je me demande : est-ce qu’on ajoute, ou est-ce qu’on enlève, ou est-ce qu’on cherche un écart ?',
    reserve: function () {
      var l = [];
      HISTOIRES.forEach(function (hi) {
        serie(6, 14).forEach(function (a) {
          serie(2, 9).forEach(function (b) {
            if (b >= a - 1 || a + b > 20 || (hi.niv > 1 && a < 9)) return;
            var plus = hi.op === '+', t = plus ? a + b : a - b, bon = a + (plus ? ' + ' : ' − ') + b;
            var q = { niv: hi.niv, cle: hi.id + a + '-' + b, histoire: hi.id, a: a, b: b, op: hi.op, texte: hi.txt(a, b), calc: bon + ' = ?', bon: t, aide: function (r) { return r === (plus ? a - b : a + b) ? (plus ? 'Tu as enlevé. Ici, on ajoute.' : 'Tu as ajouté. Ici, on enlève.') : 'Le calcul est le bon. Refais-le avec les ' + (/donne|ecart|manque|deplus/.test(hi.id) ? 'perles.' : 'œufs.'); },
              secours: plus ? reunirPb(a, b) : enleverPb(a, b), fait: hi.dit + ' ' + bon + ' = ' + t + '.' };
            if (/donne|ecart|manque|deplus/.test(hi.id)) q.perles = 1;
            if (hi.id === 'vole') q.secours.pas[0].dire = 'Chaque œuf compte pour 1 kilomètre. Mets tout ensemble.';
            deTete(q); q.pas[0].dire = 'Oui ! Maintenant, calcule.';
            q.pas.unshift({ t: 'choix', forme: 'calcul', dire: q.texte, o: [a + ' + ' + b, a + ' − ' + b, a + ' + ' + a], bon: bon, aide: function (r) { return r === a + ' + ' + a ? 'Ce calcul oublie le nombre ' + b + '.' : hi.dit; } });
            l.push(q);
          });
        });
      });
      return l;
    }
  });
  M7.push({ id: 'vol', titre: 'Le grand vol', icone: 'vol', melange: ['dix', 'double', 'presque', 'passer', 'trois', 'reculer', 'dizaines', 'avancer', 'neuf', 'probleme'], plan: [2, 2, 3, 3, 3, 3, 3], savoir: 'Devant un calcul, je cherche d’abord la ruse : un ami de 10, un double, une dizaine toute proche.' });

  /* ───────────── tirages ───────────── */
  var LISTE = { 4: M4, 7: M7 };
  function trouver(age, id) { return LISTE[age].filter(function (m) { return m.id === id; })[0]; }
  function auHasard(l, h) { return l[Math.floor(h() * l.length)]; }
  function melanger(l, h) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  // un défi de ce niveau, jamais déjà vu dans la partie (vus : clé → 1)
  function piocher(age, id, niv, vus, h) {
    h = h || Math.random; vus = vus || {};
    var tous = trouver(age, id).reserve(h), l = [], n;
    for (n = niv; n >= 1 && !l.length; n--) l = tous.filter(function (q) { return q.niv === n && !vus[q.cle]; });
    if (!l.length) l = tous.filter(function (q) { return !vus[q.cle]; });
    if (!l.length) l = tous;
    var q = auHasard(l, h); vus[q.cle] = 1; q.mission = id; return q;
  }
  function partie(age, id, vus, h) {
    h = h || Math.random; vus = vus || {};
    var m = trouver(age, id), src = m.melange ? melanger(m.melange, h) : null;
    // les deux premiers défis d'une ruse se font avec les œufs ; un problème commence toujours par son énoncé
    return m.plan.map(function (niv, i) { var q = piocher(age, src ? src[i % src.length] : id, niv, vus, h); q.guide = age === 7 && !src && id !== 'probleme' && i < 2; return q; });
  }
  // la course : des défis pris dans les missions déjà réussies
  function course(age, faites, nb, h) {
    h = h || Math.random;
    var ids = LISTE[age].filter(function (m) { return !m.melange && faites.indexOf(m.id) >= 0; }).map(function (m) { return m.id; }), src = [], vus = {}, l = [];
    if (!ids.length) ids = [LISTE[age][0].id];
    while (src.length < nb) src = src.concat(melanger(ids, h));
    for (var i = 0; i < nb; i++) l.push(piocher(age, src[i], i < 3 ? 1 : i < 7 ? 2 : 3, vus, h));
    return l;
  }
  var api = { 4: M4, 7: M7, trouver: trouver, piocher: piocher, partie: partie, course: course };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.Defis = api;
})();
