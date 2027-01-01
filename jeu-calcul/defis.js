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
    { id: 'pond', vu: ['dans le nid', 'pondus ensuite', 'maintenant'], niv: 1, op: '+', txt: function (a, b) { return 'Il y a ' + a + ' œufs dans le nid. La maman dragon en pond encore ' + b + '. Combien d’œufs y a-t-il maintenant ?'; }, dit: 'De nouveaux œufs arrivent : on ajoute.' },
    { id: 'vole', vu: ['le matin', 'le soir', 'en tout'], niv: 1, op: '+', txt: function (a, b) { return 'Un dragon vole ' + a + ' kilomètres le matin et ' + b + ' kilomètres le soir. Combien de kilomètres en tout ?'; }, dit: 'On met le matin et le soir ensemble : on ajoute.' },
    { id: 'eclot', vu: ['dans le nid', 'éclosent', 'pas encore éclos'], niv: 1, op: '-', txt: function (a, b) { return 'Il y a ' + a + ' œufs dans le nid. ' + b + ' œufs éclosent. Combien d’œufs ne sont pas encore éclos ?'; }, dit: 'On enlève les œufs éclos.' },
    { id: 'donne', vu: ['au début', 'données à son ami', 'qui lui restent'], niv: 1, op: '-', txt: function (a, b) { return 'Un dragon a ' + a + ' perles. Il en donne ' + b + ' à son ami. Combien de perles lui reste-t-il ?'; }, dit: 'Il donne des perles : on enlève.' },
    { id: 'ecart', vu: ['le dragon rouge', 'le dragon vert', 'de plus'], niv: 2, op: '-', txt: function (a, b) { return 'Le dragon rouge a ' + a + ' perles. Le dragon vert en a ' + b + '. Combien de perles le dragon rouge a-t-il de plus ?'; }, dit: 'On cherche l’écart entre les deux : on soustrait.' },
    { id: 'manque', vu: ['pour finir le collier', 'déjà là', 'qui manquent'], niv: 2, op: '-', txt: function (a, b) { return 'Il faut ' + a + ' perles pour finir le collier. Le dragon en a déjà ' + b + '. Combien de perles manque-t-il ?'; }, dit: 'On cherche ce qui manque pour aller de l’un à l’autre : on soustrait.' },
    { id: 'avant', vu: ['ont éclos', 'restent', 'au début'], niv: 3, op: '+', txt: function (a, b) { return a + ' œufs du nid ont éclos. Il reste ' + b + ' œufs. Combien d’œufs y avait-il au début ?'; }, dit: 'Au début, il y avait les œufs éclos et ceux qui restent : on ajoute.' },
    { id: 'deplus', vu: ['le dragon bleu', 'de plus pour le violet', 'le dragon violet'], niv: 3, op: '+', txt: function (a, b) { return 'Le dragon bleu a ' + a + ' perles. Le dragon violet en a ' + b + ' de plus que lui. Combien de perles a le dragon violet ?'; }, dit: 'Le dragon violet en a plus que le bleu : on ajoute.' }
  ];
  // facile : les histoires des premières îles, et leur niveau ; sinon toutes, avec des nombres jusqu'à 20
  function problemes(facile) {
    var l = [];
    HISTOIRES.forEach(function (hi) {
      if (facile && !facile[hi.id]) return;
      serie(facile ? 4 : 6, facile ? 10 : 14).forEach(function (a) {
        serie(2, 9).forEach(function (b) {
          if (b >= a - 1 || a + b > 20 || (hi.niv > 1 && a < 9 && !facile) || facile && b > 6) return;
          var plus = hi.op === '+', t = plus ? a + b : a - b, bon = a + (plus ? ' + ' : ' − ') + b;
          var q = { niv: facile ? facile[hi.id] === 1 && plus && a + b > 10 ? 2 : facile[hi.id] : hi.niv, cle: hi.id + a + '-' + b, histoire: hi.id, vu: hi.vu, a: a, b: b, op: hi.op, texte: hi.txt(a, b), calc: bon + ' = ?', bon: t, aide: function (r) { return r === (plus ? a - b : a + b) ? (plus ? 'Tu as enlevé. Ici, on ajoute.' : 'Tu as ajouté. Ici, on enlève.') : 'Le calcul est le bon. Refais-le avec les ' + (/donne|ecart|manque|deplus/.test(hi.id) ? 'perles.' : 'œufs.'); },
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
  M7.push({
    id: 'probleme', titre: 'Les petits problèmes', icone: 'probleme', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Avant de calculer, je me demande : est-ce qu’on ajoute, ou est-ce qu’on enlève, ou est-ce qu’on cherche un écart ?',
    reserve: function () { return problemes(null); }
  });
  M7.push({ id: 'vol', titre: 'Le grand vol', icone: 'vol', melange: ['dix', 'double', 'presque', 'passer', 'trois', 'reculer', 'dizaines', 'avancer', 'neuf', 'probleme'], plan: [2, 2, 3, 3, 3, 3, 3], savoir: 'Devant un calcul, je cherche d’abord la ruse : un ami de 10, un double, une dizaine toute proche.' });

  /* ═════════════ LES GRANDES ÎLES (9 ans et plus, ou une fois les autres réussies) ═════════════
     Pas d'œufs ici : les nombres sont trop grands. Le secours découpe le calcul en petites étapes, et chaque étape faite reste écrite. */
  function marche(calc, bon, dire, aide) { return { t: 'clavier', calc: calc, bon: bon, dire: dire, aide: function () { return aide; } }; }
  function grand(q, marches) { q.secours = { etapes: 1, zones: [], pas: marches }; return deTete(q); }
  M7.push({
    id: 'cent', titre: 'Les amis de 100', icone: 'dix', grand: 1, connu: 'ami100', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'De 37 à 100 : 3 pour aller à 40, puis 60. En tout, 63.',
    reserve: function () {
      var l = [];
      serie(11, 89).forEach(function (a) {
        if (a % 10 === 0) return;
        var d = Math.ceil(a / 10) * 10, m = d - a, r = 100 - d, b = 100 - a, niv = a % 10 === 5 ? 1 : a > 50 ? 2 : 3;
        [a + ' + ? = 100', '100 − ' + a + ' = ?'].forEach(function (calc, i) {
          if (i !== a % 2) return;
          l.push(grand({ niv: niv, cle: 'cent' + a, a: a, calc: calc, bon: b, dire: 'Va d’abord à la dizaine suivante, puis à 100.', fin: 'Ajoute ' + m + ' et ' + r + '.',
            aide: function (x) { return x === b + 10 ? 'C’est 10 de trop : les unités font déjà une dizaine.' : 'De ' + a + ' à ' + d + ', puis de ' + d + ' à 100.'; }, fait: a + ' + ' + m + ' + ' + r + ' = 100, donc 100 − ' + a + ' = ' + b + '.' },
          [marche(a + ' + ? = ' + d, m, 'Combien de ' + a + ' à ' + d + ' ?', 'Compte de ' + a + ' à ' + d + '.'), marche(d + ' + ? = 100', r, 'Et de ' + d + ' à 100 ?', 'Compte les dizaines de ' + d + ' à 100.')]));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'proche', titre: 'Ajouter 19, 29, 99', icone: 'neuf', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '47 + 29, c’est 47 + 30, puis on enlève 1 : 77 − 1 = 76.',
    reserve: function () {
      var l = [];
      function ajoute(a, b, niv) {
        var c = b + 1, t = a + b;
        l.push(grand({ niv: niv, cle: 'proche' + a + '-' + b, a: a, b: b, calc: a + ' + ' + b + ' = ?', bon: t, dire: b + ', c’est presque ' + c + '.', fin: 'Enlève le 1 de trop.',
          aide: function (x) { return x === t + 1 ? 'Ça, c’est ' + a + ' + ' + c + '. Enlève 1.' : x === t + 2 ? 'Après avoir ajouté ' + c + ', il faut enlever 1, pas l’ajouter.' : 'Ajoute d’abord ' + c + ', puis enlève 1.'; }, fait: a + ' + ' + b + ' = ' + a + ' + ' + c + ' − 1 = ' + t + '.' },
        [marche(a + ' + ' + c + ' = ?', a + c, 'Ajoute ' + c + ' : c’est 1 de trop, on l’enlèvera après.', c === 100 || c === 200 || c === 300 ? 'Seules les centaines changent.' : 'Seules les dizaines changent.')]));
      }
      serie(1, 7).forEach(function (d) { [3, 6, 8].forEach(function (u) { var a = 10 * d + u; ajoute(a, 19, 1); if (d > 1) { ajoute(a, 29, 2); ajoute(a, 39, 2); } ajoute(100 * d + 40 + u - d, 99, 3); if (d < 7) ajoute(100 * d + 20 + u + d, d % 2 ? 199 : 299, 3); }); });
      return l;
    }
  });
  M7.push({
    id: 'colonne', titre: 'Morceau par morceau', icone: 'dizaines', grand: 1, connu: 'plus3', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Pour 345 + 278, j’ajoute les centaines, puis les dizaines, puis les unités : 545, 615, 623.',
    reserve: function () {
      var l = [];
      serie(0, 11).forEach(function (i) { serie(0, 11).forEach(function (j) {
        var a = 123 + 47 * i, b = j < 4 ? 34 + 18 * j : 126 + 58 * (j - 4), t = a + b, c = Math.floor(b / 100) * 100, d = Math.floor(b / 10) % 10 * 10, u = b % 10, x = a, pas = [];
        if (t > 999 || !d || !u) return;
        [[c, 'centaines'], [d, 'dizaines'], [u, 'unités']].forEach(function (m, k) { if (!m[0] || k === 2) return; pas.push(marche(x + ' + ' + m[0] + ' = ?', x + m[0], 'D’abord les ' + m[1] + '.', 'Ajoute seulement ' + m[0] + ' à ' + x + '.')); x += m[0]; });
        pas.forEach(function (p, k) { if (k) p.dire = 'Maintenant, les dizaines.'; });
        l.push(grand({ niv: b < 100 ? 1 : b < 300 ? 2 : 3, cle: 'colonne' + a + '-' + b, a: a, b: b, calc: a + ' + ' + b + ' = ?', bon: t, dire: 'Coupe ' + b + ' en morceaux et ajoute-les un par un.', fin: 'Et ' + (u > 1 ? 'les ' + u + ' unités' : 'la dernière unité') + ' : ' + x + ' + ' + u + '.',
          aide: function (r) { return Math.abs(r - t) === 10 || Math.abs(r - t) === 100 ? 'Tout près ! Vérifie la retenue.' : 'Ajoute ' + (c ? c + ', puis ' : '') + d + ', puis ' + u + '.'; }, fait: a + ' + ' + b + ' = ' + a + (c ? ' + ' + c : '') + ' + ' + d + ' + ' + u + ' = ' + t + '.' }, pas));
      }); });
      return l;
    }
  });
  M7.push({
    id: 'ecart', titre: 'Le grand écart', icone: 'avancer', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '503 − 298 : de 298 à 300, il y a 2 ; de 300 à 503, il y a 203. En tout, 205.',
    reserve: function () {
      var l = [];
      serie(1, 8).forEach(function (k) { [2, 3, 5, 8].forEach(function (e) { [4, 15, 26, 107].forEach(function (r) {
        var c = 100 * k, b = c - e, a = c + r, t = e + r; if (a > 999 || (k === 1 && r > 100)) return;
        l.push(grand({ niv: k === 1 || r === 4 ? 1 : r < 100 ? 2 : 3, cle: 'ecart' + a + '-' + b, a: a, b: b, calc: a + ' − ' + b + ' = ?', bon: t, dire: 'Avance de ' + b + ' à ' + a + ', en t’arrêtant à ' + c + '.', fin: 'Ajoute les deux morceaux : ' + e + ' et ' + r + '.',
          aide: function (x) { return x === a + b ? 'Tu as ajouté. Ici, on cherche l’écart.' : 'De ' + b + ' à ' + c + ', puis de ' + c + ' à ' + a + '.'; }, fait: e + ' + ' + r + ' = ' + t + ', donc ' + a + ' − ' + b + ' = ' + t + '.' },
        [marche(b + ' + ? = ' + c, e, 'De ' + b + ' à ' + c + ', combien ?', 'Compte les derniers nombres avant ' + c + '.'), marche(c + ' + ? = ' + a, r, 'De ' + c + ' à ' + a + ', combien ?', 'Regarde ce qui dépasse de ' + c + '.')]));
      }); }); });
      return l;
    }
  });
  M7.push({
    id: 'multi', titre: 'Couper pour multiplier', icone: 'trois', grand: 1, connu: 'fois21', plan: [1, 1, 2, 2, 3, 3],
    savoir: '23 × 7, c’est 20 × 7 et encore 3 × 7 : 140 + 21 = 161.',
    reserve: function () {
      var l = [];
      serie(12, 89).forEach(function (a) { serie(3, 9).forEach(function (b) {
        var d = Math.floor(a / 10) * 10, u = a % 10, t = a * b, niv = a < 20 && b < 7 ? 1 : a < 50 && a > 20 && b < 7 ? 2 : a > 50 && b > 5 ? 3 : 0;
        if (!niv || !u || (a + b) % 3 === 0) return;
        l.push(grand({ niv: niv, cle: 'multi' + a + '-' + b, a: a, b: b, calc: a + ' × ' + b + ' = ?', bon: t, dire: 'Coupe ' + a + ' en ' + d + ' et ' + u + '.', fin: 'Ajoute les deux morceaux : ' + d * b + ' et ' + u * b + '.',
          aide: function (x) { return x === d * b ? 'Ça, c’est ' + d + ' × ' + b + '. Il reste ' + u + ' × ' + b + '.' : x === d * b + u ? 'Le ' + u + ' aussi se multiplie par ' + b + '.' : 'Calcule ' + d + ' × ' + b + ', puis ' + u + ' × ' + b + '.'; }, fait: a + ' × ' + b + ' = ' + d * b + ' + ' + u * b + ' = ' + t + '.' },
        [marche(d + ' × ' + b + ' = ?', d * b, 'D’abord ' + d + ' × ' + b + '.', 'Pense à ' + d / 10 + ' × ' + b + ', puis écris un zéro à droite.'), marche(u + ' × ' + b + ' = ?', u * b, 'Ensuite ' + u + ' × ' + b + '.', 'C’est dans la table de ' + b + '.')]));
      }); });
      return l;
    }
  });
  M7.push({
    id: 'cinq', titre: 'Fois 5, la moitié de fois 10', icone: 'mains', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '48 × 5, c’est la moitié de 48 × 10 : la moitié de 480, donc 240.',
    reserve: function () {
      return serie(6, 48).map(function (k) {
        var a = 2 * k, t = a * 5;
        return grand({ niv: a % 20 === 0 || a < 30 ? 1 : a < 60 ? 2 : 3, cle: 'cinq' + a, a: a, calc: a + ' × 5 = ?', bon: t, dire: '5, c’est la moitié de 10.', fin: 'Prends la moitié de ' + a * 10 + '.',
          aide: function (x) { return x === a * 10 ? 'Ça, c’est ' + a + ' × 10. Prends la moitié.' : 'Calcule ' + a + ' × 10, puis prends la moitié.'; }, fait: a + ' × 10 = ' + a * 10 + ', et la moitié, c’est ' + t + '.' },
        [marche(a + ' × 10 = ?', a * 10, 'D’abord ' + a + ' × 10.', 'Multiplier par 10, c’est changer les unités en dizaines.')]);
      });
    }
  });
  M7.push({
    id: 'divise', titre: 'Couper pour diviser', icone: 'partager', grand: 1, connu: 'divise2', plan: [1, 1, 2, 2, 3, 3],
    savoir: '96 ÷ 4 : je coupe 96 en 80 et 16. 20 et 4, donc 24.',
    reserve: function () {
      var l = [];
      serie(3, 9).forEach(function (b) { serie(12, 39).forEach(function (q) {
        var d = Math.floor(q / 10) * 10, u = q % 10, a = b * q; if (!u || u === 1) return;
        l.push(grand({ niv: a < 80 ? 1 : a < 150 ? 2 : 3, cle: 'divise' + a + '-' + b, a: a, b: b, calc: a + ' ÷ ' + b + ' = ?', bon: q, dire: 'Coupe ' + a + ' en ' + d * b + ' et ' + u * b + '.', fin: 'Ajoute les deux parts : ' + d + ' et ' + u + '.',
          aide: function (x) { return x === d ? 'Ça, c’est la part de ' + d * b + '. Il reste ' + u * b + ' à partager.' : 'Partage ' + d * b + ', puis ' + u * b + '.'; }, fait: a + ' ÷ ' + b + ' = ' + d + ' + ' + u + ' = ' + q + '.' },
        [marche(d * b + ' ÷ ' + b + ' = ?', d, 'Partage d’abord ' + d * b + ' en ' + b + '.', 'Cherche combien de fois ' + b + ' il y a dans ' + d * b + '.'), marche(u * b + ' ÷ ' + b + ' = ?', u, 'Puis partage ' + u * b + ' en ' + b + '.', 'C’est dans la table de ' + b + '.')]));
      }); });
      return l;
    }
  });
  M7.push({
    id: 'presque10', titre: 'Fois 19, 29, 99', icone: 'presque', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '19 × 6, c’est 20 × 6, moins un 6 : 120 − 6 = 114.',
    reserve: function () {
      var l = [];
      [19, 29, 39, 49, 59, 99].forEach(function (a) { serie(3, 9).forEach(function (b) {
        var c = a + 1, t = a * b;
        l.push(grand({ niv: a === 19 || a === 99 && b < 6 ? 1 : a < 49 ? 2 : 3, cle: 'presque10' + a + '-' + b, a: a, b: b, calc: a + ' × ' + b + ' = ?', bon: t, dire: a + ', c’est presque ' + c + '.', fin: 'On a compté un ' + b + ' de trop : enlève-le.',
          aide: function (x) { return x === c * b ? 'Ça, c’est ' + c + ' × ' + b + '. Enlève un ' + b + '.' : x === c * b - 1 ? 'Ce n’est pas 1 de trop, c’est un ' + b + ' de trop.' : 'Calcule ' + c + ' × ' + b + ', puis enlève un ' + b + '.'; }, fait: a + ' × ' + b + ' = ' + c * b + ' − ' + b + ' = ' + t + '.' },
        [marche(c + ' × ' + b + ' = ?', c * b, 'D’abord ' + c + ' × ' + b + '.', c === 100 ? 'Cent, ' + b + ' fois.' : 'Pense à ' + c / 10 + ' × ' + b + ', puis écris un zéro à droite.')]));
      }); });
      return l;
    }
  });
  M7.push({
    id: 'pourcent', titre: 'Les pour cent', icone: 'double', grand: 1, connu: 'pourcent', plan: [1, 1, 2, 2, 3, 3],
    savoir: '50 %, c’est la moitié ; 25 %, la moitié de la moitié ; 10 %, on divise par 10.',
    reserve: function () {
      var l = [];
      function pc(p, n, niv, dire, fin, marches) { l.push(grand({ niv: niv, cle: 'pc' + p + '-' + n, p: p, n: n, calc: p + ' % de ' + n + ' = ?', bon: p * n / 100, dire: dire, fin: fin, aide: function () { return dire; }, fait: dire.replace(/\.$/, '') + ' : ' + p + ' % de ' + n + ', c’est ' + p * n / 100 + '.' }, marches)); }
      function dixieme(n) { return marche(n + ' ÷ 10 = ?', n / 10, 'D’abord 10 % : divise par 10.', 'Diviser par 10, c’est changer les dizaines en unités.'); }
      function moitie(n, dire) { return marche('moitié de ' + n + ' = ?', n / 2, dire, 'Coupe ' + n + ' en deux parts égales.'); }
      serie(2, 24).forEach(function (k) {
        var n = 20 * k; pc(50, n, 1, '50 %, c’est la moitié.', 'Alors, combien font 50 % ?', [moitie(n, 'Quelle est la moitié de ' + n + ' ?')]);
        pc(10, n, 1, '10 %, c’est un dixième.', 'Alors, combien font 10 % ?', [dixieme(n)]);
        pc(25, n, 2, '25 %, c’est la moitié de la moitié.', 'Prends encore la moitié, celle de ' + n / 2 + '.', [moitie(n, 'Commence par la moitié de ' + n + '.')]);
        pc(20, n, 2, '20 %, c’est deux fois 10 %.', 'Et 20 %, c’est le double.', [dixieme(n)]);
        pc(30, n, 3, '30 %, c’est trois fois 10 %.', 'Et 30 %, c’est trois fois plus.', [dixieme(n)]);
        pc(75, n, 3, '75 %, c’est la moitié et encore la moitié de la moitié.', 'Ajoute ' + n / 2 + ' et ' + n / 4 + '.', [moitie(n, 'Commence par la moitié de ' + n + '.'), moitie(n / 2, 'Puis la moitié de ' + n / 2 + '.')]);
      });
      return l;
    }
  });
  M7.push({ id: 'maitre', titre: 'Le vol des maîtres', icone: 'vol', grand: 1, melange: ['cent', 'proche', 'colonne', 'ecart', 'quatre', 'multi', 'cinq', 'quart', 'divise', 'presque10', 'mille', 'virgule', 'demi', 'pourcent'], plan: [2, 2, 2, 3, 3, 3, 3, 3], savoir: 'Avant un grand calcul, je cherche un nombre rond tout proche, ou une façon de couper.' });


  /* ═════════════ CE QUI MANQUAIT POUR SUIVRE L'ÉCOLE ANNÉE PAR ANNÉE (ticket K52) ═════════════ */
  M7.push({
    id: 'pas2', titre: 'Un ou deux pas', icone: 'piste', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Ajouter 1 ou 2, c’est avancer d’un ou deux pas. Enlever 1 ou 2, c’est reculer.',
    reserve: function () {
      var l = [];
      serie(3, 49).forEach(function (a) {
        var u = a % 10; if (a > 20 && u > 2 && u < 8) return;
        [1, 2, -1, -2].forEach(function (n) {
          var t = a + n, k = Math.abs(n), plus = n > 0;
          l.push(deTete({ niv: a < 10 && plus ? 1 : a < 20 ? 2 : 3, cle: 'pas2' + a + (plus ? '+' : '-') + k, a: a, n: n, calc: a + (plus ? ' + ' : ' − ') + k + ' = ?', bon: t, dire: plus ? 'Avance sur la file des nombres.' : 'Recule sur la file des nombres.',
            secours: { piste: { min: Math.min(a, t) - 2, max: Math.max(a, t) + 2, de: a }, zones: [],
              pas: [{ t: 'saut', dire: (plus ? 'Le dragon est sur ' + a + '. Avance de ' : 'Le dragon est sur ' + a + '. Recule de ') + k + '.', de: a, vers: t, aide: function (x) { return x === a ? 'Il est encore sur ' + a + '. Fais-le bouger.' : (plus ? x < a : x > a) ? 'C’est l’autre côté.' : (k === 1 ? 'Il doit faire 1 saut, en partant de ' : 'Il doit faire 2 sauts, en partant de ') + a + '.'; } }] },
            fin: 'Où es-tu arrivé ?',
            aide: function (x) { return x === a - n ? (plus ? 'Tu as enlevé. Ici, on ajoute.' : 'Tu as ajouté. Ici, on enlève.') : x === a ? 'Ça, c’est le nombre de départ.' : 'Pars de ' + a + (k === 1 ? ' et fais 1 saut.' : ' et fais 2 sauts.'); },
            fait: a + (plus ? ' + ' : ' − ') + k + ' = ' + t + '.' }));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'jusque', titre: 'Jusqu’à la dizaine', icone: 'mains', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'De 34 à 40, c’est comme de 4 à 10 : il manque 6.',
    reserve: function () {
      var l = [];
      serie(11, 79).forEach(function (a) {
        var d = Math.floor(a / 10), u = a % 10, t = 10 * d + 10, b = t - a; if (!u) return;
        l.push(deTete({ niv: a < 30 && u > 4 ? 1 : a < 50 ? 2 : 3, cle: 'jusque' + a, a: a, calc: a + ' + ? = ' + t, bon: b, dire: 'Combien manque-t-il pour arriver à ' + t + ' ?',
          secours: { zones: [{ id: 'nid', forme: 'nid', d: d, u: 0, capd: d, cap: 0, c: 'a' }, { id: 'boite', forme: 'boite10', u: u, cap: 10, c: 'a' }, { id: 'pre', forme: 'pre', u: 9, cap: 9, c: 'b' }],
            pas: [{ t: 'mets', dire: 'Il y a ' + a + ' œufs rouges. Remplis la dernière boîte de 10.', de: ['pre'], vers: ['boite'], quoi: 'u', but: { boite: 10 }, compte: 2 }] },
          fin: 'Combien d’œufs bleus as-tu ajoutés ?',
          aide: function (r) { return r > 9 ? 'C’est trop grand : il manque moins de 10.' : 'Regarde les unités : ' + u + ' et combien font 10 ?'; },
          fait: a + ' + ' + b + ' = ' + t + ', comme ' + u + ' + ' + b + ' = 10.' }));
      });
      return l;
    }
  });
  M7.push({
    id: 'histoires', titre: 'Ajouter ou enlever ?', icone: 'probleme', plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Je me raconte l’histoire : s’il y en a plus à la fin, on ajoute ; s’il en reste moins, on enlève.',
    reserve: function () { return problemes({ pond: 1, vole: 1, eclot: 1, donne: 2, avant: 3 }); }
  });
  M7.push({
    id: 'quatre', titre: 'Fois 4 et fois 8', icone: 'double', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Fois 4, c’est le double du double. Fois 8, on double encore une fois.',
    reserve: function () {
      var l = [];
      serie(11, 60).forEach(function (a) {
        if (a % 10 === 0) return;
        [4, 8].forEach(function (b) {
          var t = a * b, der = t / 2, pas = [marche('double de ' + a + ' = ?', 2 * a, 'Commence par le double de ' + a + '.', 'Ajoute ' + a + ' et ' + a + '.')]; if (b === 8 && a > 35) return;
          if (b === 8) pas.push(marche('double de ' + 2 * a + ' = ?', 4 * a, 'Double encore : c’est fois 4.', 'Ajoute ' + 2 * a + ' et ' + 2 * a + '.'));
          l.push(grand({ niv: b === 8 ? 3 : a < 26 ? 1 : 2, cle: 'quatre' + a + '-' + b, a: a, b: b, calc: a + ' × ' + b + ' = ?', bon: t, dire: b === 4 ? 'Fois 4, c’est doubler deux fois.' : 'Fois 8, c’est doubler trois fois.', fin: 'Double une dernière fois : ' + der + ' et ' + der + '.',
            aide: function (x) { return x === der ? 'Il faut doubler encore une fois.' : 'Double ' + a + ', et continue à doubler.'; }, fait: (b === 8 ? a + ' × 4 = ' + der : a + ' × 2 = ' + der) + ', et le double, c’est ' + t + '.' }, pas));
        });
      });
      return l;
    }
  });
  M7.push({
    id: 'quart', titre: 'Le quart et les trois quarts', icone: 'partager', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Le quart, c’est la moitié de la moitié : 60, 30, 15. Trois quarts de 60, c’est 45.',
    reserve: function () {
      var l = [];
      serie(3, 30).concat([40, 50, 60, 75, 100, 125]).forEach(function (q) {
        var n = 4 * q, m = 2 * q, demi = marche('moitié de ' + n + ' = ?', m, 'Commence par la moitié de ' + n + '.', 'Coupe ' + n + ' en deux parts égales.');
        l.push(grand({ niv: q < 11 || n === 60 || n === 100 ? 1 : 2, cle: 'quart1-' + n, n: n, k: 1, calc: 'quart de ' + n + ' = ?', bon: q, dire: 'Le quart, c’est la moitié de la moitié.', fin: 'Prends encore la moitié, celle de ' + m + '.',
          aide: function (x) { return x === m ? 'Ça, c’est la moitié. Il faut couper encore en deux.' : 'Coupe ' + n + ' en deux, puis encore en deux.'; }, fait: 'La moitié de ' + n + ', c’est ' + m + ', et la moitié de ' + m + ', c’est ' + q + '.' }, [demi]));
        if (q % 5 === 0 || q < 10) l.push(grand({ niv: 3, cle: 'quart3-' + n, n: n, k: 3, calc: 'trois quarts de ' + n + ' = ?', bon: 3 * q, dire: 'Trois quarts, c’est la moitié et encore un quart.', fin: 'Ajoute ' + m + ' et ' + q + '.',
          aide: function (x) { return x === q ? 'Ça, c’est un seul quart.' : 'Ajoute la moitié et le quart de ' + n + '.'; }, fait: m + ' + ' + q + ' = ' + 3 * q + ' : ce sont les trois quarts de ' + n + '.' }, [demi, marche('moitié de ' + m + ' = ?', q, 'Le quart, c’est la moitié de ' + m + '.', 'Coupe ' + m + ' en deux parts égales.')]));
      });
      return l;
    }
  });
  M7.push({
    id: 'arrondi', titre: 'À peu près combien ?', icone: 'coup', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '398 + 203, c’est à peu près 400 + 200. Je sais d’avance que le résultat est proche de 600.',
    reserve: function () {
      var l = [], E = [-2, 3, -11, 14, 28, -33];
      serie(1, 6).forEach(function (i) { serie(1, 5).forEach(function (j) { E.forEach(function (e, k) {
        var f = E[(k + i + j) % 6], a = 100 * i + e, b = 100 * j + f, plus = (i + j + k) % 3 > 0 || i < j + 1, A = 100 * i, B = 100 * j, t = plus ? A + B : A - B, pres = Math.max(Math.abs(e), Math.abs(f)) < 15; if (t > 900) return;
        function cent(x, X) { return marche(x + ' ≈ ?', X, 'Quelle centaine est la plus proche de ' + x + ' ?', 'Regarde entre quelles centaines il se trouve, et laquelle est tout près.'); }
        l.push(grand({ niv: !plus ? 3 : pres ? 1 : 2, cle: 'arrondi' + a + (plus ? '+' : '-') + b, a: a, b: b, op: plus ? '+' : '-', calc: a + (plus ? ' + ' : ' − ') + b + ' ≈ ?', bon: t, dire: 'Ne calcule pas tout : remplace chaque nombre par la centaine la plus proche.', fin: 'Calcule avec ' + A + ' et ' + B + '.',
          aide: function (x) { return x === (plus ? a + b : a - b) ? 'Ça, c’est le résultat exact. Ici, on cherche un nombre rond tout proche.' : 'Remplace ' + a + ' et ' + b + ' par les centaines les plus proches.'; },
          fait: 'À peu près ' + A + (plus ? ' + ' : ' − ') + B + ' = ' + t + '. Le résultat exact est ' + (plus ? a + b : a - b) + '.' }, [cent(a, A), cent(b, B)]));
      }); }); });
      return l;
    }
  });
  function virg(n, d) { var t = String(n); while (t.length <= d) t = '0' + t; return t.slice(0, -d) + ',' + t.slice(-d); }      // 345, 2 → « 3,45 »
  // dixièmes, centièmes, millièmes : des phrases entières, pour que la traduction les retrouve
  var RANGS = {
    1: { f: '10', fin: 'Chaque dixième devient une unité. Alors ?', calc: function (x) { return x + ' = ? dixièmes'; }, dire: function (x) { return 'Combien de dixièmes dans ' + x + ' ?'; }, compte: function (x) { return 'Compte d’abord combien il y a de dixièmes dans ' + x + '.'; },
      somme: function (x, n) { return x + ' + ? dixièmes = ' + n; }, entier: 'Un entier, c’est 10 dixièmes.', reste: function (x, n) { return 'De ' + x + ' à ' + n + ', c’est pareil. Combien de dixièmes ?'; }, pas: function (n) { return 'Compte en dixièmes : de ' + n + ' à 10, combien ?'; },
      deja: function (x, n) { return 'Dans ' + x + (n === 1 ? ', il y a déjà 1 dixième après la virgule.' : ', il y a déjà ' + n + ' dixièmes après la virgule.') + ' Va jusqu’à 10.'; }, fait: function (x, n, b) { return 'De ' + x + ' à ' + n + (b === 1 ? ', il y a 1 dixième.' : ', il y a ' + b + ' dixièmes.'); } },
    2: { f: '100', fin: 'Chaque centième devient une unité. Alors ?', calc: function (x) { return x + ' = ? centièmes'; }, dire: function (x) { return 'Combien de centièmes dans ' + x + ' ?'; }, compte: function (x) { return 'Compte d’abord combien il y a de centièmes dans ' + x + '.'; },
      somme: function (x, n) { return x + ' + ? centièmes = ' + n; }, entier: 'Un entier, c’est 100 centièmes.', reste: function (x, n) { return 'De ' + x + ' à ' + n + ', c’est pareil. Combien de centièmes ?'; }, pas: function (n) { return 'Compte en centièmes : de ' + n + ' à 100, combien ?'; },
      deja: function (x, n) { return 'Dans ' + x + (n === 1 ? ', il y a déjà 1 centième après la virgule.' : ', il y a déjà ' + n + ' centièmes après la virgule.') + ' Va jusqu’à 100.'; }, fait: function (x, n, b) { return 'De ' + x + ' à ' + n + (b === 1 ? ', il y a 1 centième.' : ', il y a ' + b + ' centièmes.'); } },
    3: { f: '1 000', fin: 'Chaque millième devient une unité. Alors ?', calc: function (x) { return x + ' = ? millièmes'; }, dire: function (x) { return 'Combien de millièmes dans ' + x + ' ?'; }, compte: function (x) { return 'Compte d’abord combien il y a de millièmes dans ' + x + '.'; } }
  };
  M7.push({
    id: 'mille', titre: 'Fois 10, 100 et 1 000', icone: 'dizaines', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: '3,45 × 100 : 3,45, c’est 345 centièmes ; cent fois plus grand, c’est 345.',
    reserve: function () {
      var l = [];
      function ajoute(n, d, z, niv) {      // n en unités de rang d (1 dixièmes, 2 centièmes), fois 10 puissance z
        var x = virg(n, d), r = RANGS[z], f = r.f, t = n * Math.pow(10, z - d); if (t > 999) return;
        l.push(grand({ niv: niv, cle: 'mille' + n + '-' + d + '-' + z, n: n, d: d, z: z, calc: x + ' × ' + f + ' = ?', bon: t, dire: 'Chaque chiffre prend une place ' + f + ' fois plus grande.', fin: r.fin,
          aide: function (v) { return v === t * 10 || v * 10 === t ? 'Tout près ! Il y a un zéro de trop, ou un zéro oublié.' : r.compte(x); }, fait: x + ' × ' + f + ' = ' + t + '.' },
        [marche(r.calc(x), t, r.dire(x), d === z ? 'Lis tous les chiffres à la suite, sans la virgule.' : 'Écris un zéro à droite, puis lis tous les chiffres sans la virgule.')]));
      }
      serie(1, 9).forEach(function (i) { [2, 4, 7].forEach(function (u) {
        ajoute(10 * i + u, 1, 1, 1); ajoute(100 * i + 10 * u + (i % 9) + 1, 2, 2, 2); ajoute(10 * i + u, 1, 2, 3); ajoute(10 * i + u, 2, 3, 3);
      }); });
      return l;
    }
  });
  M7.push({
    id: 'virgule', titre: 'Jusqu’au nombre entier', icone: 'avancer', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: 'De 3,7 à 4, il manque 3 dixièmes. De 3,25 à 4, il manque 75 centièmes.',
    reserve: function () {
      var l = [];
      function ajoute(e, n, d, niv) {
        var p = Math.pow(10, d), x = virg(e * p + n, d), r = RANGS[d], b = p - n;
        l.push(grand({ niv: niv, cle: 'virgule' + x, x: x, d: d, e: e, calc: r.somme(x, e + 1), bon: b, dire: r.entier, fin: r.reste(x, e + 1),
          aide: function () { return r.deja(x, n); }, fait: r.fait(x, e + 1, b) },
        [marche(n + ' + ? = ' + p, b, r.pas(n), d === 1 ? 'C’est un ami de 10.' : 'C’est un ami de 100.')]));
      }
      serie(0, 8).forEach(function (e) { [2, 4, 7, 9].forEach(function (n) { ajoute(e, n, 1, 1); }); [25, 50, 75, 80, 95].forEach(function (n) { ajoute(e, n, 2, 2); }); [e + 12, 64 - e, 38 + 2 * e, 5].forEach(function (n) { if (n % 10) ajoute(e, n, 2, 3); }); });
      return l;
    }
  });
  M7.push({
    id: 'demi', titre: 'Fois 0,5 et fois 0,1', icone: 'partager', grand: 1, plan: [1, 1, 2, 2, 3, 3],
    savoir: 'Fois 0,5, c’est prendre la moitié. Fois 0,1, c’est prendre un dixième.',
    reserve: function () {
      var l = [];
      function ajoute(a, dix, niv) {
        var t = dix ? a / 10 : a / 2;
        l.push(grand({ niv: niv, cle: 'demi' + a + (dix ? 'd' : 'm'), a: a, dix: dix ? 1 : 0, calc: a + ' × 0,' + (dix ? 1 : 5) + ' = ?', bon: t, dire: dix ? '0,1, c’est un dixième.' : '0,5, c’est un demi.', fin: dix ? 'Fois 0,1, c’est pareil. Alors ?' : 'Fois 0,5, c’est pareil. Alors ?',
          aide: function (x) { return x > a ? 'C’est trop grand : on ne prend qu’un morceau de ' + a + '.' : dix ? 'Prends un dixième de ' + a + ' : divise par 10.' : 'Prends la moitié de ' + a + '.'; }, fait: dix ? 'Un dixième de ' + a + ', c’est ' + t + '.' : 'La moitié de ' + a + ', c’est ' + t + '.' },
        [dix ? marche(a + ' ÷ 10 = ?', t, 'Partage ' + a + ' en 10.', 'Diviser par 10, c’est changer les dizaines en unités.') : marche('moitié de ' + a + ' = ?', t, 'Quelle est la moitié de ' + a + ' ?', 'Coupe ' + a + ' en deux parts égales.')]));
      }
      serie(6, 49).forEach(function (k) { ajoute(2 * k, 0, 1); ajoute(10 * k, 1, 2); ajoute(14 * k + 20, 0, 3); });
      return l;
    }
  });

  /* ───────────── les six marches : ★ (M4), puis une par année d'école ───────────── */
  var MARCHES = { 1: ['pas2', 'dix', 'double', 'jusque', 'histoires'], 2: ['presque', 'passer', 'trois', 'reculer', 'dizaines', 'avancer', 'neuf', 'probleme', 'vol'], 3: ['cent', 'proche', 'colonne', 'ecart', 'quatre', 'multi'], 4: ['cinq', 'quart', 'divise', 'presque10', 'arrondi'], 5: ['mille', 'virgule', 'demi', 'pourcent', 'maitre'] };
  M4.forEach(function (m) { m.marche = 0; });
  M7 = [].concat.apply([], [1, 2, 3, 4, 5].map(function (k) { return MARCHES[k].map(function (id) { var m = M7.filter(function (x) { return x.id === id; })[0]; m.marche = k; return m; }); }));
  // la marche où l'on commence, d'après le niveau (jamais l'anniversaire) ; une marche finie mène à la suivante. finie(k) : toutes ses îles sont réussies
  function marche0(age, cran, finie) {
    var c = typeof cran === 'number' ? cran : 0, k;
    if (age === 4 && (c < 5 ? c || !finie(0) : c < 6 && !finie(0))) return 0;
    k = c >= 10.5 ? 5 : c >= 9 ? 4 : c >= 8 ? 3 : c >= 7 ? 2 : 1; while (k < 5 && finie(k)) k++; return k;
  }

  /* ───────────── tirages ───────────── */
  var LISTE = { 4: M4, 7: M7 };
  // des : l'âge où la mission s'apprend d'habitude (Joueurs.avance ouvre d'avance celles d'un an plus tôt) ; connu : le savoir de joueurs/calcul.js qui l'ouvre aussi
  var DES = { 4: { compter: 3.2, coup: 3.6, plus: 4.2, moins: 4.4, comparer: 4.5, reunir: 4.8, partager: 5.1, piste: 5.3, mains: 5.5, vol: 5.8 }, 7: { pas2: 6, dix: 6.1, double: 6.3, jusque: 6.5, histoires: 6.7, presque: 7, passer: 7.1, trois: 7.3, reculer: 7.4, dizaines: 7.5, avancer: 7.7, neuf: 7.8, probleme: 7.9, vol: 8,
    cent: 8.2, proche: 8.4, colonne: 8.5, ecart: 8.6, quatre: 8.7, multi: 8.9, cinq: 9, quart: 9.2, divise: 9.5, presque10: 9.7, arrondi: 9.8, mille: 10.5, virgule: 10.7, demi: 10.8, pourcent: 11.2, maitre: 12 } };
  var CONNU = { dix: 'ami10', double: 'double', passer: 'passe', reculer: 'moinspasse', dizaines: 'plusdiz' };
  [4, 7].forEach(function (a) { LISTE[a].forEach(function (m) { if (!m.des) m.des = DES[a][m.id]; if (a === 7 && !m.connu) m.connu = CONNU[m.id]; }); });
  // Le cran du joueur (Joueurs.difficulte), ou rien. Sous 4 ans : trois défis faciles et deux cartes au lieu de trois. Un an après l'âge de la mission : un niveau de plus, et plus d'œufs d'office.
  function plan(m, cran) { var c = typeof cran === 'number' ? cran : 0; return c && c < 4 && m.des < 6 ? [1, 1, 1] : c >= m.des + 1 ? m.plan.map(function (n) { return Math.min(3, n + 1); }) : m.plan; }
  function adoucir(q, h) { q.pas.forEach(function (p) { if (p.t === 'choix' && p.o.length > 2) p.o = [p.bon, auHasard(p.o.filter(function (x) { return x !== p.bon; }), h)].sort(function (a, b) { return a - b; }); }); return q; }
  function trouver(age, id) { return LISTE[age].filter(function (m) { return m.id === id; })[0]; }
  function auHasard(l, h) { return l[Math.floor(h() * l.length)]; }
  function melanger(l, h) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  // un défi de ce niveau, jamais déjà vu dans la partie (vus : clé → 1)
  function piocher(age, id, niv, vus, h, cran) {
    var petit = age === 4 && typeof cran === 'number' && cran < 4;
    h = h || Math.random; vus = vus || {};
    var tous = trouver(age, id).reserve(h), l = [], n;
    for (n = niv; n >= 1 && !l.length; n--) l = tous.filter(function (q) { return q.niv === n && !vus[q.cle]; });
    if (petit && !l.length) l = tous.filter(function (q) { return q.niv === 1; });      // plutôt revoir un petit nombre que d'en poser un grand
    if (!l.length) l = tous.filter(function (q) { return !vus[q.cle]; });
    if (!l.length) l = tous;
    var q = auHasard(l, h); vus[q.cle] = 1; q.mission = id; return petit ? adoucir(q, h) : q;
  }
  function partie(age, id, vus, h, cran) {
    h = h || Math.random; vus = vus || {};
    var m = trouver(age, id), sait = typeof cran === 'number' && cran >= m.des + 1, src = m.melange ? melanger(m.melange, h) : null;
    // les deux premiers défis d'une ruse se font avec les œufs ; un problème commence toujours par son énoncé
    return plan(m, cran).map(function (niv, i) { var q = piocher(age, src ? src[i % src.length] : id, niv, vus, h, cran); q.guide = age === 7 && !src && !sait && id !== 'probleme' && id !== 'histoires' && i < 2; return q; });
  }
  // la course : des défis pris dans les missions déjà réussies
  function course(age, faites, nb, h, cran) {
    h = h || Math.random;
    var ids = LISTE[age].filter(function (m) { return !m.melange && faites.indexOf(m.id) >= 0; }).map(function (m) { return m.id; }), src = [], vus = {}, l = [];
    if (!ids.length) ids = [LISTE[age][0].id];
    while (src.length < nb) src = src.concat(melanger(ids, h));
    for (var i = 0; i < nb; i++) l.push(piocher(age, src[i], i < 3 ? 1 : i < 7 ? 2 : 3, vus, h, cran));
    return l;
  }
  var api = { 4: M4, 7: M7, plan: plan, trouver: trouver, piocher: piocher, marche0: marche0, partie: partie, course: course };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.Defis = api;
})();
