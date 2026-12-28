/* « Qui soulève qui ? » : une règle posée sur une brique. L'enfant parie, lâche la règle, cherche où un petit paquet en soulève un gros, trouve la règle, s'en sert pour prévoir, puis refait tout sur la vraie table et cherche d'où vient l'écart.
 * Les lois : lois-balance.js. Tant que les deux cales sont sous la règle, elle reste à plat ; « Je lâche ! » les enlève. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, Q = monde.LoisBalance, PAS = 2.2, H = 7, NOMBRE = ['', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'], C = { '-1': 'rouge', 1: 'bleu' };
  function paquets(n) { return n === 1 ? 'un paquet' : NOMBRE[n] + ' paquets'; }
  function pile(p, c) { var l = [], i; for (i = 0; i < p.n * 2; i++) l.push(P('b24', p.c * p.k * PAS - 1, 0, H + 3 * i, 1, c || C[p.c])); return l; }
  // n paquets à k pas : un rectangle de n rangs de k carreaux. Des deux côtés, on compare les surfaces
  function carreaux(X, l, mot) {
    function un(c) { var s = l.filter(function (p) { return p.c === c; }), y = 0, w = 0, r = ''; s.forEach(function (p) { for (var i = 0; i < p.n; i++) for (var j = 0; j < p.k; j++) r += '<rect x="' + (j * 15 + 1) + '" y="' + (y + i * 15 + 1) + '" width="13" height="13" rx="3" fill="' + { rouge: '#d8352a', bleu: '#1f62c4', vert: '#2f9a48' }[p.t || C[c]] + '"/>'; y += p.n * 15 + 5; w = Math.max(w, p.k * 15); }); var t = s.map(function (p) { return p.n + ' × ' + p.k; }).join(' + '), v = Q.cote(l, c); return '<span><svg viewBox="0 0 90 ' + Math.max(15, y - 5) + '" style="height:' + Math.max(15, y - 5) * 1.2 + 'px" aria-hidden="true">' + r + '</svg><b>' + t + (s.length > 1 || s[0] && s[0].n > 1 && s[0].k > 1 ? ' = ' + v : '') + '</b></span>'; }
    var s = Q.sens(l); return '<div class="carreaux2" role="img" aria-label="' + Q.cote(l, -1) + ' à gauche, ' + Q.cote(l, 1) + ' à droite">' + un(-1) + '<i>' + (mot || (s ? s > 0 ? '&lt;' : '&gt;' : '=')) + '</i>' + un(1) + '</div>';
  }
  var ECARTS = [['L’appui était trop large', 'Oui ! Sur un appui large, la règle reste à plat même quand ce n’est pas tout à fait juste. Plus il est fin, plus elle dit vrai.'], ['Ma règle n’était pas bien au milieu', 'Un tout petit décalage suffit, et la règle elle-même tire d’un côté. Enlève les paquets : reste-t-elle à plat toute seule ?'], ['Mes paquets n’avaient pas le même poids', 'Un poids différent demande une autre place. Prends des briques toutes pareilles, ou échange les paquets pour voir.']];

  E.balance = function (X) {
    var v = X.vue, niv = X.niv, N = Q.LONG[niv], D = Q.DEFIS[niv], T = Q.TABLE[niv], long = (N + 0.7) * PAS, l = [], pose = null, appui = [P('b14', -0.5, 0, 0, 1, 'orange'), P('b14', -0.5, 0, 3, 1, 'orange')], cadre = [P('b11', -long, 0, -1, 0, 'gris'), P('b11', long - 1, 4, 14, 0, 'gris')];
    v.regle({ n: N, pas: PAS, long: long, y: 6.5, z0: -0.3, z1: 5.9 }); v.cote(0.07, 0.36); v.serrer(1.13);
    // l : les piles sur la règle ; la règle est tenue par ses cales jusqu'à ce qu'on la lâche
    function rangs() { return appui.length; }
    function poser(a) { l = a; X.etat.l = l; v.redresser(); v.cales(true); var b = appui.slice(); l.forEach(function (p) { b = b.concat(pile(p, p.t)); }); v.poser(b, cadre); }
    function lacher(fin) { var s = Q.sens(l), ids = v.liste().map(function (_, i) { return i; }).slice(rangs()); X.etat.sens = s; v.cales(false); X.S.bruit('roule'); v.pencher(ids, s, fin); }

    /* ---------- la vraie table ---------- */
    var juste = [{ c: -1, n: T.g, k: T.k }, { c: 1, n: T.d, k: T.bon }], total = 2 * (T.g + T.d);
    var d = { cle: 'balance', nom: 'La règle en équilibre', lots: [['b24', 'rouge', total], ['b14', 'orange', 2]], scene: function () { poser(juste); lacher(); }, quoi: 'Poser une règle sur une brique, et trouver où un petit paquet de briques en soulève un gros.', sans: 'Une règle sur un gros crayon collé avec de la pâte à modeler, et des pièces de monnaie toutes pareilles.',
      prends: 'Prends une longue règle et ' + total + ' briques pareilles, accrochées deux par deux. Il te faut aussi deux briques minces pour l’appui.',
      pas: [{ t: 'Empile les deux briques minces : une seule rangée de plots en haut. C’est l’appui.', f: function () { l = []; v.redresser(); v.cales(false, true); v.poser(appui, cadre); } }, { t: 'Pose la règle dessus, et cherche où elle reste à plat toute seule. Voilà son milieu.', f: function () { l = []; v.redresser(); v.cales(false); v.poser(appui, cadre); } }]
        .concat(niv ? [{ t: 'Du milieu vers chaque bout, fais un petit trait tous les 3 centimètres : ce sont les pas.' }] : [])
        .concat([{ t: niv ? 'À gauche, pose ' + paquets(T.g) + ' l’un sur l’autre, à ' + T.k + ' pas. Tiens la règle !' : 'Pose deux paquets d’un côté, l’un sur l’autre, près du milieu. Tiens la règle !', f: function () { poser([juste[0]]); } }, { t: niv ? 'De l’autre côté, ' + paquets(T.d) + '. Dis d’abord à combien de pas, puis lâche. Cherche jusqu’à ce que la règle reste à plat.' : 'De l’autre côté, un seul paquet. Fais-le avancer jusqu’à ce que la règle reste à plat.', f: function () { poser([juste[0], { c: 1, n: T.d, k: 1 }]); } }]), mesure: mesurer };
    function mesurer(finir) {
      X.etat.phase = 'mesure'; poser(juste); d.suites = [['Un levier pour une grosse caisse', function () { location.href = '../jeu-engrenages/'; }]];
      if (!niv) { A.choix(X, 'Quand la règle est restée à plat, où était le petit paquet ?', [{ t: 'Près du milieu', v: 2 }, { t: 'Plus loin', v: 4 }, { t: 'Jamais à plat', v: 0 }], function (k) { if (k === 4) return finir(1, 'Loin du milieu, comme à l’écran ! Au parc, demande à un grand de s’asseoir près du milieu de la balançoire : tu le soulèveras.'); comparer(k, finir); }); return; }
      var L = []; for (var k = 1; k <= N; k++) L.push({ t: String(k), v: k, nom: 'À ' + k + ' pas' }); L.push({ t: 'Jamais à plat', v: 0 }); A.choix(X, 'Sur ta table, à combien de pas étai' + (T.d > 1 ? 'ent les ' + NOMBRE[T.d] + ' paquets' : 't le petit paquet') + ' quand la règle est restée à plat ?', L, function (k) { comparer(k, finir); });
    }
    function comparer(k, finir) {
      X.etat.phase = 'compare'; X.etat.mesure = k; var vus = [], act = { fin: function () { finir(k === T.bon ? 1 : k && Math.abs(k - T.bon) < 2 ? 2 : 3, k === T.bon ? 'Le calcul l’a dit, et la table l’a montré.' : 'Tu as trouvé une raison possible. Les savants font pareil : ils changent une chose, et ils recommencent.'); } }, m = [juste[0], { c: 1, n: T.d, k: k || T.bon }];
      ECARTS.forEach(function (c, i) { act['e' + i] = function () { vus.push(i); montrer(); X.dit(c[1], 'content'); }; }); montrer(); X.S.bruit('timbre');
      function montrer() { X.outils((niv ? carreaux(X, m) : '') + '<div class="reponses">' + ECARTS.map(function (c, i) { return vus.indexOf(i) >= 0 ? '' : X.gros('e' + i, c[0], 1); }).join('') + '</div>' + (vus.length || k === T.bon ? X.gros('fin', 'J’ai compris !') : ''), act); }
      X.dit(k === T.bon ? 'Pile comme le calcul ! Et si tu avances d’un tout petit peu, reste-t-elle encore à plat ? Pourquoi, à ton avis ?' : !k ? 'C’est difficile : un souffle la fait pencher ! Qu’est-ce qui gênait, à ton avis ?' : niv ? 'Le calcul disait ' + T.bon + ' pas, et ta table dit ' + k + '. D’où vient l’écart, à ton avis ?' : 'À l’écran, il fallait aller plus loin. D’où vient l’écart, à ton avis ?', 'cherche');
    }
    if (X.memo) { d.scene(); return A.reprendre(X, d); }

    /* ---------- deviner : je lâche, qui descend ? ---------- */
    X.etat.phase = 'devine';
    var debut = niv === 0 ? [{ c: -1, n: 2, k: 2 }, { c: 1, n: 1, k: 2 }] : niv === 1 ? [{ c: -1, n: 2, k: 1 }, { c: 1, n: 1, k: 5 }] : [{ c: -1, n: 3, k: 1 }, { c: 1, n: 1, k: 4 }], vrai = Q.sens(debut);
    poser(debut); X.etat.bon = vrai < 0 ? 0 : 1;
    A.choix(X, ['Deux paquets rouges, un paquet bleu. J’enlève les cales : quel côté descend ?', 'Deux paquets rouges tout près du milieu, un paquet bleu loin. J’enlève les cales : quel côté descend ?', 'Trois paquets rouges à un pas du milieu, un paquet bleu à quatre pas. J’enlève les cales : quel côté descend ?'][niv], [{ t: 'Le côté rouge', v: -1 }, { t: 'Le côté bleu', v: 1 }, { t: 'Aucun', v: 0 }], function (r) {
      X.etat.phase = 'lache'; X.outils('', {}); X.resultat(r === vrai); X.etat.occupe = true; lacher(function () { X.etat.occupe = false; X.etat.phase = 'vu'; X.S.bruit(r === vrai ? 'juste' : 'non'); X.outils(X.gros('suite', niv ? 'Et pour rester à plat ?' : 'Et le petit, peut-il gagner ?'), { suite: function () { chercher(0); } }); X.dit((r === vrai ? 'Bien vu ! ' : 'Surprise ! ') + ['Le côté rouge descend : il est plus lourd, et aussi loin du milieu que le bleu.', 'Le côté bleu descend. Il est plus léger, mais bien plus loin du milieu.', 'Le côté bleu descend, seul contre trois ! Être loin du milieu, cela compte aussi.'][niv], r === vrai ? 'joie' : 'oups'); });
    });

    /* ---------- chercher la place : au doigt, avec les flèches ; puis on lâche ---------- */
    function chercher(i) {
      var f = D[i], k = 1, essais = 0, prevoir = i === D.length - 1 && niv > 0; X.etat.phase = 'cherche'; X.etat.i = i; X.etat.bon = f.bon; if (f.fixe.some(function (p) { return p.c > 0 && p.k === k; })) k = 2; remettre(); saisir();
      X.dit(niv === 0 ? 'Fais avancer le paquet bleu. Où faut-il le mettre pour que la règle reste à plat ? Puis lâche !' : prevoir ? (niv === 1 ? 'Cette fois, calcule d’abord. Trois paquets à 2 pas : à combien de pas mettre les deux paquets bleus ?' : 'Calcule d’abord. Un paquet vert aide déjà à droite. Où mettre les deux paquets bleus ?') : i ? ['', 'Encore une. ' + maj(paquets(f.fixe[0].n)) + ' à ' + f.fixe[0].k + ' pas. Dis ton nombre, puis lâche !', 'Et maintenant deux paquets bleus contre trois. À combien de pas ?'][niv] : maj(paquets(f.fixe[0].n)) + ' à ' + f.fixe[0].k + ' pas du milieu. Un seul paquet bleu en face : où le mettre pour que la règle reste à plat ?', 'cherche');
      function piles() { return f.fixe.map(function (p) { return p.c > 0 ? { c: 1, n: p.n, k: p.k, t: 'vert' } : p; }).concat([{ c: 1, n: f.n, k: k }]); }
      function remettre() { poser(piles()); X.etat.k = k; outils(); }
      function libre(q) { return q >= 1 && q <= N && !f.fixe.some(function (p) { return p.c > 0 && p.k === q; }); }
      function aller(q) { if (X.etat.phase !== 'cherche' || !libre(q) || q === k) return; k = q; X.etat.k = k; l = piles(); X.etat.l = l; X.S.bruit('roule'); v.finir(); var a = v.liste().length - 2 * f.n; for (var j = 0; j < 2 * f.n; j++) v.glisser(a + j, P('b24', k * PAS - 1, 0, H + 3 * j, 1, 'bleu'), 0.16, 0); outils(); }
      function bouger(s) { return function () { var q = k + s; while (q > 0 && q <= N && !libre(q)) q += s; aller(q); }; }
      function saisir() { v.evt.saisir = function (j) { var a = v.liste().length - 2 * f.n; if (j < a || X.etat.phase !== 'cherche') return null; var k0 = k; return function (dx) { if (dx !== null) aller(Math.max(1, Math.min(N, k0 + Math.round(dx / PAS)))); }; }; X.gestes.clavier = function (t) { if (t !== 'ArrowLeft' && t !== 'ArrowRight') return false; bouger(t === 'ArrowLeft' ? -1 : 1)(); return true; }; }
      function outils() { X.outils('<div class="marche"><button type="button" class="rond" data-a="moins" aria-label="Plus près du milieu"' + (k > 1 ? '' : ' disabled') + '>' + X.ic('gauche') + '</button><span class="mot">' + (niv ? k + ' pas' : 'Le paquet bleu') + '</span><button type="button" class="rond" data-a="plus" aria-label="Plus loin du milieu"' + (k < N ? '' : ' disabled') + '>' + X.ic('droite') + '</button></div>' + X.gros('lache', 'Je lâche !'), { moins: bouger(-1), plus: bouger(1), lache: lache }); }
      function lache() {
        X.etat.phase = 'lache'; X.etat.occupe = true; X.outils('', {}); lacher(function () {
          X.etat.occupe = false; var s = Q.sens(l); if (!essais || !s) X.resultat(!s); essais++; X.S.bruit(s ? 'non' : 'juste'); X.etat.phase = 'vu';
          if (s) { X.outils((niv ? carreaux(X, l) : '') + X.gros('encore', 'J’essaie ailleurs'), { encore: function () { X.etat.phase = 'cherche'; remettre(); X.dit(s > 0 ? 'Rapproche le bleu du milieu, puis lâche.' : 'Éloigne le bleu du milieu, puis lâche.', 'cherche'); } }); X.dit(s > 0 ? 'Le bleu descend : il est trop loin du milieu.' : 'Le rouge descend encore : le bleu est trop près du milieu.', 'oups'); return; }
          v.evt.saisir = null; X.gestes.clavier = null; X.outils((niv ? carreaux(X, l) : '') + X.gros('suite', i === D.length - 1 ? niv ? 'Et en vrai ?' : 'Je sais pourquoi !' : 'Encore une'), { suite: function () { suite(i); } });
          X.dit(niv === 0 ? 'À plat ! Tout seul, le petit bleu fait autant que les deux rouges. Il est deux fois plus loin.' : prevoir ? niv === 1 ? 'À plat ! 3 fois 2, c’est 6. Et 2 fois 3 aussi.' : 'À plat ! À gauche, 2 fois 5. À droite, 4 et 2 fois 3. Dix de chaque côté.' : i ? niv === 1 ? 'À plat ! Regarde les carreaux : quatre de chaque côté.' : 'À plat ! Douze carreaux de chaque côté.' : 'À plat ! Compte les carreaux : six de chaque côté.', 'joie');
        });
      }
    }
    function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
    function suite(i) { if (i === D.length - 1) return conclure(); if (niv && i === D.length - 2) return regle(); chercher(i + 1); }
    // la règle, trouvée par l'enfant dans ses propres essais ; puis elle sert à prévoir
    function regle() {
      A.demander(X, niv === 1 ? 'Deux paquets à 3 pas valaient un paquet à 6 pas. Deux paquets à 2 pas, un paquet à 4 pas. Quelle est la règle ?' : 'Trois paquets à 2 pas valaient un paquet à 6 pas. Trois paquets à 4 pas, deux paquets à 6 pas. Quelle est la règle ?', [['Paquets + pas', niv === 1 ? 'Essaie : 2 et 3 font 5, mais 1 et 6 font 7. Pourtant, la règle était à plat.' : 'Essaie : 3 et 2 font 5, mais 1 et 6 font 7. Pourtant, la règle était à plat.'], ['Paquets × pas', ''], ['Seuls les pas comptent', 'Alors 6 pas gagneraient toujours. Mais avec plus de paquets, on peut être plus près.']], function () {
        A.marche(X, [{ t: 'Oui ! Les paquets fois les pas : le même nombre de chaque côté, et la règle reste à plat.', h: 'joie' }], function () { chercher(D.length - 1); }, 'Je m’en sers !');
      });
    }
    function conclure() { poser(juste); lacher(); A.versTable(X, ['Loin du milieu, un petit soulève un gros. C’est pareil sur une balançoire !', 'Paquets fois pas : tu sais maintenant prévoir. Une brouette et une balançoire marchent pareil.', 'Avec un long bras, une petite force soulève une grosse charge : c’est un levier. Une brouette, un casse-noix et une grue s’en servent.'][niv], d); }
  };
  E.balance.court = 'pose une règle sur une brique, et cherche où un petit paquet de briques en soulève un gros.'; E.balance.pile = pile; E.balance.PAS = PAS; E.balance.ECARTS = ECARTS;
})(typeof window === 'undefined' ? global : window);
